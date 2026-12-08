{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Handling Cabal targets in order to figure out what to format.
module Tilia.Cabal.Target
  ( Target (..),
    Kind (..),
    parseTarget,
    parseTargets,
    Component (..),
    Wanted (..),
    ProjectProblem (..),
    describeProjectProblem,
    TargetProblem (..),
    describeTargetProblem,
    componentsOfTarget,
    filesOfTargets,
    newIncluderReader,
    packageFilesOf,
    projectModules,
  )
where

import Control.Monad (filterM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (bimap, first)
import Data.List (isPrefixOf, isSuffixOf, sort, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Distribution.CabalSpecVersion (cabalSpecLatest)
import Distribution.FieldGrammar.Parsec (runFieldParser)
import Distribution.Fields.Field (Field (..), Name (..))
import Distribution.Fields.ParseResult (runParseResult)
import Distribution.PackageDescription (GenericPackageDescription (..))
import Distribution.Parsec (parsecLeadingOptCommaList, parsecToken)
import Distribution.Parsec.Position (Position)
import System.Directory
  ( canonicalizePath,
    doesFileExist,
    listDirectory,
  )
import System.FilePath
  ( splitDirectories,
    takeDirectory,
    takeExtension,
    takeFileName,
    (</>),
  )

import Tilia.Cabal.Package
  ( ComponentSection (..),
    Kind (..),
    PackageProblem,
    addedSources,
    declaredModuleNames,
    describePackageProblem,
    isDeclaredModule,
    joined,
    packageComponents,
    packageOf,
    readPackageDescription,
    setupScript,
    sourceExtensions,
  )
import Tilia.Cabal.Project
  ( Marker (..),
    ProjectRoot (..),
    cabalFilesIn,
    markerFile,
    projectConfigFiles,
  )
import Tilia.Cpp.Directives (includedName, includes, nextTo)
import Tilia.Ignore (withoutIgnored)
import Tilia.Utils (once, pathUnder, quietly, readUtf8File, tshow)

-- | What a run was asked to format.
data Target
  = -- | @all@, or nothing given at all: every component of every package.
    Everything
  | -- | One bare word, which may name a package or a component.
    Called Text
  | -- | @kind:name@, or @package:kind:name@.
    Qualified (Maybe Text) Kind Text
  | -- | A Haskell source file, as written.
    File FilePath
  deriving (Eq, Show)

-- | Read the targets written on the command line, where none at all is
-- everything.
parseTargets :: [String] -> Either Text [Target]
parseTargets = \case
  [] -> Right [Everything]
  written -> traverse parseTarget written

-- | Read a target as it was written on the command line, where one with
-- the extension of a Haskell source file names that file.
parseTarget :: String -> Either Text Target
parseTarget written
  | takeExtension written `elem` sourceExtensions = Right (File written)
  | otherwise = case T.splitOn ":" (T.strip (T.pack written)) of
      [""] -> Left "an empty target"
      ["all"] -> Right Everything
      [one] -> Right (Called one)
      [k, name]
        | Just kind <- kindNamed k -> Right (Qualified Nothing kind name)
      [package, k, name]
        | Just kind <- kindNamed k -> Right (Qualified (Just package) kind name)
      _ -> Left unrecognised
  where
    unrecognised =
      "unrecognised target "
        <> tshow written
        <> ": expected all, a package or component name, one of lib:,\
           \ flib:, exe:, test:, bench: followed by a name, or a Haskell\
           \ source file"
    kindNamed k = case T.toLower k of
      "lib" -> Just Lib
      "library" -> Just Lib
      "flib" -> Just FLib
      "foreign-library" -> Just FLib
      "exe" -> Just Exe
      "executable" -> Just Exe
      "tst" -> Just Test
      "test" -> Just Test
      "test-suite" -> Just Test
      "bench" -> Just Bench
      "benchmark" -> Just Bench
      _ -> Nothing

-- | Does a target ask for this component?
targetSelectsComponent :: Target -> Component -> Bool
targetSelectsComponent target c = case target of
  Everything -> True
  Called name
    | Setup <- componentKind c -> name == componentPackage c
    | otherwise -> name == componentName c || name == componentPackage c
  Qualified package kind name ->
    all (== componentPackage c) package
      && kind == componentKind c
      && name == componentName c
  File _ -> False

-- | One component of one package, as far as formatting cares.
data Component = Component
  { -- | The package it belongs to.
    componentPackage :: Text,
    -- | Which kind it is.
    componentKind :: Kind,
    -- | Its name, which for the main library is the package's own.
    componentName :: Text,
    -- | The directory its @.cabal@ file sits in.
    componentRoot :: FilePath,
    -- | The directories its declared files may be in, relative to
    -- 'componentRoot', across all of its conditional branches.
    componentSources :: Map FilePath Wanted
  }
  deriving (Eq, Show)

-- | What may be in one directory.
data Wanted = Wanted
  { -- | Modules, by file name without an extension.
    wantedModules :: Set FilePath,
    -- | Entry points, by file name.
    wantedEntries :: Set FilePath
  }
  deriving (Eq, Show)

instance Semigroup Wanted where
  Wanted m e <> Wanted m' e' = Wanted (m <> m') (e <> e')

-- | Is a directory entry one of the files wanted there?
admits :: Wanted -> FilePath -> Bool
admits Wanted{..} = isDeclaredModule wantedModules wantedEntries

-- | Why the packages of a project could not be read.
data ProjectProblem
  = -- | A @cabal.project@ naming packages, none of which could be found.
    NoPackages FilePath
  | -- | A project configuration file that does not parse, and why.
    ProjectMalformed FilePath Text
  | -- | A @.cabal@ file that could not be read or parsed, and why.
    UnreadablePackage PackageProblem
  deriving (Eq, Show)

-- | Say what went wrong.
describeProjectProblem :: ProjectProblem -> Text
describeProjectProblem = \case
  NoPackages file ->
    T.pack file <> " names no packages that exist"
  ProjectMalformed file why ->
    T.pack file <> " does not parse:" <> foldMap ("\n  " <>) (T.lines why)
  UnreadablePackage problem -> describePackageProblem problem

-- | Why a run could not work out what to format.
data TargetProblem
  = -- | The packages of the project could not be read, and why.
    UnreadableProject ProjectProblem
  | -- | A target naming no component the project holds.
    NoSuchTarget Text [Text]
  | -- | A file a target names that does not exist.
    NoSuchFile FilePath
  | -- | A file a target names outside the project, with the project's root.
    NotInProject FilePath FilePath
  deriving (Eq, Show)

-- | Say what went wrong.
describeTargetProblem :: TargetProblem -> Text
describeTargetProblem = \case
  UnreadableProject problem -> describeProjectProblem problem
  NoSuchTarget asked available ->
    "no component matches "
      <> asked
      <> ", and the targets this project takes are"
      <> foldMap ("\n  " <>) ("all" : available)
  NoSuchFile file -> T.pack file <> " does not exist"
  NotInProject file root ->
    T.pack file <> " is not in the project in " <> T.pack root

-- | Every component of the project that the target asks for.
componentsOfTarget ::
  ProjectRoot ->
  Target ->
  IO (Either TargetProblem [Component])
componentsOfTarget root target =
  (>>= componentsSelectedBy target) . first UnreadableProject
    <$> projectComponents root

-- | Every file the targets select in the project, sorted and each once: the
-- files of the components they name, the files those include, and the
-- files they name, less those the project's @.tiliaignore@ files ignore.
filesOfTargets ::
  -- | The project.
  ProjectRoot ->
  -- | The targets.
  [Target] ->
  IO (Either TargetProblem [FilePath])
filesOfTargets root targets = runExceptT $ do
  found <- ExceptT (first UnreadableProject <$> projectComponents root)
  components <-
    except (concat <$> traverse (`componentsSelectedBy` found) targets)
  named <- traverse (ExceptT . namedFile root) [file | File file <- targets]
  ofComponents <- lift (filesOfComponents root components)
  included <- lift (Map.keys <$> includersIn root ofComponents)
  kept <- lift (withoutIgnored (prPath root) (named <> included))
  pure (Set.toAscList (Set.fromList (ofComponents <> kept)))

-- | A way to look up the modules of the project that include a file, by
-- canonical paths, which reads the modules once a file none of them is is
-- looked up.
newIncluderReader :: ProjectRoot -> IO (FilePath -> IO [FilePath])
newIncluderReader root = do
  components <- either (const []) id <$> projectComponents root
  directories <- sourceDirectories components
  includers <- once (includersIn root =<< filesOfComponents root components)
  pure $ \file ->
    if any
      (`admits` takeFileName file)
      (Map.lookup (takeDirectory file) directories)
      then pure []
      else Map.findWithDefault [] file <$> includers

-- | Every Haskell file in the project that some of the modules include and
-- that is none of them, with the modules that include it.
--
-- A file is looked for where cpp looks first, next to the module.
includersIn ::
  -- | The project.
  ProjectRoot ->
  -- | The modules, by canonical paths.
  [FilePath] ->
  IO (Map FilePath [FilePath])
includersIn root modules = do
  found <- traverse includedBy modules
  pure $
    Map.fromListWith
      (flip (<>))
      [ (file, [m])
      | (m, files) <- zip modules found,
        file <- files,
        Set.notMember file declared,
        isJust (pathUnder (prPath root) file)
      ]
  where
    declared = Set.fromList modules
    includedBy m =
      readUtf8File m >>= \case
        Nothing -> pure []
        Just text ->
          fmap fst . catMaybes
            <$> traverse (nextTo m) (mapMaybe includedName (includes text))

-- | Every component of the project.
projectComponents :: ProjectRoot -> IO (Either ProjectProblem [Component])
projectComponents root =
  packageFilesOf root >>= \case
    Left problem -> pure (Left problem)
    Right files ->
      fmap concat . sequence <$> traverse componentsInCabalFile files

-- | The components a target asks for among the project's.
componentsSelectedBy ::
  -- | The target.
  Target ->
  -- | Every component of the project.
  [Component] ->
  Either TargetProblem [Component]
componentsSelectedBy target found =
  case filter (targetSelectsComponent target) found of
    [] | Everything <- target -> Right []
    [] | File _ <- target -> Right []
    [] ->
      Left
        ( NoSuchTarget
            (spellTarget target)
            (spellComponent <$> filter targetable found)
        )
    wanted -> Right wanted

-- | A file a target names, by its canonical path, where it is one of the
-- project's.
namedFile ::
  -- | The project.
  ProjectRoot ->
  -- | The file, as written.
  FilePath ->
  IO (Either TargetProblem FilePath)
namedFile root written =
  doesFileExist written >>= \case
    False -> pure (Left (NoSuchFile written))
    True -> do
      file <- canonicalizePath written
      pure $ case pathUnder (prPath root) file of
        Nothing -> Left (NotInProject written (prPath root))
        Just _ -> Right file

-- | Can a component be asked for on its own?
targetable :: Component -> Bool
targetable c = componentKind c /= Setup

-- | How a component would have to be named to be asked for on its own.
spellComponent :: Component -> Text
spellComponent c =
  componentPackage c
    <> ":"
    <> spellKind (componentKind c)
    <> ":"
    <> componentName c

-- | Render 'Kind' the way it would be accepted on the command line.
spellKind :: Kind -> Text
spellKind = \case
  Lib -> "lib"
  FLib -> "flib"
  Exe -> "exe"
  Test -> "test"
  Bench -> "bench"
  Setup -> "setup"

-- | A target, written the way it would have been given.
spellTarget :: Target -> Text
spellTarget = \case
  Everything -> "all"
  Called name -> name
  Qualified package kind name ->
    T.intercalate ":" (foldMap pure package <> [spellKind kind, name])
  File path -> T.pack path

-- | Every Haskell file a set of components holds, each named once, less
-- the ones the project's @.tiliaignore@ files exclude.
filesOfComponents :: ProjectRoot -> [Component] -> IO [FilePath]
filesOfComponents root components = do
  directories <- sourceDirectories components
  candidates <- concat <$> traverse present (Map.toList directories)
  sort <$> withoutIgnored (prPath root) candidates
  where
    present (directory, wanted) = do
      entries <- quietly [] (listDirectory directory)
      filterM
        (quietly False . doesFileExist)
        [joined directory entry | entry <- entries, admits wanted entry]

-- | The directories a set of components may hold files in, by canonical
-- paths, with what each may hold.
sourceDirectories :: [Component] -> IO (Map FilePath Wanted)
sourceDirectories components =
  Map.fromListWith (<>)
    <$> sequence
      [ (,wanted) <$> quietly d (canonicalizePath d)
      | c <- components,
        (written, wanted) <- Map.toList (componentSources c),
        let d = joined (componentRoot c) written
      ]

-- | The @.cabal@ files the project is made of, or why there are none: which
-- of its configuration files does not parse, or that they name none.
--
-- Its configuration files name them, possibly through globs, and where the
-- walk upwards found a @.cabal@ file rather than a @cabal.project@, that
-- file is one of them too.
packageFilesOf :: ProjectRoot -> IO (Either ProjectProblem [FilePath])
packageFilesOf root = do
  configs <- projectConfigFiles (prPath root)
  case traverse (uncurry (first . ProjectMalformed)) configs of
    Left problem -> pure (Left problem)
    Right parsed -> do
      found <-
        traverse
          (packageToCabalFile (prPath root))
          (concatMap packagesInProjectConfig parsed)
      pure $ case Set.toList (Set.fromList (marked <> concat found)) of
        [] -> Left (NoPackages (prPath root </> markerFile (prMarker root)))
        files -> Right files
  where
    marked = case prMarker root of
      PackageFile named -> [prPath root </> named]
      ProjectFile -> []

-- | The modules the project's own packages declare, whatever the conditions
-- in their @.cabal@ files, each with the names of those that declare it.
projectModules :: [FilePath] -> IO (Either ProjectProblem (Map Text (Set Text)))
projectModules files =
  fmap (Map.unionsWith (<>)) . sequence <$> traverse declaredIn files

-- | The modules a @.cabal@ file declares, each with the name of its package.
declaredIn :: FilePath -> IO (Either ProjectProblem (Map Text (Set Text)))
declaredIn file =
  bimap UnreadablePackage modulesOf <$> readPackageDescription file
  where
    modulesOf described =
      Map.fromList
        [ (name, Set.singleton (packageOf described))
        | name <- declaredModuleNames described
        ]

-- | The entries of a project configuration file's @packages@ and
-- @optional-packages@ fields, read with the parser @cabal@ reads them with,
-- and none from a field it cannot read.
packagesInProjectConfig :: [Field Position] -> [Text]
packagesInProjectConfig = concatMap $ \case
  Field (Name position name) ls
    | name `elem` ["packages", "optional-packages"] ->
        either (const []) (fmap T.pack) . snd . runParseResult $
          runFieldParser
            position
            (parsecLeadingOptCommaList parsecToken)
            cabalSpecLatest
            ls
    | otherwise -> []
  Section _ _ inner -> packagesInProjectConfig inner

-- | Turn one entry of a @packages@ field into the @.cabal@ files it names.
packageToCabalFile :: FilePath -> Text -> IO [FilePath]
packageToCabalFile root entry = do
  paths <- packageGlobToCabalFiles root (splitDirectories (T.unpack entry))
  concat <$> traverse asPackage paths
  where
    asPackage path
      | ".cabal" `isSuffixOf` path = do
          there <- quietly False (doesFileExist path)
          pure [path | there]
      | otherwise = cabalFilesIn path

-- | Resolve a path whose components may contain @*@, or be @**@, which
-- stands for any number of directories.
packageGlobToCabalFiles :: FilePath -> [String] -> IO [FilePath]
packageGlobToCabalFiles here = \case
  [] -> pure [here]
  ("." : rest) -> packageGlobToCabalFiles here rest
  components@("**" : rest) ->
    (<>)
      <$> packageGlobToCabalFiles here rest
      <*> entriesMatching (const True) components
  (component : rest)
    | '*' `elem` component -> entriesMatching (globMatching component) rest
    | otherwise -> packageGlobToCabalFiles (here </> component) rest
  where
    entriesMatching matching rest = do
      entries <- quietly [] (listDirectory here)
      concat
        <$> traverse
          (\e -> packageGlobToCabalFiles (here </> e) rest)
          (sort (filter matching entries))

-- | Does a name match a pattern with @*@ in it?
globMatching :: String -> String -> Bool
globMatching pattern name = case break (== '*') pattern of
  (before, []) -> before == name
  (before, _ : after) ->
    before `isPrefixOf` name
      && any (globMatching after) (tails (drop (length before) name))

-- | Every component one @.cabal@ file declares.
componentsInCabalFile :: FilePath -> IO (Either ProjectProblem [Component])
componentsInCabalFile cabalFile =
  readPackageDescription cabalFile >>= \case
    Left problem -> pure (Left (UnreadablePackage problem))
    Right described -> do
      let root = takeDirectory cabalFile
          declared = declaredComponents root described
      hasSetup <- quietly False (doesFileExist (root </> setupScript))
      pure . Right $
        declared
          <> [ Component
                 { componentPackage = packageOf described,
                   componentKind = Setup,
                   componentName = "setup",
                   componentRoot = root,
                   componentSources =
                     Map.singleton
                       "."
                       (Wanted Set.empty (Set.singleton setupScript))
                 }
             | hasSetup
             ]

-- | The directories a branch's declarations may be found in under one
-- source directory.
sourcesIn :: FilePath -> ComponentSection -> Map FilePath Wanted
sourcesIn d ComponentSection{..} =
  Map.fromListWith
    (<>)
    ( [ (joined d sub, Wanted (Set.singleton name) Set.empty)
      | (sub, name) <- sectionModules
      ]
        <> [ (joined d sub, Wanted Set.empty (Set.singleton name))
           | (sub, name) <- sectionEntries
           ]
    )

-- | The components of a parsed @.cabal@ file, in the order declared.
declaredComponents :: FilePath -> GenericPackageDescription -> [Component]
declaredComponents root described =
  [ made kind name branches
  | (kind, name, branches) <- packageComponents described
  ]
  where
    made kind name branches =
      Component
        { componentPackage = packageOf described,
          componentKind = kind,
          componentName = name,
          componentRoot = root,
          componentSources =
            Map.unionsWith
              (<>)
              [ sourcesIn d declared
              | branch <- branches,
                (d, declared) <- addedSources branch
              ]
        }
