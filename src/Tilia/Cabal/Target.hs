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
    TargetProblem (..),
    describeTargetProblem,
    targetSelectsComponent,
    spellComponent,
    componentsOfTarget,
    filesOfTargets,
    projectComponents,
    projectModules,
  )
where

import Control.Monad (filterM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (first)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Distribution.PackageDescription (GenericPackageDescription (..))
import System.Directory
  ( canonicalizePath,
    doesFileExist,
    listDirectory,
  )
import System.FilePath (takeDirectory, takeExtension, (</>))

import Tilia.Cabal.Package
  ( ComponentSection (..),
    Kind (..),
    PackageProblem,
    addedSources,
    declaredModuleNames,
    describePackageProblem,
    isDeclaredModule,
    packageComponents,
    packageOf,
    readPackageDescription,
    setupScripts,
    sourceExtensions,
  )
import Tilia.Cabal.Project (Project (..))
import Tilia.Ignore (Ignored, withoutIgnored)
import Tilia.Literate (markdownExtensions)
import Tilia.Utils (pathSegmentsUnder, tshow, withFallback)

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

-- | Read a target as it was written on the command line, where one with the
-- extension of a Haskell source or Markdown file names that file.
parseTarget :: String -> Either Text Target
parseTarget written
  | takeExtension written `elem` (sourceExtensions <> markdownExtensions) =
      Right (File written)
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
    -- | Its package's @.cabal@ file.
    componentCabalFile :: FilePath,
    -- | The directories its declared files may be in, relative to the
    -- directory of 'componentCabalFile', across all of its conditional
    -- branches.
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

-- | Why a run could not work out what to format.
data TargetProblem
  = -- | The packages of the project could not be read, and why.
    UnreadableProject PackageProblem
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
  UnreadableProject problem -> describePackageProblem problem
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
  Project ->
  Target ->
  IO (Either TargetProblem [Component])
componentsOfTarget project target =
  (>>= componentsSelectedBy target) . first UnreadableProject
    <$> projectComponents project

-- | Every file the targets select in the project, sorted and each once: the
-- files of the components they name and the files they name, less those
-- the project ignores.
filesOfTargets ::
  -- | The project.
  Project ->
  -- | Its components.
  [Component] ->
  -- | What is ignored.
  Ignored ->
  -- | The targets.
  [Target] ->
  IO (Either TargetProblem [FilePath])
filesOfTargets project found ignored targets = runExceptT $ do
  components <-
    except (concat <$> traverse (`componentsSelectedBy` found) targets)
  named <- traverse (ExceptT . namedFile project) [file | File file <- targets]
  ofComponents <- lift (filesOfComponents ignored components)
  kept <- lift (withoutIgnored ignored named)
  pure (Set.toAscList (Set.fromList (ofComponents <> kept)))

-- | Every component of the project.
projectComponents :: Project -> IO (Either PackageProblem [Component])
projectComponents project =
  fmap concat . sequence
    <$> traverse componentsInCabalFile (projectPackages project)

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
  Project ->
  -- | The file, as written.
  FilePath ->
  IO (Either TargetProblem FilePath)
namedFile project written =
  doesFileExist written >>= \case
    False -> pure (Left (NoSuchFile written))
    True -> do
      file <- canonicalizePath written
      pure $ case pathSegmentsUnder (projectPath project) file of
        Nothing -> Left (NotInProject written (projectPath project))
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
-- the ones the project ignores.
filesOfComponents ::
  -- | What is ignored.
  Ignored ->
  -- | The components.
  [Component] ->
  IO [FilePath]
filesOfComponents ignored components = do
  directories <-
    Map.fromListWith (<>)
      <$> sequence
        [ (,wanted) <$> withFallback d (canonicalizePath d)
        | c <- components,
          (written, wanted) <- Map.toList (componentSources c),
          let d = takeDirectory (componentCabalFile c) </> written
        ]
  candidates <- concat <$> traverse present (Map.toList directories)
  sort <$> withoutIgnored ignored candidates
  where
    present (directory, wanted) = do
      entries <- withFallback [] (listDirectory directory)
      filterM
        (withFallback False . doesFileExist)
        [directory </> entry | entry <- entries, admits wanted entry]

-- | The modules the project's own packages declare, whatever the conditions
-- in their @.cabal@ files, each with the names of those that declare it.
projectModules :: Project -> IO (Either PackageProblem (Map Text (Set Text)))
projectModules project =
  fmap (Map.unionsWith (<>)) . sequence
    <$> traverse declaredIn (projectPackages project)

-- | The modules a @.cabal@ file declares, each with the name of its package.
declaredIn :: FilePath -> IO (Either PackageProblem (Map Text (Set Text)))
declaredIn file = fmap modulesOf <$> readPackageDescription file
  where
    modulesOf described =
      Map.fromList
        [ (name, Set.singleton (packageOf described))
        | name <- declaredModuleNames described
        ]

-- | Every component one @.cabal@ file declares.
componentsInCabalFile :: FilePath -> IO (Either PackageProblem [Component])
componentsInCabalFile cabalFile =
  readPackageDescription cabalFile >>= traverse componentsOf
  where
    root = takeDirectory cabalFile
    componentsOf described = do
      setups <-
        filterM (withFallback False . doesFileExist . (root </>)) setupScripts
      pure $
        declaredComponents cabalFile described
          <> [ Component
                 { componentPackage = packageOf described,
                   componentKind = Setup,
                   componentName = "setup",
                   componentCabalFile = cabalFile,
                   componentSources =
                     Map.singleton
                       "."
                       (Wanted Set.empty (Set.fromList setups))
                 }
             | not (null setups)
             ]

-- | The directories a branch's declarations may be found in under one
-- source directory.
sourcesIn :: FilePath -> ComponentSection -> Map FilePath Wanted
sourcesIn d ComponentSection{..} =
  Map.fromListWith
    (<>)
    ( [ (d </> sub, Wanted (Set.singleton name) Set.empty)
      | (sub, name) <- sectionModules
      ]
        <> [ (d </> sub, Wanted Set.empty (Set.singleton name))
           | (sub, name) <- sectionEntries
           ]
    )

-- | The components of a parsed @.cabal@ file, in the order declared.
declaredComponents ::
  -- | The file.
  FilePath ->
  -- | What it describes.
  GenericPackageDescription ->
  [Component]
declaredComponents cabalFile described =
  [ made kind name branches
  | (kind, name, branches) <- packageComponents described
  ]
  where
    made kind name branches =
      Component
        { componentPackage = packageOf described,
          componentKind = kind,
          componentName = name,
          componentCabalFile = cabalFile,
          componentSources =
            Map.unionsWith
              (<>)
              [ sourcesIn d declared
              | branch <- branches,
                (d, declared) <- addedSources branch
              ]
        }
