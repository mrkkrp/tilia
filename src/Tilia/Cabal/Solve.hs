{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A build plan solved without @cabal@, for reading fixities rather than
-- for building.
module Tilia.Cabal.Solve
  ( solvePlan,
    solvePlanWith,
    checkoutsIn,
    renderPlan,
    parsePlan,
  )
where

import Control.Monad (when)
import Data.Choice (Choice, isTrue)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (rights)
import Data.Foldable (toList)
import Data.List (isPrefixOf, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.Fields
  ( Field (..),
    FieldLine (..),
    Name (..),
    SectionArg (..),
  )
import Distribution.Package (PackageIdentifier, pkgName, pkgVersion)
import Distribution.PackageDescription
  ( BuildInfo (..),
    CondBranch (..),
    CondTree (..),
    ConfVar,
    FlagAssignment,
    GenericPackageDescription (..),
    Library (..),
    PackageDescription (..),
    SetupBuildInfo (..),
    unPackageName,
  )
import Distribution.Parsec (Position, simpleParsec)
import Distribution.Pretty (prettyShow)
import Distribution.Types.Condition (Condition (Lit), simplifyCondition)
import Distribution.Types.Dependency
  ( Dependency (..),
    depPkgName,
    depVerRange,
  )
import Distribution.Version
  ( Version,
    VersionRange,
    intersectVersionRanges,
    removeUpperBound,
    withinRange,
  )
import System.Directory (getFileSize, getModificationTime, listDirectory)
import System.FilePath
  ( dropExtension,
    dropTrailingPathSeparator,
    takeDirectory,
    takeFileName,
    (</>),
  )

import Tilia.Cabal.Fetch (fetchIndex)
import Tilia.Cabal.Index
import Tilia.Cabal.Package
  ( BranchSections (..),
    ComponentSection (..),
    ComponentTree,
    conditionValues,
    packageComponents,
    packageOf,
    parsePackageDescription,
    readPackageDescription,
  )
import Tilia.Cabal.PackageCache (indexArchiveFile)
import Tilia.Cabal.Plan
import Tilia.Cabal.Project (Project (..), cabalFilesIn)
import Tilia.Cache (openCache)
import Tilia.Fixity.Cache (withCachedPlan)
import Tilia.PackageDb (InstalledPackage (..))
import Tilia.Terminal.Progress (ProgressCallbacks)
import Tilia.Utils (inParallel, sha256Of, sha256OfFile, tshow, withFallback)

-- | Solve a plan for a project's packages that holds every package any
-- branch of their components depends on.
--
-- A dependency is taken from a @source-repository-package@ @cabal@ has
-- checked out, else at the latest version that the bounds written for it
-- admit, installed and else in @cabal@'s index of Hackage, and else at the
-- latest installed or released. A package @cabal@ never builds anew, such
-- as @base@, is taken as installed whatever its bounds, and the upper
-- bounds the project's @allow-newer@ names are lifted. Where there is no
-- index, it is downloaded first.
--
-- The plan is remembered, and taken again while the packages installed, the
-- index, the project's configuration and the @.cabal@ files stay the same.
solvePlan ::
  -- | Whether to use the cache.
  Choice "useCache" ->
  -- | Whether to download the index where there is none.
  Choice "download" ->
  -- | Every package the compiler can see.
  [InstalledPackage] ->
  -- | The repository's directory in the package cache.
  FilePath ->
  -- | The project.
  Project ->
  -- | What its cabal scripts depend on.
  [Dependency] ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO BuildPlan
solvePlan caching downloading installed repo project scripts progress = do
  cache <- openCache caching
  when (isTrue downloading) (fetchIndex repo progress)
  let fields = concatMap snd (projectConfigFiles project)
      cabalFiles = projectPackages project
  checkouts <- checkoutsIn fields (projectPath project)
  stamp <- planStamp installed repo fields (cabalFiles <> checkouts) scripts
  withCachedPlan cache (projectPath project) stamp parsePlan renderPlan $ do
    index <- readPackageIndex repo
    own <- described cabalFiles
    checkedOut <- described checkouts
    solvePlanWith installed index fields own checkedOut scripts

-- | A stamp for what a plan is solved from: the packages installed, the
-- index, the project's configuration, @.cabal@ files, and what cabal
-- scripts depend on.
planStamp ::
  -- | The packages installed.
  [InstalledPackage] ->
  -- | The repository's directory in the package cache.
  FilePath ->
  -- | The fields of the project's configuration.
  [Field Position] ->
  -- | The @.cabal@ files.
  [FilePath] ->
  -- | What cabal scripts depend on.
  [Dependency] ->
  IO Text
planStamp installed repo fields cabalFiles scripts = do
  index <- withFallback "none" $ do
    size <- getFileSize archive
    time <- getModificationTime archive
    pure (T.unwords [T.pack archive, tshow size, tshow time])
  hashes <- traverse (withFallback "" . sha256OfFile) cabalFiles
  pure . sha256Of . T.unlines $
    [T.unwords [ipName p, ipVersion p, ipId p] | p <- installed]
      <> [index, tshow fields]
      <> zipWith (\f hash -> T.unwords [T.pack f, hash]) cabalFiles hashes
      <> fmap (T.pack . prettyShow) scripts
  where
    archive = repo </> indexArchiveFile

-- | Render a plan as lines, for 'parsePlan' to read.
renderPlan :: BuildPlan -> [Text]
renderPlan plan =
  ("compiler " <> bpCompiler plan) : concatMap package (bpPackages plan)
  where
    package p =
      T.unwords ["package", ppName p, ppVersion p, kind (ppSource p)]
        : [ T.unwords ["flags", T.pack (prettyShow (ppFlags p))]
          | ppFlags p /= mempty
          ]
          <> case ppSource p of
            RepoPackage (Just hash) -> ["hash " <> hash]
            LocalPackage dir -> ["dir " <> T.pack dir]
            CheckedOut dir -> ["dir " <> T.pack dir]
            _ -> []
    kind = \case
      PreExisting -> "installed"
      LocalPackage _ -> "local"
      RepoPackage _ -> "repo"
      CheckedOut _ -> "checkout"

-- | Parse what 'renderPlan' rendered.
parsePlan :: [Text] -> Maybe BuildPlan
parsePlan = \case
  l : rest
    | Just compiler <- T.stripPrefix "compiler " l ->
        BuildPlan compiler <$> packages rest
  _ -> Nothing
  where
    packages = \case
      [] -> Just []
      l : rest -> case T.words l of
        ["package", name, version, kind] -> do
          let (details, more) = break ("package " `T.isPrefixOf`) rest
              detail k = listToMaybe (mapMaybe (T.stripPrefix k) details)
          source <- case kind of
            "installed" -> Just PreExisting
            "local" -> LocalPackage . T.unpack <$> detail "dir "
            "repo" -> Just (RepoPackage (detail "hash "))
            "checkout" -> CheckedOut . T.unpack <$> detail "dir "
            _ -> Nothing
          flags <-
            maybe (Just mempty) (simpleParsec . T.unpack) (detail "flags ")
          (PlanPackage name version source flags :) <$> packages more
        _ -> Nothing

-- | 'solvePlan', given what it would find out from the machine.
solvePlanWith ::
  -- | Every package the compiler can see.
  [InstalledPackage] ->
  -- | @cabal@'s index of Hackage, where there is one.
  Maybe PackageIndex ->
  -- | The fields of the project's configuration.
  [Field Position] ->
  -- | The project's packages, each with its directory.
  [(FilePath, GenericPackageDescription)] ->
  -- | The packages @cabal@ has checked out, each with its directory.
  [(FilePath, GenericPackageDescription)] ->
  -- | What the project's cabal scripts depend on.
  [Dependency] ->
  IO BuildPlan
solvePlanWith installed index fields own checkouts scripts = do
  picked <-
    widened
      ownNames
      ( bounded
          ( concatMap (\(_, d) -> lifting (packageOf d) (everyDependency d)) own
              <> lifting scriptPackage scripts
          )
      )
  pure
    BuildPlan
      { bpCompiler = maybe "" (("ghc-" <>) . T.pack . prettyShow) compiler,
        bpPackages =
          fmap (uncurry local) own
            <> nubOrdOn (\p -> (ppName p, ppVersion p)) picked
      }
  where
    compiler =
      listToMaybe
        [ v
        | p <- installed,
          ipName p == "ghc",
          Just v <- [simpleParsec (T.unpack (ipVersion p))]
        ]
    ownNames = Set.fromList (fmap (packageOf . snd) own)
    units = Map.fromList [(ipId p, p) | p <- installed]
    checkedOut =
      Map.fromListWith (\_ first' -> first') $
        [(packageOf d, (dir, d)) | (dir, d) <- checkouts]
    widened seen wanted
      | Map.null fresh = pure []
      | otherwise = do
          picks <- catMaybes <$> inParallel pick (Map.toList fresh)
          more <-
            widened
              (Set.union seen (Map.keysSet fresh))
              (bounded (concatMap snd picks))
          pure (concatMap fst picks <> more)
      where
        fresh = Map.withoutKeys wanted seen
    pick (name, range) =
      foldr
        (\candidate rest -> candidate >>= maybe rest (pure . Just))
        (pure Nothing)
        [ traverse
            ( \(dir, d) ->
                (,) [(local dir d){ppSource = CheckedOut dir}] <$> needsOf d
            )
            (Map.lookup name checkedOut),
          pure (fromInstalled (\v -> pinned || withinRange v range)),
          released (`withinRange` range),
          pure (fromInstalled (const True)),
          released (const True)
        ]
      where
        pinned = name `elem` nonReinstallable
        found =
          [ (v, p)
          | p <- installed,
            ipName p == name,
            Just v <- [simpleParsec (T.unpack (ipVersion p))]
          ]
        fromInstalled admitted = do
          v <- latestOf [admitted] (fmap fst found)
          p <- lookup v found
          pure (closureOf p, [])
        released admitted =
          traverse (fromIndex name admitted) index >>= \case
            Just (Just (p, d)) -> Just . (,) [p] <$> needsOf d
            _ -> pure Nothing
    closureOf p = go Set.empty [p]
      where
        go _ [] = []
        go visited (q : rest)
          | Set.member (ipId q) visited = go visited rest
          | otherwise =
              PlanPackage (ipName q) (ipVersion q) PreExisting mempty
                : go
                  (Set.insert (ipId q) visited)
                  (mapMaybe (`Map.lookup` units) (ipDepends q) <> rest)
    local dir d =
      PlanPackage
        { ppName = packageOf d,
          ppVersion =
            T.pack (prettyShow (pkgVersion (package (packageDescription d)))),
          ppSource = LocalPackage dir,
          ppFlags = flagsOf d
        }
    needsOf d =
      lifting (packageOf d) . filter ((/= packageOf d) . depName)
        <$> libraryDependencies compiler (flagsOf d) d
    flagsOf d = Map.findWithDefault mempty (packageOf d) flags
    flags = projectFlags fields (fmap (packageOf . snd) (own <> checkouts))
    lifting package = fmap $ \dep@(Dependency name range libraries) ->
      if newerAllowed fields package (depName dep)
        then Dependency name (removeUpperBound range) libraries
        else dep

-- | The name @cabal@ gives the package it makes of a cabal script, which a
-- project's @allow-newer@ may name.
scriptPackage :: Text
scriptPackage = "fake-package"

-- | The latest release of a package in an index that passes a test,
-- preferring those its maintainers prefer, as a package of the plan with
-- what it describes.
fromIndex ::
  -- | The package.
  Text ->
  -- | The test.
  (Version -> Bool) ->
  -- | The index.
  PackageIndex ->
  IO (Maybe (PlanPackage, GenericPackageDescription))
fromIndex name admitted index = do
  preferred <- preferredVersions index name
  let liked v = all (withinRange v) preferred
  case latestOf
    [\v -> liked v && admitted v, admitted]
    (indexedVersions index name) of
    Nothing -> pure Nothing
    Just version -> do
      hash <- indexedTarballHash index name version
      cabalFile <- indexedCabalFile index name version
      pure $
        (,)
          PlanPackage
            { ppName = name,
              ppVersion = T.pack (prettyShow version),
              ppSource = RepoPackage hash,
              ppFlags = mempty
            }
          <$> ( either (const Nothing) Just . parsePackageDescription path
                  =<< cabalFile
              )
  where
    path = T.unpack name <> ".cabal"

-- | The latest of the versions given that passes the first test any of
-- them passes.
latestOf :: [Version -> Bool] -> [Version] -> Maybe Version
latestOf tests versions =
  listToMaybe (concatMap (`filter` sortOn Down versions) tests)

-- | The packages @cabal@ never builds anew but takes as the compiler has
-- them installed.
nonReinstallable :: [Text]
nonReinstallable =
  [ "base",
    "ghc",
    "ghc-bignum",
    "ghc-internal",
    "ghc-prim",
    "integer-gmp",
    "integer-simple",
    "template-haskell"
  ]

-- | Every package any branch of any component of a package depends on, and
-- its @Setup.hs@.
everyDependency :: GenericPackageDescription -> [Dependency]
everyDependency d =
  [ dep
  | (_, _, branches) <- packageComponents d,
    b <- branches,
    dep <- targetBuildDepends (sectionInfo (ownSection b))
  ]
    <> foldMap setupDepends (setupBuildInfo (packageDescription d))

-- | What the libraries of a package depend on in the branches a build with
-- the compiler and flags given may take.
libraryDependencies ::
  -- | The compiler's version.
  Maybe Version ->
  -- | The flags, the rest at their defaults.
  FlagAssignment ->
  -- | The package.
  GenericPackageDescription ->
  IO [Dependency]
libraryDependencies compiler flags d = do
  valueOf <- conditionValues (pure compiler) flags d
  pure $
    concatMap
      (dependsIn valueOf)
      (toList (condLibrary d) <> fmap snd (condSubLibraries d))

-- | What a library depends on in the branches a build may take, both sides
-- of a condition it cannot settle.
dependsIn ::
  -- | The value a build gives each variable a condition asks about.
  (ConfVar -> Either ConfVar Bool) ->
  -- | The library.
  ComponentTree Library ->
  [Dependency]
dependsIn valueOf node =
  targetBuildDepends (libBuildInfo (condTreeData node))
    <> concatMap taken (condTreeComponents node)
  where
    taken (CondBranch condition yes no) =
      case fst (simplifyCondition condition valueOf) of
        Lit True -> dependsIn valueOf yes
        Lit False -> foldMap (dependsIn valueOf) no
        _ -> dependsIn valueOf yes <> foldMap (dependsIn valueOf) no

-- | Each package dependencies name, with every range written for it
-- together.
bounded :: [Dependency] -> Map Text VersionRange
bounded deps =
  Map.fromListWith
    intersectVersionRanges
    [(depName dep, depVerRange dep) | dep <- deps]

-- | The flags a project's configuration sets for each package, by name, in
-- its @constraints@, in its top-level @flags@ for its own packages and
-- checkouts, and in its @package@ sections.
projectFlags ::
  -- | The configuration.
  [Field Position] ->
  -- | The names of its own packages and checkouts.
  [Text] ->
  Map Text FlagAssignment
projectFlags fields own =
  Map.fromListWith (flip (<>)) $
    [ (fromMaybe named (T.stripPrefix "any." named), assigned)
    | Field (Name _ "constraints") ls <- fields,
      constraint <- T.splitOn "," (fieldText ls),
      named : rest <- [T.words constraint],
      Just assigned <- [assignment (filter signed rest)]
    ]
      <> [ (name, assigned)
         | Field (Name _ "flags") ls <- fields,
           Just assigned <- [flagsIn ls],
           name <- own
         ]
      <> [ (T.decodeUtf8Lenient named, assigned)
         | Section (Name _ "package") [SecArgName _ named] inner <- fields,
           Field (Name _ "flags") ls <- inner,
           Just assigned <- [flagsIn ls]
         ]
  where
    signed w = any (`T.isPrefixOf` w) ["+", "-"]
    flagsIn ls = assignment (fmap orOn (T.words (fieldText ls)))
    orOn w = if signed w then w else "+" <> w
    assignment = \case
      [] -> Nothing
      ws -> simpleParsec (T.unpack (T.unwords ws))

-- | Whether a project's configuration lifts, in its @allow-newer@, the
-- upper bounds a package puts on another.
newerAllowed ::
  -- | The configuration.
  [Field Position] ->
  -- | The package depending.
  Text ->
  -- | The package depended on.
  Text ->
  Bool
newerAllowed fields dependent dependency =
  or
    [ case T.splitOn ":" (T.strip item) of
        [subject] -> names dependency subject
        [scope, subject] ->
          names dependent (nameOf scope)
            && names dependency (T.dropWhile (== '^') subject)
        _ -> False
    | Field (Name _ "allow-newer") ls <- fields,
      item <- T.splitOn "," (fieldText ls)
    ]
  where
    names name w = w `elem` ["*", "all", name]
    nameOf w =
      maybe
        w
        (T.pack . unPackageName . pkgName)
        (simpleParsec (T.unpack w) :: Maybe PackageIdentifier)

-- | The text of a field's lines, joined by spaces.
fieldText :: [FieldLine Position] -> Text
fieldText ls = T.unwords [T.decodeUtf8Lenient l | FieldLine _ l <- ls]

-- | The package a dependency names.
depName :: Dependency -> Text
depName = T.pack . unPackageName . depPkgName

-- | Read the descriptions of packages, passing over those that do not
-- parse.
described :: [FilePath] -> IO [(FilePath, GenericPackageDescription)]
described cabalFiles =
  rights
    <$> traverse
      (\f -> fmap (takeDirectory f,) <$> readPackageDescription f)
      cabalFiles

-- | The @.cabal@ files of the packages @cabal@ has checked out under a
-- project's @dist-newstyle@ for the @source-repository-package@ stanzas of
-- its configuration, in the order of their directories.
--
-- A directory is taken as a stanza's where it is named after the stanza's
-- location as @cabal@ names it, its hash aside, as a checkout no stanza
-- names any more stays behind.
checkoutsIn ::
  -- | The fields of the project's configuration.
  [Field Position] ->
  -- | The project.
  FilePath ->
  IO [FilePath]
checkoutsIn fields projectDir = withFallback [] $ do
  entries <- filter named . sort <$> listDirectory src
  concat <$> traverse (cabalFilesIn . (src </>)) entries
  where
    src = projectDir </> "dist-newstyle" </> "src"
    named entry =
      or
        [ (stem <> "-") `isPrefixOf` entry
        | Section (Name _ "source-repository-package") _ inner <- fields,
          Field (Name _ "location") ls <- inner,
          let base =
                dropExtension . takeFileName . dropTrailingPathSeparator $
                  T.unpack (fieldText ls),
          stem <- [base, if length base <= 10 then base else take 9 base <> "_"]
        ]
