{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A project's build plan, the environment it is read in, and where the
-- sources of its packages are.
module Tilia.Cabal.Plan
  ( -- * Packages
    PlanPackage (..),
    PackageSource (..),
    isFetchable,
    sourceHashOf,
    cacheKey,

    -- * Plans
    BuildPlan (..),
    plannedCompiler,
    plannedFlags,
    generatedModules,
    tokenForBuildPlan,
    tokenForEnvAndBuildPlan,
    getInstalledPackages,

    -- * Macros
    macrosOf,

    -- * Sources
    sourcesShortOf,
    plannedTarballs,
  )
where

import Control.Monad (filterM)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List qualified
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as T
import Distribution.PackageDescription (FlagAssignment)
import Distribution.Version (Version, mkVersion)
import System.Directory (doesFileExist)

import Tilia.Cabal.PackageCache (hackageRepository, tarballFile)
import Tilia.Cabal.Project (projectConfigFiles)
import Tilia.Cache (Cache, PlanToken (..))
import Tilia.Cpp.Macros (Macros (..), underscored, versionMacros)
import Tilia.Fixity.Cache
import Tilia.PackageDb
import Tilia.Utils (sha256Of)

----------------------------------------------------------------------------
-- Packages

-- | One package of a build plan.
data PlanPackage = PlanPackage
  { -- | The package's name.
    ppName :: Text,
    -- | Its version.
    ppVersion :: Text,
    -- | Where its source is.
    ppSource :: PackageSource,
    -- | The value the plan gives each of its flags.
    ppFlags :: FlagAssignment
  }
  deriving (Eq, Show)

-- | Where a package's source is.
data PackageSource
  = -- | Already installed, so @cabal@ will not build it.
    --
    -- Not the same as "ships with the compiler", though it includes those.
    PreExisting
  | -- | A directory on this machine—the project being formatted, or a
    -- sibling of it in the same repository.
    LocalPackage FilePath
  | -- | Fetched from Hackage as a tarball, with the SHA-256 the index signs
    -- for it.
    RepoPackage (Maybe Text)
  | -- | A @source-repository-package@, found unpacked under the project's
    -- own @dist-newstyle@.
    CheckedOut FilePath
  deriving (Eq, Show)

-- | Is there a tarball to go and read?
isFetchable :: PlanPackage -> Bool
isFetchable p = case ppSource p of
  RepoPackage _ -> True
  _ -> False

-- | The SHA-256 the plan expects this package's tarball to have.
sourceHashOf :: PlanPackage -> Maybe Text
sourceHashOf p = case ppSource p of
  RepoPackage hash -> hash
  _ -> Nothing

-- | How a package's cached answers are filed.
cacheKey :: PlanPackage -> Text
cacheKey p =
  ppName p
    <> "-"
    <> ppVersion p
    <> maybe "" (("-" <>) . T.take 16) (sourceHashOf p)

----------------------------------------------------------------------------
-- Plans

-- | A resolved build plan.
data BuildPlan = BuildPlan
  { -- | The compiler, as the plan names it, such as @ghc-9.14.2@.
    bpCompiler :: Text,
    -- | Every package of the plan.
    bpPackages :: [PlanPackage]
  }
  deriving (Eq, Show)

-- | The version of GHC a plan is for, where it is for GHC.
plannedCompiler :: BuildPlan -> Maybe Version
plannedCompiler plan =
  mkVersion . fmap fromInteger <$> compilerNumbers plan

-- | The numbers of the version of GHC a plan is for, where it is for GHC.
compilerNumbers :: BuildPlan -> Maybe [Integer]
compilerNumbers = (numberedVersion =<<) . T.stripPrefix "ghc-" . bpCompiler

-- | A version as its numbers, or 'Nothing' where any of them is not one.
numberedVersion :: Text -> Maybe [Integer]
numberedVersion = traverse number . T.splitOn "."
  where
    number part = case T.decimal part of
      Right (n, rest) | T.null rest -> Just n
      _ -> Nothing

-- | The flags the plan gives each of the project's own packages, by name.
plannedFlags :: BuildPlan -> Map Text FlagAssignment
plannedFlags plan =
  Map.fromList
    [ (ppName p, ppFlags p)
    | p@PlanPackage{ppSource = LocalPackage _} <- bpPackages plan
    ]

-- | The modules @cabal@ writes itself for a plan's packages.
generatedModules :: BuildPlan -> Set Text
generatedModules plan =
  Set.fromList
    [ prefix <> underscored (ppName p)
    | p <- bpPackages plan,
      prefix <- ["Paths_", "PackageInfo_"]
    ]

-- | The token of a plan read in this run's environment.
tokenForBuildPlan :: BuildPlan -> IO PlanToken
tokenForBuildPlan plan = do
  environment <- compilerIdentity
  pure (tokenForEnvAndBuildPlan environment plan)

-- | The token of a plan read in an environment, a hash of both.
tokenForEnvAndBuildPlan ::
  -- | The environment, as 'compilerIdentity' gives it.
  Text ->
  -- | The plan.
  BuildPlan ->
  PlanToken
tokenForEnvAndBuildPlan environment plan =
  PlanToken
    . T.take 16
    . sha256Of
    $ T.intercalate
      "\n"
      ( environment
          : bpCompiler plan
          : Data.List.sort (fmap cacheKey (bpPackages plan))
      )

-- | Every package the compiler can see.
getInstalledPackages :: Cache t -> IO [InstalledPackage]
getInstalledPackages cache = do
  compiler <- compilerIdentity
  installedPackages
    <$> withCachedDatabases cache compiler readInstalledPackages

----------------------------------------------------------------------------
-- Macros

-- | The version macros a plan settles.
macrosOf :: BuildPlan -> Macros
macrosOf plan =
  ( versionMacros
      (compilerNumbers plan)
      (Map.mapMaybe sole versions)
  )
    { macroPlannedPackages =
        Just (Set.fromList [underscored (ppName p) | p <- bpPackages plan])
    }
  where
    versions =
      Map.fromListWith
        Set.union
        [ (ppName p, Set.singleton v)
        | p <- bpPackages plan,
          Just v <- [numberedVersion (ppVersion p)]
        ]
    sole vs = case Set.toList vs of
      [v] -> Just v
      _ -> Nothing

----------------------------------------------------------------------------
-- Sources

-- | The packages the plan expects to fetch whose sources are not here, with
-- where each would be.
sourcesShortOf ::
  Cache t -> FilePath -> BuildPlan -> IO [(PlanPackage, FilePath)]
sourcesShortOf cache projectDir plan = do
  repo <- hackageRepository =<< projectConfigFiles projectDir
  let tarballs = filter (isFetchable . fst) (plannedTarballs repo plan)
  absent <- filterM (fmap not . doesFileExist . snd) tarballs
  if null absent
    then pure []
    else do
      installed <- getInstalledPackages cache
      pure (filter (not . builtAlready installed . fst) absent)

-- | Has the compiler got this package already?
builtAlready :: [InstalledPackage] -> PlanPackage -> Bool
builtAlready installed p = any matches installed
  where
    matches i = ipName i == ppName p && ipVersion i == ppVersion p

-- | Every planned package whose source could be in the package cache, with
-- where that would be.
plannedTarballs ::
  -- | The repository's directory in the package cache.
  FilePath ->
  -- | The plan.
  BuildPlan ->
  [(PlanPackage, FilePath)]
plannedTarballs repo plan =
  [ (p, tarballFile repo (ppName p) (ppVersion p))
  | p <-
      nubOrdOn
        (\p -> (ppName p, ppVersion p))
        [p | p <- bpPackages plan, not (isLocal p)]
  ]
  where
    isLocal p = case ppSource p of
      LocalPackage _ -> True
      CheckedOut _ -> True
      _ -> False
