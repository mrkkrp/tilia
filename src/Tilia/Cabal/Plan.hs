{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A project's build plan, and where the sources of its packages are.
module Tilia.Cabal.Plan
  ( -- * Build plans
    PlanPackage (..),
    PackageSource (..),
    isFetchable,
    sourceHashOf,
    cacheKey,
    BuildPlan (..),
    getInstalledPackages,
    tokenForEnvAndBuildPlan,
    tokenForBuildPlan,
    macrosOf,
    versionMacros,
    plannedCompiler,
    plannedFlags,
    generatedModules,

    -- * Sources
    sourcesShortOf,
    plannedTarballs,
    packageCacheRoot,
    guessedPackageCacheRoot,
    hackageByDefault,
  )
where

import Control.Monad (filterM)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (fromRight, rights)
import Data.Foldable (toList)
import Data.List qualified
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Read qualified as T
import Distribution.Fields (Field (..), FieldLine (..), Name (..), readFields)
import Distribution.PackageDescription (FlagAssignment)
import Distribution.Parsec (Position)
import Distribution.Version (Version, mkVersion)
import System.Directory
  ( XdgDirectory (XdgCache, XdgConfig),
    doesFileExist,
    getAppUserDataDirectory,
    getXdgDirectory,
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Info qualified

import Tilia.Cabal.Project (projectConfigFiles)
import Tilia.Cpp.Macros (Macros (..))
import Tilia.Fixity.Cache
import Tilia.Fixity.PackageDb
import Tilia.Utils (quietly, sha256Of)

----------------------------------------------------------------------------
-- The plan

-- | One package of a build plan.
data PlanPackage = PlanPackage
  { -- | Package name
    ppName :: Text,
    -- | Package version
    ppVersion :: Text,
    -- | Package source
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

-- | Every package the compiler can see.
getInstalledPackages :: Cache -> IO [InstalledPackage]
getInstalledPackages cache = do
  compiler <- compilerIdentity
  cachedInstalled cache compiler >>= \case
    Just packages -> pure packages
    Nothing -> do
      found <- readInstalledPackages
      storeInstalled cache compiler found
      pure (installedPackages found)

-- | Summarize a 'BuildPlan', and the environment it will be read in, by
-- hashing over both.
tokenForBuildPlan :: BuildPlan -> IO PlanToken
tokenForBuildPlan plan = do
  environment <- compilerIdentity
  pure (tokenForEnvAndBuildPlan environment plan)

-- | Similar to 'tokenForBuildPlan', but allows passing a compiler identity
-- as an argument.
tokenForEnvAndBuildPlan :: Text -> BuildPlan -> PlanToken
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

-- | A resolved build plan.
data BuildPlan = BuildPlan
  { bpCompiler :: Text,
    bpPackages :: [PlanPackage]
  }
  deriving (Eq, Show)

-- | The version macros a plan settles.
macrosOf :: BuildPlan -> Macros
macrosOf plan =
  ( versionMacros
      (numberedVersion =<< T.stripPrefix "ghc-" (bpCompiler plan))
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

-- | The version macros the compiler's version and each package's settle.
versionMacros ::
  -- | The compiler's version.
  Maybe [Integer] ->
  -- | Each package's version, by name.
  Map Text [Integer] ->
  Macros
versionMacros given versions =
  mempty
    { macroExactVersions =
        Map.fromList
          ( [ ("MIN_VERSION_" <> underscored name, version)
            | (name, version) <- Map.toList versions
            ]
              <> [("MIN_VERSION_GLASGOW_HASKELL", v) | v <- toList compiler]
          ),
      macroExactNumbers =
        Map.fromList
          [ entry
          | (major : minor : patches) <- toList compiler,
            entry <-
              [ ("__GLASGOW_HASKELL__", major * 100 + minor),
                ("__GLASGOW_HASKELL_PATCHLEVEL1__", nth 0 patches),
                ("__GLASGOW_HASKELL_PATCHLEVEL2__", nth 1 patches)
              ]
          ],
      macroUndefined =
        if null compiler
          then Set.empty
          else Set.fromList ["__MHS__", "__HUGS__"]
    }
  where
    compiler = case given of
      Just parts@(_ : _ : _) -> Just (take 4 (parts <> repeat 0))
      _ -> Nothing
    nth i xs = if i < length xs then xs !! i else 0

-- | The version of GHC a plan is for, where it is for GHC.
plannedCompiler :: BuildPlan -> Maybe Version
plannedCompiler plan =
  mkVersion . fmap fromInteger
    <$> (numberedVersion =<< T.stripPrefix "ghc-" (bpCompiler plan))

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

-- | A package's name as a module name spells it, which is with the hyphens
-- turned into underscores. @cabal@ does this for the version macros and for
-- the modules it generates alike.
underscored :: Text -> Text
underscored = T.map (\c -> if c == '-' then '_' else c)

-- | A version as its numbers, or 'Nothing' where any of them is not one.
numberedVersion :: Text -> Maybe [Integer]
numberedVersion = traverse number . T.splitOn "."
  where
    number part = case T.decimal part of
      Right (n, rest) | T.null rest -> Just n
      _ -> Nothing

----------------------------------------------------------------------------
-- Sources

-- | The packages the plan expects to fetch whose sources are not here, with
-- where each would be.
sourcesShortOf :: Cache -> FilePath -> BuildPlan -> IO [(PlanPackage, FilePath)]
sourcesShortOf cache projectDir plan = do
  tarballs <- filter (isFetchable . fst) <$> plannedTarballs projectDir plan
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
  -- | The project the plan is for.
  FilePath ->
  -- | The plan.
  BuildPlan ->
  IO [(PlanPackage, FilePath)]
plannedTarballs projectDir plan = do
  cacheRoot <- packageCacheRoot projectDir
  pure
    [ (p, tarballFor cacheRoot p)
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

-- | Where @cabal@ keeps the package sources it downloads for the project in
-- the directory given, one directory per repository it downloads from: where
-- the project's configuration or the user's names, or else where it keeps
-- them by default.
packageCacheRoot :: FilePath -> IO FilePath
packageCacheRoot projectDir = do
  project <- concat . rights . fmap snd <$> projectConfigFiles projectDir
  user <- userConfiguration
  maybe guessedPackageCacheRoot pure . listToMaybe $
    [ T.unpack (T.strip (T.decodeUtf8Lenient value))
    | Field (Name _ "remote-repo-cache") [FieldLine _ value] <- project <> user
    ]

-- | The fields of the user's configuration of @cabal@, none where it has
-- none or it does not parse.
userConfiguration :: IO [Field Position]
userConfiguration = quietly [] $ do
  given <- lookupEnv "CABAL_CONFIG"
  cabalDir <- lookupEnv "CABAL_DIR"
  xdg <- quietly Nothing (Just <$> getXdgDirectory XdgConfig "cabal")
  appData <- getAppUserDataDirectory "cabal"
  let places = case (given, cabalDir) of
        (Just file, _) -> [file]
        (_, Just dir) -> [dir </> "config"]
        _ -> [d </> "config" | d <- toList xdg <> [appData]]
  filterM doesFileExist places >>= \case
    [] -> pure []
    file : _ -> fromRight [] . readFields <$> BS.readFile file

-- | Where @cabal@ probably keeps its downloaded packages.
guessedPackageCacheRoot :: IO FilePath
guessedPackageCacheRoot =
  lookupEnv "CABAL_DIR" >>= \case
    Just dir -> pure (dir </> "packages")
    Nothing -> do
      places <- cabalDirs
      found <- filterM holdsAnIndex (toList places)
      pure (fromMaybe (NE.head places) (listToMaybe found))
  where
    holdsAnIndex dir =
      quietly False $
        doesFileExist (dir </> hackageByDefault </> "01-index.tar")

-- | Every directory @cabal@ could be keeping a package cache in, the
-- platform's own default first.
cabalDirs :: IO (NonEmpty FilePath)
cabalDirs = do
  appData <- getAppUserDataDirectory "cabal"
  xdg <- quietly Nothing (Just <$> getXdgDirectory XdgCache "cabal")
  pure . fmap (</> "packages") $ case xdg of
    Just dir | not onWindows -> dir :| [appData]
    Just dir -> appData :| [dir]
    Nothing -> appData :| []

-- | Whether this is a Windows build, for the places that differ there.
onWindows :: Bool
onWindows = System.Info.os == "mingw32"

-- | The repository @cabal@ would have kept a package's sources under.
hackageByDefault :: FilePath
hackageByDefault = "hackage.haskell.org"

-- | Where a package's source tarball is, or where fetching would put it.
tarballFor :: FilePath -> PlanPackage -> FilePath
tarballFor cacheRoot p =
  cacheRoot
    </> hackageByDefault
    </> T.unpack (ppName p)
    </> T.unpack (ppVersion p)
    </> T.unpack (ppName p <> "-" <> ppVersion p <> ".tar.gz")
