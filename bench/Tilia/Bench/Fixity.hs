{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | What the benchmarks of fixity resolution measure: reading every module
-- of a few packages of the Hackage corpus out of their tarballs, the same
-- out of a cache that an earlier reading filled, and decoding every
-- interface of a few packages the compiler ships with.
module Tilia.Bench.Fixity
  ( withFixityBenchmarks,
    resolved,
    dependencies,
  )
where

import Control.DeepSeq (force)
import Control.Exception (bracket_, evaluate)
import Control.Monad (filterM, join, unless)
import Data.ByteString qualified as BS
import Data.Choice (pattern Do, pattern Don't)
import Data.Foldable (find, for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (for)
import System.Directory
  ( createDirectoryIfMissing,
    createFileLink,
    doesFileExist,
    removePathForcibly,
  )
import System.FilePath ((<.>), (</>))
import System.Process (getCurrentPid)
import Text.Printf (printf)

import Tilia.Bench.Cases (Benchmark (..), Stage (..))
import Tilia.Cabal.Package (newPackageReader)
import Tilia.Cabal.Plan
import Tilia.Cabal.Tarball (packageModules)
import Tilia.Cache
  ( Cache,
    PlanToken (..),
    WithPlanToken (..),
    openCacheWithPlanToken,
  )
import Tilia.Corpus (Corpus (..), Source (..), corpusCache, hackagePackages)
import Tilia.Fixity.Interface (decodeInterface)
import Tilia.Fixity.Interface.Summary (summarizeInterface)
import Tilia.Fixity.Resolver
import Tilia.PackageDb
  ( Installed (..),
    InstalledPackage (..),
    readInstalledPackages,
  )
import Tilia.TestUtils (withEnvironment)

-- | The packages of the Hackage corpus whose every module is read.
resolved :: [Text]
resolved =
  [ "lens",
    "aeson",
    "megaparsec",
    "servant",
    "conduit",
    "vector",
    "text",
    "free",
    "optics",
    "semigroupoids",
    "pandoc-types",
    "mtl"
  ]

-- | The packages of the Hackage corpus the libraries of the resolved ones
-- depend on, which the plan holds with their tarballs.
heldDependencies :: [Text]
heldDependencies =
  [ "QuickCheck",
    "ansi-terminal",
    "attoparsec",
    "bifunctors",
    "comonad",
    "contravariant",
    "dlist",
    "exceptions",
    "hashable",
    "http-types",
    "optparse-applicative",
    "parser-combinators",
    "profunctors",
    "random",
    "resourcet",
    "scientific",
    "stm",
    "tasty",
    "th-abstraction",
    "time",
    "transformers",
    "unordered-containers",
    "uuid-types"
  ]

-- | The packages the compiler ships with whose every interface is decoded.
decoded :: [Text]
decoded =
  [ "base",
    "ghc-internal",
    "containers",
    "template-haskell",
    "bytestring",
    "text"
  ]

-- | The packages the corpus's packages depend on and it does not hold, at
-- the versions the compiler ships or versions those packages accept, which
-- the plan names so that the macros of their versions are defined.
--
-- The plan is a fixed input rather than a model of a build: a regression
-- shows because every run reads the same branches of the same conditionals,
-- and how close the plan comes to one cabal would solve only changes which
-- branches those are, and so how the work is weighted. It need not follow
-- the base compiler or the corpus.
dependencies :: [(Text, Text)]
dependencies =
  [ ("StateVar", "1.2.2"),
    ("array", "0.5.8.0"),
    ("base", "4.20.2.0"),
    ("binary", "0.8.9.3"),
    ("bytestring", "0.12.2.0"),
    ("containers", "0.7"),
    ("deepseq", "1.5.0.0"),
    ("directory", "1.3.8.5"),
    ("distributive", "0.6.3"),
    ("filepath", "1.5.4.0"),
    ("ghc-prim", "0.12.0"),
    ("http-media", "0.8.1.1"),
    ("indexed-traversable", "0.1.5"),
    ("mono-traversable", "1.0.21.0"),
    ("os-string", "2.0.7"),
    ("primitive", "0.9.1.0"),
    ("process", "1.6.26.1"),
    ("tagged", "0.8.11"),
    ("tasty-inspection-testing", "0.2.1"),
    ("template-haskell", "2.22.0.0"),
    ("unix", "2.8.7.0")
  ]

-- | Set the benchmarks of fixity resolution up in a directory of their own,
-- run what is given on the directory and on them, and remove the directory.
--
-- The directory's path is as long on every machine, since what reading the
-- cache and the tarballs allocates depends on the length of their paths.
withFixityBenchmarks ::
  (FilePath -> [Benchmark] -> IO a) -> IO (Either Text a)
withFixityBenchmarks use = case releases of
  Left problem -> pure (Left problem)
  Right (toResolve, held) -> do
    pid <- getCurrentPid
    let dir = printf "/tmp/tilia-bench-%010d" (fromIntegral pid :: Int)
    bracket_
      (createDirectoryIfMissing True (dir </> "tarballs"))
      (removePathForcibly dir)
      (fixityBenchmarks dir toResolve held >>= traverse (use dir))
  where
    releases =
      (,)
        <$> traverse corpusRelease resolved
        <*> traverse corpusRelease heldDependencies

-- | The release of a package the Hackage corpus holds.
corpusRelease :: Text -> Either Text String
corpusRelease name =
  maybe (Left ("The Hackage corpus holds no " <> name <> ".")) Right $
    find ((== name) . ppName . planned) releases
  where
    releases = case corpusSource hackagePackages of
      HackageReleases names -> names
      _ -> []

-- | The benchmarks of fixity resolution, set up in the directory given.
fixityBenchmarks ::
  -- | The directory to set them up in.
  FilePath ->
  -- | The releases whose every module is read.
  [String] ->
  -- | The releases the plan holds besides them.
  [String] ->
  IO (Either Text [Benchmark])
fixityBenchmarks dir toResolve held = do
  corpus <- (</> corpusName hackagePackages) <$> corpusCache
  let releases = toResolve <> held
      tarballOf release = dir </> "tarballs" </> release <.> "tar.gz"
      tarballs = [(planned release, tarballOf release) | release <- releases]
      plan =
        BuildPlan
          { bpCompiler = "ghc-9.10.3",
            bpPackages =
              [PlanPackage n v PreExisting mempty | (n, v) <- dependencies]
                <> fmap fst tarballs
          }
      fetched release = corpus </> release <.> "tar.gz"
  missing <- filterM (fmap not . doesFileExist . fetched) releases
  case missing of
    release : _ ->
      pure (Left ("No tarball at " <> T.pack (fetched release) <> "."))
    [] -> do
      for_ releases $ \release ->
        createFileLink (fetched release) (tarballOf release)
      none <- openCacheWithPlanToken (Don't #useCache) benchmarksToken
      cache <- cacheUnder (dir </> "cache")
      interfaces <- interfacesOf decoded
      let reading kept modules = do
            packageReader <-
              newPackageReader
                (plannedCompiler plan)
                (plannedFlags plan)
                []
                (const Nothing)
            resolver <-
              newResolverWith [FromSource] kept [] tarballs packageReader plan
            pure $ do
              answers <-
                traverse (askModule resolver Nothing . (Nothing,)) modules
              length <$> evaluate (force answers)
      packages <- for toResolve $ \release -> do
        modules <- fromMaybe [] <$> packageModules (tarballOf release)
        filled <- newIORef False
        let recalling = do
              done <- readIORef filled
              unless done $ do
                _ <- join (reading cache modules)
                writeIORef filled True
              reading cache modules
        pure
          [ Benchmark Resolve (T.pack release) (reading none modules),
            Benchmark Recall (T.pack release) recalling
          ]
      pure . Right $
        concat packages
          <> [ Benchmark Decode name (decoding files)
             | (name, files) <- interfaces
             ]
  where
    decoding files = do
      fresh <- evaluate (force [(m, BS.copy bytes) | (m, bytes) <- files])
      pure $
        length . catMaybes
          <$> evaluate
            ( force
                [ either
                    (const Nothing)
                    (summarizeInterface m)
                    (decodeInterface bytes)
                | (m, bytes) <- fresh
                ]
            )

-- | A release of the Hackage corpus as a package of the plan.
planned :: String -> PlanPackage
planned release =
  let (name, version) = T.breakOnEnd "-" (T.pack release)
   in PlanPackage (T.dropEnd 1 name) version PreExisting mempty

-- | A cache of fixities in a directory.
cacheUnder :: FilePath -> IO (Cache 'WithPlanToken)
cacheUnder dir =
  withEnvironment
    [("XDG_CACHE_HOME", dir)]
    (openCacheWithPlanToken (Do #useCache) benchmarksToken)

-- | The token of the plan the benchmarks resolve under.
benchmarksToken :: PlanToken
benchmarksToken = PlanToken "benchmarks"

-- | The interfaces of every module of the installed packages named, each
-- package by its name and version.
interfacesOf :: [Text] -> IO [(Text, [(Text, BS.ByteString)])]
interfacesOf names = do
  installed <- installedPackages <$> readInstalledPackages
  for [p | n <- names, p <- installed, ipName p == n] $ \p -> do
    files <- for (ipModules p) $ \m -> do
      let file = T.unpack (T.replace "." "/" m) <.> "hi"
      found <- filterM doesFileExist [dir </> file | dir <- ipImportDirs p]
      for (listToMaybe found) (fmap ((,) m) . BS.readFile)
    pure (ipName p <> "-" <> ipVersion p, catMaybes files)
