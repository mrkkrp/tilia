{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Benchmarks for solving a plan.
module Tilia.Bench.Solve (solveBenchmarks) where

import Control.Exception (evaluate)
import Control.Monad (unless, void)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Choice (pattern Do, pattern Don't)
import Data.Foldable (for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (for)
import System.Directory (createDirectoryIfMissing, findExecutable)
import System.Environment.Blank (setEnv)
import System.FilePath (takeDirectory, (<.>), (</>))

import Tilia.Bench.Cases (Benchmark (..), Stage (..))
import Tilia.Bench.Fixity (dependencies, resolved)
import Tilia.Cabal.Index (indexTable, readPackageIndex)
import Tilia.Cabal.Package (readPackageDescription)
import Tilia.Cabal.PackageCache
  ( hackageRepository,
    indexArchiveFile,
    indexTableFile,
    repositoryIn,
  )
import Tilia.Cabal.Plan (BuildPlan, getInstalledPackages)
import Tilia.Cabal.Project (Project (..), ProjectMarker (..))
import Tilia.Cabal.Solve (renderPlan, solvePlan, solvePlanWith)
import Tilia.Cache (openCache)
import Tilia.Corpus (Corpus (..), Source (..), corpusCache, hackagePackages)
import Tilia.PackageDb (InstalledPackage (..))
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.TestUtils (indexArchive)
import Tilia.Utils (readUtf8File, writeUtf8File)

-- | The benchmarks of solving, set up in the directory given when the first
-- of them runs.
--
-- They are set up after the other stages and add no handler around them,
-- since what those retire depends on what ran before them and on the stack
-- they run on. from-cache sets the environment it reads in when it is set
-- up and leaves it so, as saving and restoring what was there allocates as
-- much as that was long. The directory's path is to be as long on every
-- machine, since what reading the index and the cache allocates depends on
-- the length of their paths.
solveBenchmarks :: FilePath -> IO [Benchmark]
solveBenchmarks dir = do
  prepared <- newIORef Nothing
  filled <- newIORef False
  let prepare =
        readIORef prepared >>= \case
          Just tool -> pure tool
          Nothing -> do
            tool <- setUp dir
            writeIORef prepared (Just tool)
            pure tool
      recalled = do
        found <- getInstalledPackages =<< openCache (Do #useCache)
        repo <- hackageRepository []
        solvePlan
          (Do #useCache)
          (Don't #download)
          found
          repo
          ( Project
              (dir </> "project")
              (PackageFile "project.cabal")
              []
              [cabalFile dir]
          )
          []
          noProgressReporting
      recalling = do
        tool <- prepare
        for_ (environment tool) $ \(key, value) -> setEnv key value True
        done <- readIORef filled
        unless done $ void recalled >> writeIORef filled True
        pure (rendered =<< recalled)
  pure
    [ Benchmark Solve "from-index" (prepare >> pure (rendered =<< solving)),
      Benchmark Solve "from-cache" recalling
    ]
  where
    environment tool =
      [ ("PATH", takeDirectory tool),
        ("HOME", dir </> "home"),
        ("XDG_CONFIG_HOME", dir </> "config"),
        ("CABAL_CONFIG", ""),
        ("CABAL_DIR", dir </> "cabal"),
        ("XDG_CACHE_HOME", dir </> "cache")
      ]
    solving = do
      index <- readPackageIndex (repoIn dir)
      readPackageDescription (cabalFile dir) >>= \case
        Left _ -> fail "The project's description does not parse."
        Right d ->
          solvePlanWith installed index [] [(dir </> "project", d)] [] []
    installed =
      [ InstalledPackage n v (n <> "-" <> v) [] [] [] []
      | (n, v) <- ("ghc", "9.10.3") : dependencies
      ]

-- | Write an index of the Hackage corpus and the project into the directory
-- given, giving where @ghc-pkg@ is.
setUp :: FilePath -> IO FilePath
setUp dir = do
  corpus <- (</> corpusName hackagePackages) <$> corpusCache
  found <- for releases $ \release -> do
    let (name, version) = T.breakOnEnd "-" (T.pack release)
        named = T.unpack (T.dropEnd 1 name)
    fmap ((named </> T.unpack version </> named <.> "cabal",))
      <$> readUtf8File (corpus </> release </> named <.> "cabal")
  files <-
    maybe (fail "The Hackage corpus is not unpacked.") pure (sequence found)
  tool <-
    maybe (fail "There is no ghc-pkg on PATH.") pure
      =<< findExecutable "ghc-pkg"
  createDirectoryIfMissing True (repoIn dir)
  BL.writeFile archive (indexArchive files)
  BS.writeFile (repoIn dir </> indexTableFile)
    =<< indexTable archive noProgressReporting
  createDirectoryIfMissing True (takeDirectory (cabalFile dir))
  writeUtf8File (cabalFile dir) project
  pure tool
  where
    releases = case corpusSource hackagePackages of
      HackageReleases names -> names
      _ -> []
    archive = repoIn dir </> indexArchiveFile

-- | The directory of the repository of the index under the directory given.
repoIn :: FilePath -> FilePath
repoIn dir = repositoryIn (dir </> "cabal")

-- | The project's @.cabal@ file under the directory given.
cabalFile :: FilePath -> FilePath
cabalFile dir = dir </> "project" </> "project.cabal"

-- | How much a plan's rendering holds, which renders all of it.
rendered :: BuildPlan -> IO Int
rendered = evaluate . sum . fmap T.length . renderPlan

-- | A project depending on the packages whose every module the benchmarks
-- of fixity resolution read.
project :: Text
project =
  T.unlines
    [ "cabal-version: 2.4",
      "name: project",
      "version: 1.0",
      "library",
      "  build-depends: " <> T.intercalate ", " resolved
    ]
