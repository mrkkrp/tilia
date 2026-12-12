{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Downloading into the package cache.
module Tilia.Cabal.FetchSpec (spec) where

import Codec.Compression.GZip qualified as GZip
import Data.ByteString.Lazy qualified as BL
import Data.Choice (pattern Do)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List qualified
import Data.Text (Text)
import Network.HTTP.Req (renderUrl)
import System.Directory (doesFileExist, getFileSize)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Fetch
  ( fetchIndex,
    fetchUninstalledWith,
    tarballUrl,
    unpackIndex,
  )
import Tilia.Cabal.PackageCache (indexArchiveFile, indexTableFile)
import Tilia.Cabal.Plan (BuildPlan (..), PackageSource (..), PlanPackage (..))
import Tilia.PackageDb
  ( Installed (..),
    InstalledPackage (..),
    readInstalledPackages,
  )
import Tilia.Terminal.Progress (WorkUnit (..), noProgressReporting)
import Tilia.TestUtils (indexArchive, recording, withEnvironment)
import Tilia.Utils (readUtf8File, writeUtf8File)

spec :: Spec
spec = do
  describe "the index of Hackage" $
    it "is left alone where it is there, though it cannot be read" $
      withSystemTempDirectory "tilia-repo" $ \repo -> do
        writeUtf8File (repo </> indexArchiveFile) "not an archive"
        fetchIndex repo noProgressReporting
        readUtf8File (repo </> indexArchiveFile)
          `shouldReturn` Just "not an archive"
        doesFileExist (repo </> indexTableFile) `shouldReturn` False
        doesFileExist (repo </> "hackage-security-lock") `shouldReturn` False

  describe "a gzipped index" $
    it "unpacks to its archive, saying how far it has got in it" $
      withSystemTempDirectory "tilia-index" $ \dir -> do
        let compressed = dir </> "01-index.tar.gz"
            unpacked = dir </> "01-index.tar"
        BL.writeFile compressed (GZip.compress (indexArchive files))
        (progress, said) <- recording
        withBinaryFile unpacked WriteMode $ \h ->
          unpackIndex compressed h progress
        BL.readFile unpacked `shouldReturn` indexArchive files
        size <- fromIntegral <$> getFileSize compressed
        events <- said
        take 1 events `shouldBe` [Left (IndexBytesUnpacked, Just size)]
        sum [n | Right (n, _) <- events] `shouldBe` size
        [what | Right (_, what) <- events]
          `shouldSatisfy` all (== "01-index.tar.gz")

  describe "a release's tarball"
    $ it "is where Hackage serves it"
    $ renderUrl (tarballUrl "foo-1.0")
      `shouldBe` "https://hackage.haskell.org/package/foo-1.0/foo-1.0.tar.gz"

  fetching
  where
    files = [("foo/1.0/foo.cabal", "name: foo\nversion: 1.0\n")]

-- | Fetching the sources a plan is short of.
fetching :: Spec
fetching = describe "fetching what a plan is short of" $ do
  it "fetches nothing where every dependency is installed" $ do
    installed <- installedPackages <$> readInstalledPackages
    case installed of
      [] -> expectationFailure "nothing installed where this runs"
      p : _ ->
        withFetching $ \fetchedFor ->
          fetchedFor [fromHackage (ipName p) (ipVersion p)] `shouldReturn` []

  it "fetches what is not installed" $
    withFetching $ \fetchedFor ->
      Data.List.sort
        <$> fetchedFor [unavailable, fromHackage "tilia-nowhere-either" "1.0"]
        `shouldReturn` ["tilia-nowhere-either", "tilia-nowhere-installed"]

  it "fetches again what an earlier fetch did not bring in" $
    withFetching $ \fetchedFor -> do
      fetchedFor [unavailable] `shouldReturn` ["tilia-nowhere-installed"]
      fetchedFor [unavailable] `shouldReturn` ["tilia-nowhere-installed"]
  where
    unavailable = fromHackage "tilia-nowhere-installed" "1.0"
    fromHackage name version =
      PlanPackage name version (RepoPackage Nothing) mempty

-- | Run something given a way to see which packages fetching what a plan
-- of the packages given is short of asks for, failing to bring them in,
-- with a package cache and a cache of its own.
withFetching :: (([PlanPackage] -> IO [Text]) -> Expectation) -> Expectation
withFetching act =
  withSystemTempDirectory "tilia-fetching" $ \dir ->
    withEnvironment
      [("CABAL_DIR", dir), ("XDG_CACHE_HOME", dir </> "cache")]
      (act (fetchedFor dir))
  where
    fetchedFor dir packages = do
      asked <- newIORef []
      let fetch p _ = modifyIORef' asked (ppName p :)
      fetchUninstalledWith
        fetch
        (Do #useCache)
        dir
        (BuildPlan "ghc-0.0" packages)
        noProgressReporting
      readIORef asked
