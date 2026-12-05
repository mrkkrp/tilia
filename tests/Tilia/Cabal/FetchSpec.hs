{-# LANGUAGE OverloadedStrings #-}

-- | Downloading into the package cache.
module Tilia.Cabal.FetchSpec (spec) where

import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Fetch (fetchIndex)
import Tilia.Cabal.PackageCache (indexArchiveFile)
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.Utils (readUtf8File, writeUtf8File)

spec :: Spec
spec = describe "the index of Hackage" $
  it "is left alone where it is there, though it cannot be read" $
    withSystemTempDirectory "tilia-repo" $ \repo -> do
      writeUtf8File (repo </> indexArchiveFile) "not an archive"
      fetchIndex repo noProgressReporting
      readUtf8File (repo </> indexArchiveFile)
        `shouldReturn` Just "not an archive"
      doesFileExist (repo </> indexArchiveFile <> ".idx") `shouldReturn` False
      doesFileExist (repo </> "hackage-security-lock") `shouldReturn` False
