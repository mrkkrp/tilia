{-# LANGUAGE OverloadedStrings #-}

-- | Downloading into the package cache.
module Tilia.Cabal.FetchSpec (spec) where

import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Fetch (fetchIndex)
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.Utils (readUtf8File, writeUtf8File)

spec :: Spec
spec = describe "the index of Hackage" $
  it "is left alone where it is there, though it cannot be read" $
    withSystemTempDirectory "tilia-repo" $ \repo -> do
      writeUtf8File (repo </> "01-index.tar") "not an archive"
      fetchIndex repo noProgressReporting
      readUtf8File (repo </> "01-index.tar")
        `shouldReturn` Just "not an archive"
      doesFileExist (repo </> "01-index.tar.idx") `shouldReturn` False
      doesFileExist (repo </> "hackage-security-lock") `shouldReturn` False
