{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Files remembered on disk between runs.
module Tilia.CacheSpec (spec) where

import Control.Monad (replicateM, replicateM_)
import Data.Choice (pattern Do)
import Data.Foldable (traverse_)
import Data.Text qualified as T
import System.Directory (createDirectory, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cache
import Tilia.TestUtils (withEnvironment)
import Tilia.Utils (inParallel)

spec :: Spec
spec = describe "a file of the cache" $ do
  it "gives back no half of what two writers write at once" $
    withSystemTempDirectory "tilia-cache" $ \dir -> do
      cache <-
        withEnvironment [("XDG_CACHE_HOME", dir)] (openCache (Do #useCache))
      let texts =
            [ T.unlines [T.replicate n "+" <> " " <> k | n <- [1 .. 200]]
            | k <- ["left", "right"]
            ]
          write = writeCacheFile cache ["file"]
          writing text = [] <$ replicateM_ 200 (write text)
          reading = replicateM 200 (readCacheFile cache ["file"] id)
      traverse_ write texts
      read' <-
        concat <$> inParallel id (fmap writing texts <> [reading, reading])
      filter (`notElem` fmap Just texts) read' `shouldBe` []

  it "is neither written nor read where the cache has nowhere to go" $
    withSystemTempDirectory "tilia-cache" $ \dir -> do
      let notADirectory = dir </> "file"
      writeFile notADirectory ""
      cache <-
        withEnvironment [("XDG_CACHE_HOME", notADirectory)] $
          openCache (Do #useCache)
      writeCacheFile cache ["file"] "text"
      readCacheFile cache ["file"] id `shouldReturn` Nothing

  it "leaves nothing behind where it cannot be written" $
    withSystemTempDirectory "tilia-cache" $ \dir -> do
      cache <-
        withEnvironment [("XDG_CACHE_HOME", dir)] (openCache (Do #useCache))
      [version] <- listDirectory (dir </> "tilia")
      let root = dir </> "tilia" </> version
      createDirectory (root </> "file")
      writeCacheFile cache ["file"] "text"
      listDirectory root `shouldReturn` ["file"]
