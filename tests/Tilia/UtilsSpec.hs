{-# LANGUAGE OverloadedStrings #-}

-- | Miscellaneous utilities.
module Tilia.UtilsSpec (spec) where

import Control.Concurrent (getNumCapabilities, threadDelay)
import Data.ByteString qualified as BS
import Data.IORef
import Data.Text.Encoding qualified as T
import GHC.Clock (getMonotonicTime)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.TestUtils (withBytes)
import Tilia.Utils (inParallel, readUtf8File')

spec :: Spec
spec = do
  describe "reading a file" $ do
    it "reads it as UTF-8" $
      withBytes (T.encodeUtf8 "-- λ über ✓\n") $ \path ->
        readUtf8File' path `shouldReturn` Right "-- λ über ✓\n"

    it "reads it as UTF-8 whatever the machine's locale is" $
      withBytes (BS.pack [0xC3, 0xA9, 0x0A]) $ \path ->
        readUtf8File' path `shouldReturn` Right "é\n"

    it "says so when it is not UTF-8 at all" $
      withBytes (BS.pack [0x6D, 0xFF, 0xFE, 0x0A]) $ \path ->
        readUtf8File' path `shouldReturn` Left "it is not valid UTF-8"

    it "says so when it is not there, without naming it again" $
      withSystemTempDirectory "tilia" $ \directory ->
        readUtf8File' (directory </> "gone.hs")
          `shouldReturn` Left "does not exist"

    it "hands over the line endings it found, rather than the platform's" $
      withBytes "module A where\r\n" $ \path ->
        readUtf8File' path `shouldReturn` Right "module A where\r\n"

  describe "running over many files at once" $ do
    it "answers in the order it was asked, not the order it finished" $ do
      answers <-
        inParallel
          (\n -> threadDelay (1000 * (40 - n)) >> pure n)
          [1 .. 20 :: Int]
      answers `shouldBe` [1 .. 20]

    it "runs every one of them exactly once" $ do
      seen <- newIORef (0 :: Int)
      _ <-
        inParallel
          (\_ -> atomicModifyIORef' seen (\n -> (n + 1, ())))
          [1 .. 500 :: Int]
      readIORef seen `shouldReturn` 500

    it "copes with having nothing to do" $
      inParallel pure ([] :: [Int]) `shouldReturn` []

    it "passes on what one of them throws rather than waiting for it" $
      inParallel (\n -> if n == 3 then error "boom" else pure n) [1 .. 8 :: Int]
        `shouldThrow` errorCall "boom"

    it "really does run them at once" $ do
      capabilities <- getNumCapabilities
      let rounds = ceiling (20 / fromIntegral capabilities :: Double) :: Int
      started <- getMonotonicTime
      _ <- inParallel (\_ -> threadDelay 100000) [1 .. 20 :: Int]
      finished <- getMonotonicTime
      (finished - started) `shouldSatisfy` (< fromIntegral rounds * 0.1 + 0.4)
