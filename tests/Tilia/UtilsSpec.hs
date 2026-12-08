{-# LANGUAGE OverloadedStrings #-}

-- | Miscellaneous utilities.
module Tilia.UtilsSpec (spec) where

import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.TestUtils (withBytes)
import Tilia.Utils (readUtf8File')

spec :: Spec
spec =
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
