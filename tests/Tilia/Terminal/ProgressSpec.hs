{-# LANGUAGE OverloadedStrings #-}

-- | Saying how far some work has got.
module Tilia.Terminal.ProgressSpec (spec) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.FilePath ((</>))
import System.IO
  ( IOMode (WriteMode),
    hFlush,
    hSetEncoding,
    stderr,
    utf8,
    withFile,
  )
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Terminal (outputWidth)
import Tilia.Terminal.Palette (Coloration (..), Palette (..))
import Tilia.Terminal.Progress
import Tilia.TestUtils (withStreams)

spec :: Spec
spec = do
  line
  announcement

-- | The line saying how far some work has got.
line :: Spec
line = describe "the line saying how far some work has got" $ do
  it "opens with a spinner where the summary lines wear their mark" $
    progressLine Plain 0 halfway
      `shouldBe` "  [⠋] Downloading ━━━━━━━━━━──────────   5/10 aeson-2.3.3.0"

  it "turns the spinner from one frame to the next" $
    progressLine Plain 1 halfway `shouldSatisfy` T.isPrefixOf "  [⠙]"

  it "is full once everything is in" $
    progressLine Plain 0 halfway{progressDone = 10}
      `shouldSatisfy` T.isInfixOf (T.replicate 20 "━")

  it "counts a file in megabytes" $
    progressLine
      Plain
      0
      ( Progress
          IndexBytesDownloaded
          (Just (140 * mb))
          (35 * mb)
          "01-index.tar.gz"
      )
      `shouldBe` "  [⠋] Downloading ━━━━━───────────────   35/140 MB 01-index.tar.gz"

  it "says what is being done" $
    progressLine
      Plain
      0
      ( Progress
          IndexBytesUnpacked
          (Just (140 * mb))
          (70 * mb)
          "01-index.tar.gz"
      )
      `shouldBe` "  [⠋] Unpacking ━━━━━━━━━━──────────   70/140 MB 01-index.tar.gz"

  it "counts what is done, with an empty bar, where the total is unknown" $
    progressLine
      Plain
      0
      (Progress IndexBytesDownloaded Nothing (35 * mb) "01-index.tar.gz")
      `shouldBe` "  [⠋] Downloading ────────────────────  35 MB 01-index.tar.gz"

  it "cuts a name too long to fit from the left" $ do
    let cut = progressLine Plain 0 halfway{progressLast = T.replicate 60 "x"}
    T.length cut `shouldBe` outputWidth
    cut `shouldSatisfy` T.isInfixOf " …x"
  where
    mb = 1024 * 1024
    halfway =
      Progress
        { progressUnit = Packages,
          progressTotal = Just 10,
          progressDone = 5,
          progressLast = "aeson-2.3.3.0"
        }

-- | Announcing some work where standard error is not a terminal.
announcement :: Spec
announcement = describe "the announcement of some work off a terminal" $ do
  it "counts packages, one or more" $ do
    announced Packages (Just 1) `shouldReturn` "  [↓] Downloading 1 package\n"
    announced Packages (Just 80)
      `shouldReturn` "  [↓] Downloading 80 packages\n"

  it "names the package index, with its size where that is known" $ do
    announced IndexBytesDownloaded (Just (135 * 1024 * 1024))
      `shouldReturn` "  [↓] Downloading the package index, 135 MB\n"
    announced IndexBytesDownloaded Nothing
      `shouldReturn` "  [↓] Downloading the package index\n"

  it "says what is being done" $
    announced IndexBytesUnpacked (Just (135 * 1024 * 1024))
      `shouldReturn` "  [↓] Unpacking the package index, 135 MB\n"

  it "names building the table of the package index" $
    announced IndexBytesTabulated (Just (1010 * 1024 * 1024))
      `shouldReturn` "  [↓] Tabulating the package index, 1010 MB\n"

  it "says nothing where there is nothing to do" $
    announced Packages (Just 0) `shouldReturn` ""

-- | What starting work counted in a unit announces where standard error is
-- a file.
announced ::
  -- | The unit.
  WorkUnit ->
  -- | How much there is to do, where that is known.
  Maybe Int ->
  IO Text
announced unit total =
  withSystemTempDirectory "tilia-progress" $ \dir -> do
    let path = dir </> "err"
    withFile path WriteMode $ \file ->
      withStreams file file $ do
        hSetEncoding stderr utf8
        withProgress (Palette Plain Plain) $ \progress ->
          progressInit progress unit total
        hFlush stderr
    T.decodeUtf8 <$> BS.readFile path
