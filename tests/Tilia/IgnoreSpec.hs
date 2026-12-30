{-# LANGUAGE OverloadedStrings #-}

-- | Ignore files written the way @.gitignore@ files are.
module Tilia.IgnoreSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import System.Directory (emptyPermissions, setPermissions)
import System.FilePath (splitDirectories, takeDirectory, (</>))
import Test.Hspec

import Tilia.Ignore
import Tilia.TestUtils (butNot, underAsciiLocale, withFiles)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = do
  describe "an ignore file" $ do
    it "lets a later pattern win, and ! re-include" $ do
      "*.hs\n!keep.hs\n" `ignores` ["a.hs"] `butNot` ["keep.hs"]
      "!keep.hs\n*.hs\n" `ignores` ["a.hs", "keep.hs"] `butNot` []

    it "cannot re-include a file whose directory it excluded" $ do
      "lib/\n!lib/keep.hs\n"
        `ignores` ["lib/keep.hs", "lib/drop.hs"]
        `butNot` []
      "lib/*\n!lib/keep.hs\n" `ignores` ["lib/drop.hs"] `butNot` ["lib/keep.hs"]

    it "reads lines ended with a carriage return" $
      "*.hs\r\n!keep.hs\r\n" `ignores` ["a.hs"] `butNot` ["keep.hs"]

    it "reads its first line past a byte order mark" $
      "\xFEFF*.hs\n" `ignores` ["a.hs"] `butNot` []

  describe "ignore files in several directories" $ do
    it "match from their own directories" $
      nested
        [([], ""), (["src"], "/x/\n")]
        ["src/x/B.hs"]
        ["x/B.hs", "src/A.hs"]

    it "let the deeper file win" $
      nested
        [([], "*.hs\n"), (["src"], "!A.hs\n")]
        ["B.hs", "src/x/B.hs"]
        ["src/A.hs"]

    it "cannot re-include what a file above excluded the directory of" $
      nested [([], "q/\n"), (["q"], "!gen/\n")] ["q/gen/G.hs"] []

    it "do not exclude the directory they are in" $
      nested [(["src"], "/*\n!/keep.hs\n")] ["src/a.hs"] ["src/keep.hs"]

  describe "a file of a project" $ do
    it "is ignored by the .tiliaignore files above it, whether it exists or not" $
      withProject $ \root -> do
        isIgnoredInProject root (root </> "src" </> "Generated.hs")
          `shouldReturn` True
        isIgnoredInProject root (root </> "src" </> "inner" </> "A.hs-boot")
          `shouldReturn` True
        isIgnoredInProject
          root
          (root </> "src" </> "inner" </> ".." </> "Generated.hs")
          `shouldReturn` True
        isIgnoredInProject root (root </> "src" </> "New.hs")
          `shouldReturn` False

    it "is ignored by a .tiliaignore that is not ASCII under any locale" $
      withProject $ \root -> do
        writeUtf8File (root </> ".tiliaignore") $
          "# generated code — do not format\nsrc/Generated.hs\n"
        let generated = root </> "src" </> "Generated.hs"
        underAsciiLocale (isIgnoredInProject root generated)
          `shouldReturn` True

    it "is not ignored by a .tiliaignore that cannot be read" $
      withProject $ \root -> do
        setPermissions (root </> ".tiliaignore") emptyPermissions
        let generated = root </> "src" </> "Generated.hs"
        withoutIgnored root [generated] `shouldReturn` [generated]

    it "is left out of the files given, which keep their order" $
      withProject $ \root -> do
        let new = root </> "src" </> "New.hs"
            generated = root </> "src" </> "Generated.hs"
            top = root </> "A.hs"
            boot = root </> "src" </> "inner" </> "B.hs-boot"
            inner = root </> "src" </> "inner" </> "B.hs"
        withoutIgnored root [new, generated, top, boot, inner]
          `shouldReturn` [new, top, inner]

    it "is not ignored when it is outside of the project" $
      withProject $ \root ->
        isIgnoredInProject root (takeDirectory root </> "Generated.hs")
          `shouldReturn` False

-- | A project with @src/Generated.hs@, which its root's @.tiliaignore@
-- ignores, and a @.tiliaignore@ in @src/inner@ ignoring boot files.
withProject :: (FilePath -> Expectation) -> Expectation
withProject =
  withFiles
    [ (".tiliaignore", "src/Generated.hs\n"),
      ("src" </> "Generated.hs", "module Generated where\n"),
      ("src" </> "inner" </> ".tiliaignore", "*.hs-boot\n")
    ]

-- | Check which of the paths a single ignore file at the root ignores.
ignores :: Text -> [FilePath] -> [FilePath] -> Expectation
ignores content = nested [([], content)]

-- | Check which paths ignore files in several directories ignore.
nested :: [([FilePath], Text)] -> [FilePath] -> [FilePath] -> Expectation
nested files ignored kept =
  fmap (isIgnored rules . splitDirectories) (ignored <> kept)
    `shouldBe` fmap (const True) ignored <> fmap (const False) kept
  where
    rules =
      Map.fromList [(directory, parseIgnoreFile t) | (directory, t) <- files]
