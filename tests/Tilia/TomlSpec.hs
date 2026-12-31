{-# LANGUAGE OverloadedStrings #-}

-- | A project's @tilia.toml@, read as TOML.
module Tilia.TomlSpec (spec) where

import Data.Text (Text)
import System.Directory (emptyPermissions, setPermissions)
import System.FilePath ((</>))
import Test.Hspec

import Tilia.TestUtils (withFiles)
import Tilia.Toml

spec :: Spec
spec = do
  describe "a tilia.toml is refused where" $ do
    it "it is not TOML" $ do
      "column-limit" `fails` (1, "parse error: unexpected end-of-input")
      "column-limit = " `fails` (1, "parse error: unexpected end-of-input")

    it "a number begins with a zero" $
      "column-limit = 0100"
        `fails` (1, "lexical error: leading zero prohibited")

    it "a key is given twice" $
      "column-limit = 100\n\ncolumn-limit = 90\n"
        `fails` (3, "column-limit is already set")

  describe "reading a project's tilia.toml" $ do
    it "gives nothing where the project has none" $
      withFiles [] $ \root ->
        fmap (() <$) <$> readTiliaToml root `shouldReturn` Right Nothing

    it "reads it past a byte order mark" $
      withFiles [(tiliaTomlFile, "\xFEFF\&column-limit = 100\n")] $ \root ->
        fmap (() <$) <$> readTiliaToml root `shouldReturn` Right (Just ())

    it "says why it cannot read it without naming it" $
      withFiles [(tiliaTomlFile, "column-limit = 100\n")] $ \root -> do
        setPermissions (root </> tiliaTomlFile) emptyPermissions
        fmap (() <$) <$> readTiliaToml root
          `shouldReturn` Left (TiliaTomlUnreadable "permission denied")

  describe "saying what is wrong with a tilia.toml" $ do
    it "names the line that is wrong" $
      describeTiliaTomlProblem
        (TiliaTomlMalformed 2 "there is no setting width")
        `shouldBe` "line 2: there is no setting width"

    it "says why it cannot be read" $
      describeTiliaTomlProblem (TiliaTomlUnreadable "permission denied")
        `shouldBe` "permission denied"

-- | Check that a tilia.toml is refused at a line, for a reason.
fails ::
  -- | The file's text.
  Text ->
  -- | The number of the line, and why.
  (Int, Text) ->
  Expectation
fails written (n, why) =
  () <$ parseTiliaToml written `shouldBe` Left (TiliaTomlMalformed n why)
