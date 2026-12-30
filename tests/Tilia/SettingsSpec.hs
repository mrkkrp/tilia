{-# LANGUAGE OverloadedStrings #-}

-- | The settings a project writes in its @tilia.toml@.
module Tilia.SettingsSpec (spec) where

import Data.Text (Text)
import System.Directory (emptyPermissions, setPermissions)
import System.FilePath ((</>))
import Test.Hspec

import Tilia.Settings
import Tilia.TestUtils (withFiles)

spec :: Spec
spec = do
  describe "a settings file" $ do
    it "that is empty sets nothing" $
      parseSettings "" `shouldBe` Right nothingSet

    it "that holds only comments and empty lines sets nothing" $
      parseSettings "# Nothing here.\n\n   # Nor here.\n"
        `shouldBe` Right nothingSet

    it "sets the column limit" $
      "column-limit = 100\n" `limitsAt` 100

    it "reads a key and a value however they are spaced" $ do
      "column-limit=100" `limitsAt` 100
      "   column-limit   =   90   " `limitsAt` 90

    it "reads a comment after a value" $
      "column-limit = 100 # a hundred columns" `limitsAt` 100

    it "reads a value with a sign" $
      "column-limit = +100" `limitsAt` 100

    it "reads lines that end in Windows line endings" $
      parseSettings "column-limit = 100\r\nindentation = 4\r\n"
        `shouldBe` Right
          nothingSet
            { settingsColumnLimit = 100,
              settingsIndentation = FourColumns
            }

    it "sets the indentation" $ do
      parseSettings "indentation = 4\n"
        `shouldBe` Right nothingSet{settingsIndentation = FourColumns}
      parseSettings "indentation = 2\n"
        `shouldBe` Right nothingSet{settingsIndentation = TwoColumns}

    it "sets leading commas" $ do
      parseSettings "leading-commas = true\n"
        `shouldBe` Right nothingSet{settingsCommaStyle = LeadingCommas}
      parseSettings "leading-commas = false\n"
        `shouldBe` Right nothingSet{settingsCommaStyle = TrailingCommas}

    it "sets leading arrows" $ do
      parseSettings "leading-arrows = true\n"
        `shouldBe` Right nothingSet{settingsArrowStyle = LeadingArrows}
      parseSettings "leading-arrows = false\n"
        `shouldBe` Right nothingSet{settingsArrowStyle = TrailingArrows}

    it "takes a key in quotes" $
      "\"column-limit\" = 100\n" `limitsAt` 100

    it "sets several settings" $
      parseSettings
        "column-limit = 100\nindentation = 4\nleading-commas = true\n\
        \leading-arrows = true\n"
        `shouldBe` Right
          Settings
            { settingsName = "read",
              settingsColumnLimit = 100,
              settingsIndentation = FourColumns,
              settingsCommaStyle = LeadingCommas,
              settingsArrowStyle = LeadingArrows
            }

  describe "a settings file is refused where" $ do
    it "the column limit is not a whole number greater than 0" $ do
      let why = "column-limit is a whole number greater than 0"
      "column-limit = 0" `fails` (1, why)
      "column-limit = -80" `fails` (1, why)
      "column-limit = true" `fails` (1, why)
      "column-limit = 99999999999999999999" `fails` (1, why)

    it "the indentation is neither 2 nor 4" $ do
      let why = "indentation is 2 or 4"
      "indentation = 3" `fails` (1, why)
      "indentation = 8" `fails` (1, why)
      "indentation = true" `fails` (1, why)

    it "leading commas are neither true nor false" $
      "leading-commas = 1" `fails` (1, "leading-commas is true or false")

    it "leading arrows are neither true nor false" $
      "leading-arrows = 1" `fails` (1, "leading-arrows is true or false")

    it "a whole number is written as a string" $
      "column-limit = \"100\""
        `fails` (1, "column-limit is a whole number greater than 0")

    it "a number begins with a zero" $
      "column-limit = 0100"
        `fails` (1, "lexical error: leading zero prohibited")

    it "a setting is given twice" $
      "column-limit = 100\n\ncolumn-limit = 90\n"
        `fails` (3, "column-limit is already set")

    it "a setting is unknown" $ do
      "# A comment.\nwidth = 80\n" `fails` (2, "there is no setting width")
      "[tilia]\ncolumn-limit = 100\n" `fails` (1, "there is no setting tilia")

    it "it is not TOML" $ do
      "column-limit" `fails` (1, "parse error: unexpected end-of-input")
      "column-limit = " `fails` (1, "parse error: unexpected end-of-input")

    it "several lines are wrong, at the first of them" $ do
      "width = 80\ncolumn-limit = 0\n"
        `fails` (1, "there is no setting width")
      "column-limit = 0\n[tilia]\n"
        `fails` (1, "column-limit is a whole number greater than 0")

    it "a line is not TOML, before any setting is looked at" $
      "width = 80\ncolumn-limit = 0100\n"
        `fails` (2, "lexical error: leading zero prohibited")

  describe "saying what is wrong with a settings file" $ do
    it "names the line that is wrong" $
      describeSettingsProblem (SettingsMalformed 2 "there is no setting width")
        `shouldBe` "line 2: there is no setting width"

    it "says why it cannot be read" $
      describeSettingsProblem (SettingsUnreadable "permission denied")
        `shouldBe` "permission denied"

  describe "reading a project's settings" $ do
    it "gives the defaults where the project has no settings file" $
      withFiles [] $ \root ->
        readSettings root
          `shouldReturn` Right defaultSettings

    it "reads the project's settings file" $
      withFiles [(settingsFile, "column-limit = 100\n")] $ \root ->
        readSettings root
          `shouldReturn` Right nothingSet{settingsColumnLimit = 100}

    it "reads a settings file past a byte order mark" $
      withFiles [(settingsFile, "\xFEFF\&column-limit = 100\n")] $ \root ->
        readSettings root
          `shouldReturn` Right nothingSet{settingsColumnLimit = 100}

    it "says why it cannot read a settings file without naming it" $
      withFiles [(settingsFile, "column-limit = 100\n")] $ \root -> do
        setPermissions (root </> settingsFile) emptyPermissions
        readSettings root
          `shouldReturn` Left (SettingsUnreadable "permission denied")

-- | Check that a settings file sets the column limit.
limitsAt ::
  -- | The file's text.
  Text ->
  -- | The column limit.
  Int ->
  Expectation
limitsAt written limit =
  parseSettings written
    `shouldBe` Right nothingSet{settingsColumnLimit = limit}

-- | Check that a settings file is refused at a line, for a reason.
fails ::
  -- | The file's text.
  Text ->
  -- | The number of the line, and why.
  (Int, Text) ->
  Expectation
fails written (n, why) =
  parseSettings written `shouldBe` Left (SettingsMalformed n why)

-- | What a settings file that sets nothing comes to.
nothingSet :: Settings
nothingSet = defaultSettings{settingsName = "read"}
