{-# LANGUAGE OverloadedStrings #-}

-- | Patterns written the way the lines of @.gitignore@ files are.
module Tilia.PatternSpec (spec) where

import Data.List (isSuffixOf)
import Data.Maybe (isNothing)
import Data.Text (Text)
import System.FilePath (splitDirectories)
import Test.Hspec

import Tilia.Pattern
import Tilia.TestUtils (butNot)

spec :: Spec
spec = do
  describe "a pattern" $ do
    it "is not read from a blank line, a comment, or a re-inclusion" $ do
      noPattern ""
      noPattern "  "
      noPattern "# *.hs"
      noPattern "!x"

    it "without a slash matches a name at any depth" $
      "*.hs" `matching` ["A.hs", "src/A.hs", "src/x/B.hs"] `butNot` ["A.hsc"]

    it
      "with a slash at the start or in the middle matches from the file's directory"
      $ do
        "/foo" `matching` ["foo/"] `butNot` ["a/foo/"]
        "doc/*" `matching` ["doc/x", "doc/y/"] `butNot` ["a/doc/x"]

    it "with a slash at the end matches directories alone" $
      "foo/" `matching` ["foo/", "a/foo/"] `butNot` ["foo", "a/foo"]

    it "with * and ? does not match a slash" $ do
      "a/*/b" `matching` ["a/x/b"] `butNot` ["a/b", "a/x/y/b"]
      "?.hs" `matching` ["a.hs"] `butNot` ["ab.hs"]

    it "with **/ at the start matches in every directory" $
      "**/gen/" `matching` ["gen/", "q/gen/"] `butNot` ["gen"]

    it "with /**/ matches any number of directories, none included" $
      "a/**/b" `matching` ["a/b", "a/x/b", "a/x/y/b"] `butNot` ["b"]

    it "with /** at the end matches everything inside" $ do
      "deep/**" `matching` ["deep/1/2/3/f.hs"] `butNot` ["deep"]
      "/**" `matching` ["a", "b/c.hs"] `butNot` []

    it "with a bracket matches the characters it lists, or all others" $ do
      "[ab].hs" `matching` ["a.hs", "b.hs"] `butNot` ["c.hs"]
      "[!a].hs" `matching` ["b.hs"] `butNot` ["a.hs"]
      "[^a].hs" `matching` ["b.hs"] `butNot` ["a.hs"]
      "[a-c]x" `matching` ["bx"] `butNot` ["dx"]
      "x[[:digit:]]" `matching` ["x1"] `butNot` ["xa"]

    it "with a bracket takes a ] first, a - last, and what is escaped as is" $ do
      "[]a].hs" `matching` ["].hs", "a.hs"] `butNot` ["b.hs"]
      "[a-].hs" `matching` ["a.hs", "-.hs"] `butNot` ["b.hs"]
      "[a\\-c]x" `matching` ["-x", "ax", "cx"] `butNot` ["bx"]

    it "with ** inside a name matches as * does" $
      "x/a**b" `matching` ["x/axyb"] `butNot` ["x/a/b"]

    it "with an unclosed bracket is not read" $
      noPattern "[ab.hs"

    it "can escape what is special with a backslash" $ do
      "\\#x" `matching` ["#x"] `butNot` []
      "\\!x" `matching` ["!x"] `butNot` ["x"]
      "t/a\\*b" `matching` ["t/a*b"] `butNot` ["t/axb"]
      "foo\\ " `matching` ["foo "] `butNot` ["foo"]

    it "loses the spaces it ends in but not the ones it begins with" $ do
      "foo  " `matching` ["foo"] `butNot` []
      " foo" `matching` [" foo"] `butNot` ["foo"]

  describe "what a pattern selects" $ do
    it "selects what it matches, and every file in a directory it matches" $ do
      fmap (`selects` ["src", "A.hs"]) (readPattern "A.hs") `shouldBe` Just True
      fmap (`selects` ["gen", "x", "G.hs"]) (readPattern "gen/")
        `shouldBe` Just True
      fmap (`selects` ["src", "B.hs"]) (readPattern "/A.hs")
        `shouldBe` Just False

    it "selects nothing outside the directory its leading names spell" $ do
      fmap patternBase (readPattern "test/Shared/*.hs")
        `shouldBe` Just ["test", "Shared"]
      fmap patternBase (readPattern "test/Shared/T.hs")
        `shouldBe` Just ["test", "Shared"]
      fmap patternBase (readPattern "test/Shared/")
        `shouldBe` Just ["test", "Shared"]
      fmap patternBase (readPattern "src/**/X.hs") `shouldBe` Just ["src"]
      fmap patternBase (readPattern "src/**") `shouldBe` Just ["src"]
      fmap patternBase (readPattern "/A.hs") `shouldBe` Just []
      fmap patternBase (readPattern "A.hs") `shouldBe` Just []

    it "names the extension of what it matches where its name spells one" $ do
      fmap patternExtension (readPattern "docs/*.md")
        `shouldBe` Just (Just ".md")
      fmap patternExtension (readPattern "**/README.markdown")
        `shouldBe` Just (Just ".markdown")
      fmap patternExtension (readPattern "*") `shouldBe` Just Nothing
      fmap patternExtension (readPattern "*.m?") `shouldBe` Just Nothing
      fmap patternExtension (readPattern "docs.md/") `shouldBe` Just Nothing

-- | Check which paths the pattern on a line matches, a path that ends in
-- @/@ standing for a directory.
matching ::
  -- | The line.
  Text ->
  -- | The paths it matches.
  [FilePath] ->
  -- | The paths it does not match.
  [FilePath] ->
  Expectation
matching line matched unmatched = case readPattern line of
  Nothing -> expectationFailure (show line <> " holds no pattern")
  Just p ->
    fmap (matchesPath p) (matched <> unmatched)
      `shouldBe` fmap (const True) matched <> fmap (const False) unmatched
  where
    matchesPath p path =
      matches p (splitDirectories path) ("/" `isSuffixOf` path)

-- | Check that a line holds no pattern.
noPattern :: Text -> Expectation
noPattern line = isNothing (readPattern line) `shouldBe` True
