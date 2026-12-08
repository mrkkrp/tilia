{-# LANGUAGE OverloadedStrings #-}

-- | The lines Tilia prints on a terminal.
module Tilia.TerminalSpec (spec) where

import Data.Text qualified as T
import Test.Hspec

import Tilia.Terminal

spec :: Spec
spec = do
  describe "breaking text to fit" $ do
    it "keeps every line within the room given" $
      fmap T.length (wrapTo 20 (T.replicate 40 "word "))
        `shouldSatisfy` all (<= 20)

    it "breaks at spaces and nowhere else" $
      wrapTo 12 "one two three four" `shouldBe` ["one two", "three four"]

    it "gives a word too long for the room a line of its own" $
      wrapTo 8 "a supercalifragilistic b"
        `shouldBe` ["a", "supercalifragilistic", "b"]

    it "keeps a line break that was already there" $
      wrapTo 40 "first thing\nsecond thing"
        `shouldBe` ["first thing", "second thing"]

    it "keeps a line indented as far as it is, and what it breaks into" $
      wrapTo 12 "targets:\n  one two three"
        `shouldBe` ["targets:", "  one two", "  three"]

    it "has nothing to say about nothing" $
      wrapTo 20 "" `shouldBe` []

    it "measures what a reader will see, not what the text holds" $ do
      visibleLength "abc" `shouldBe` 3
      visibleLength "\ESC[31mabc\ESC[0m" `shouldBe` 3
      visibleLength "\ESC[1m\ESC[36mab\ESC[0mc" `shouldBe` 3

    it "breaks a colored line exactly where it breaks the bare one" $ do
      let bare = "alpha beta gamma delta epsilon zeta eta theta"
          lit = T.replace "gamma" "\ESC[36mgamma\ESC[0m" bare
      fmap visibleLength (wrapTo 20 lit)
        `shouldBe` fmap T.length (wrapTo 20 bare)

  describe "a hanging indent" $ do
    it "opens the first line and indents the rest as far as the opening" $
      hangingIndent 2 "  · " (T.unwords (replicate 20 "word"))
        `shouldBe` [ "  · " <> T.unwords (replicate 15 "word"),
                     "    " <> T.unwords (replicate 5 "word")
                   ]

    it "keeps every line within the output width" $
      fmap
        visibleLength
        (hangingIndent 3 "    · " (T.replicate 40 "and more words "))
        `shouldSatisfy` all (<= outputWidth)

    it "has nothing to say about nothing" $
      hangingIndent 3 "    · " "" `shouldBe` []
