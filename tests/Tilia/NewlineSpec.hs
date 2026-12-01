{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | How a text ends its lines.
module Tilia.NewlineSpec (spec) where

import Data.Choice (pattern Do)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Tilia.Format (formatErrorExitCode)
import Tilia.Newline
import Tilia.Settings (defaultSettings)
import Tilia.TestConfig (formatExample)

spec :: Spec
spec = do
  describe "what formatting writes back" $ do
    it "ends its lines the way the module does" $
      formatted "module A where\r\nx=1\r\n"
        `shouldReturn` Right "module A where\r\n\r\nx = 1\r\n"

    it "ends every line the way the first one ends" $
      formatted "module A where\r\nx=1\n"
        `shouldReturn` Right "module A where\r\n\r\nx = 1\r\n"

    it "fails the check where it would change a quasi-quotation" $
      formatted "{-# LANGUAGE QuasiQuotes #-}\nmodule A where\nx = [q|\r\n|]\n"
        `shouldReturn` Left 27

  describe "the style a text is written in" $ do
    it "is read off the first ending there is" $
      fmap getNewlineStyle ["a\r\nb\n", "a\nb\r\n", "a\nb\n", "a\r\nb\r\n"]
        `shouldBe` [CrLf, Lf, Lf, CrLf]

    it "is newlines for a text that ends no line at all" $
      getNewlineStyle "module A where" `shouldBe` Lf

    it "is newlines for a text with nothing in it" $
      getNewlineStyle "" `shouldBe` Lf

  describe "setting the style" $ do
    it "goes either way round" $ do
      setNewlineStyle CrLf "a\nb\n" `shouldBe` "a\r\nb\r\n"
      setNewlineStyle Lf "a\r\nb\r\n" `shouldBe` "a\nb\n"

    it "can be told to set the style already there, and change nothing" $
      fmap
        (\(style, t) -> setNewlineStyle style t)
        [(CrLf, "a\r\nb\r\n"), (Lf, "a\nb\n")]
        `shouldBe` ["a\r\nb\r\n", "a\nb\n"]

    it "brings a text whose endings disagree to one of them" $ do
      setNewlineStyle CrLf "a\r\nb\nc\r\n" `shouldBe` "a\r\nb\r\nc\r\n"
      setNewlineStyle Lf "a\r\nb\nc\r\n" `shouldBe` "a\nb\nc\n"

    it "leaves a carriage return that ends no line where it is" $ do
      setNewlineStyle Lf "x = \"a\\\r b\"\r\n" `shouldBe` "x = \"a\\\r b\"\n"
      setNewlineStyle CrLf "x = \"a\\\r b\"\n" `shouldBe` "x = \"a\\\r b\"\r\n"

    it "has nothing to do to a text that ends no line" $
      fmap (`setNewlineStyle` "module A where") [Lf, CrLf]
        `shouldBe` ["module A where", "module A where"]

    it "takes a text out and back unchanged, whichever style it began in" $
      [ setNewlineStyle style (setNewlineStyle Lf t)
      | (style, t) <- [(CrLf, crlf), (Lf, lf)]
      ]
        `shouldBe` [crlf, lf]
  where
    crlf = "module A where\r\n\r\nf :: Int\r\n"
    lf = "module A where\n\nf :: Int\n"

-- | What formatting a module with every check comes to: what to write in
-- its place, or the status its failure exits with.
formatted :: Text -> IO (Either Int Text)
formatted =
  fmap (either (Left . formatErrorExitCode) Right)
    . formatExample (Do #check) defaultSettings Nothing Map.empty "A.hs"
