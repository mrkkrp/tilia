{-# LANGUAGE OverloadedStrings #-}

-- | Parsing a module and reading its code without parsing it.
module Tilia.ParserSpec (spec) where

import Data.IntMap.Strict qualified as IntMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Parser
import Tilia.Span (endPoint, mkSpan, startPoint)
import Tilia.TestUtils (ghc2021Defaults, parsed)

spec :: Spec
spec = do
  describe "parseModule" $ do
    it "reports the first problem the module has" $
      problem "x = if | True -> 1\ny = if | True -> 2\n"
        `shouldSatisfy` T.isPrefixOf "M.hs:1:5"
    it "reads a .hsig file as a signature" $
      either
        (const Nothing)
        (Just . pmSourceType)
        (parseModule ghc2021Defaults "M.hsig" "signature M where\n")
        `shouldBe` Just SignatureSource
    it "finds a Haddock GHC leaves out of the tree" $
      pmLooseHaddocks (parsed "f = do\n  -- | Loose.\n  pure ()\n")
        `shouldBe` Set.fromList [(2, 3)]

  describe "pmHeaderEnd" $ do
    it "is at the module line" $
      pmHeaderEnd (parsed "{-# LANGUAGE CPP #-}\nmodule M where\nx = 1\n")
        `shouldBe` Just (2, 1)
    it "is where a module without a module line begins" $
      pmHeaderEnd (parsed "{-# LANGUAGE CPP #-}\nimport A\nx = 1\n")
        `shouldBe` Just (2, 1)
    it "is not there in a module of pragmas alone" $
      pmHeaderEnd (parsed "{-# LANGUAGE CPP #-}\n") `shouldBe` Nothing

  describe "writtenInHeader" $ do
    it "holds for what begins before the header ends" $
      writtenInHeader (Just (2, 1)) (mkSpan (1, 1) (1, 20)) `shouldBe` True
    it "does not hold for what begins where the header ends" $
      writtenInHeader (Just (2, 1)) (mkSpan (2, 1) (2, 5)) `shouldBe` False
    it "holds for everything in a module that is all header" $
      writtenInHeader Nothing (mkSpan (9, 1) (9, 5)) `shouldBe` True

  describe "moduleHeaderSpan"
    $ it "runs from module to where"
    $ fmap
      (\s -> (startPoint s, endPoint s))
      ( moduleHeaderSpan
          (pmModule (parsed "module M\n  ( x )\n  where\nx = 1\n"))
      )
      `shouldBe` Just ((1, 1), (3, 8))

  describe "readAlike" $ do
    it "reads alike texts whose pragmas differ in nothing the lexer sees" $
      readAlike
        ghc2021Defaults
        "{-# LANGUAGE OverloadedStrings #-}\nx = 1\n"
        "x = 1\n"
        `shouldBe` True
    it "does not read alike texts the lexer reads differently" $
      readAlike
        ghc2021Defaults
        "{-# LANGUAGE MagicHash #-}\nx = 1\n"
        "x = 1\n"
        `shouldBe` False

  describe "importLayout" $ do
    it "gives nothing for a module with no imports" $
      importLayout ghc2021Defaults (const False) "module M where\nx = 1\n"
        `shouldBe` Nothing
    it "gives nothing for a top level in explicit braces" $
      importLayout
        ghc2021Defaults
        (const False)
        "module M where {\nimport A;\nx = 1 }\n"
        `shouldBe` Nothing
    it "tells a line that begins an import from one that continues it" $
      importLayout
        ghc2021Defaults
        (const False)
        "module M where\nimport A\nimport B\n  (b)\nx = 1\n"
        `shouldBe` Just (IntMap.fromList [(2, True), (3, True), (4, False)])
    it "passes over a declaration written inside a conditional" $
      importLayout
        ghc2021Defaults
        (`elem` [3 .. 7])
        ( T.unlines
            [ "module M where",
              "import A",
              "",
              "x = 1",
              "",
              "import B",
              "",
              "y = 2"
            ]
        )
        `shouldBe` Just (IntMap.fromList [(2, True), (6, True)])

  describe "codeLines" $ do
    it "leaves out comments and the tokens the layout puts in" $
      codeLines
        ghc2021Defaults
        "module M where\n-- a comment\nx = \"a\\\n  \\b\"\n"
        `shouldBe` [(1, 1), (1, 1), (1, 1), (3, 3), (3, 3), (3, 4)]
    it "leaves out a quasi-quotation" $
      codeLines
        ghc2021Defaults
        "{-# LANGUAGE QuasiQuotes #-}\nmodule M where\nx = [q|\n  a\n  |]\n"
        `shouldBe` [(2, 2), (2, 2), (2, 2), (3, 3), (3, 3)]
    it "gives none for a module that does not lex" $
      codeLines ghc2021Defaults "x = \"unterminated\n" `shouldBe` []

-- | What a module that does not parse is said to get wrong.
problem :: Text -> Text
problem =
  either describeParseError (const "") . parseModule ghc2021Defaults "M.hs"
