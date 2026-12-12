{-# LANGUAGE OverloadedStrings #-}

-- | Turning formatting off and back on with magic comments.
module Tilia.MagicCommentsSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Cpp.Expansion (isDirective)
import Tilia.MagicComments
import Tilia.Parser (pmSource)
import Tilia.TestUtils (parsed)

spec :: Spec
spec = do
  describe "preservedLines" $ do
    it "runs from a TILIA_OFF to the next TILIA_ON" $
      preserved
        [ "module M where",
          "",
          "{- TILIA_OFF -}",
          "f = 1",
          "{- TILIA_ON -}",
          "",
          "g = 2"
        ]
        `shouldBe` [(3, 5)]
    it "runs to the last line where no TILIA_ON follows" $
      preserved ["module M where", "", "{- TILIA_OFF -}", "f = 1"]
        `shouldBe` [(3, 4)]
    it "passes over a TILIA_ON that turns nothing back on" $
      preserved ["module M where", "", "{- TILIA_ON -}", "f = 1"]
        `shouldBe` []
    it "passes over a TILIA_OFF where formatting is off already" $
      preserved
        [ "module M where",
          "",
          "{- TILIA_OFF -}",
          "f = 1",
          "{- TILIA_OFF -}",
          "g = 2",
          "{- TILIA_ON -}",
          "h = 3"
        ]
        `shouldBe` [(3, 7)]

  describe "turnedOffThroughout" $ do
    it "holds for a TILIA_OFF above all the code" $
      turnedOffThroughout
        (T.unlines ["{- TILIA_OFF -}", "module M where", "f = 1"])
        `shouldBe` True
    it "does not hold where a TILIA_ON follows" $
      turnedOffThroughout
        ( T.unlines
            ["{- TILIA_OFF -}", "module M where", "f = 1", "{- TILIA_ON -}"]
        )
        `shouldBe` False
    it "does not hold for a TILIA_OFF below code" $
      turnedOffThroughout
        (T.unlines ["module M where", "{- TILIA_OFF -}", "f = 1"])
        `shouldBe` False
    it "reads past a directive above the TILIA_OFF" $
      turnedOffThroughout
        (T.unlines ["#define X 1", "{- TILIA_OFF -}", "module M where"])
        `shouldBe` True
    it "does not hold for a TILIA_OFF inside another comment" $
      turnedOffThroughout
        ( T.unlines
            [ "{- To turn formatting off, write",
              "{- TILIA_OFF -}",
              "-}",
              "module M where"
            ]
        )
        `shouldBe` False

  describe "misplacedMagicComment" $ do
    it "honours a TILIA_OFF between top-level declarations" $
      misplaced
        [ "module M where",
          "",
          "{- TILIA_OFF -}",
          "f = 1",
          "{- TILIA_ON -}",
          "",
          "g = 2"
        ]
        `shouldBe` Nothing
    it "declines one written after code on its line" $
      misplaced ["module M where", "", "f = 1 {- TILIA_OFF -}"]
        `shouldBe` Just (3, NotBetweenDeclarations)
    it "declines one written before code on its line" $
      misplaced ["module M where", "", "{- TILIA_OFF -} f = 1"]
        `shouldBe` Just (3, NotBetweenDeclarations)
    it "declines one written after another comment on its line" $
      misplaced
        ["module M where", "", "{- why -} {- TILIA_OFF -}", "f = 1"]
        `shouldBe` Just (3, NotBetweenDeclarations)
    it "declines one written before another comment on its line" $
      misplaced ["module M where", "", "{- TILIA_OFF -} -- why", "f = 1"]
        `shouldBe` Just (3, NotBetweenDeclarations)
    it "declines one among the imports" $
      misplaced
        [ "module M where",
          "",
          "import Data.List",
          "{- TILIA_OFF -}",
          "import Data.Char",
          "",
          "f = 1"
        ]
        `shouldBe` Just (4, NotBetweenDeclarations)
    it "declines one above the module header" $
      misplaced
        ["{- TILIA_OFF -}", "module M where", "", "f = 1", "{- TILIA_ON -}"]
        `shouldBe` Just (1, NotBetweenDeclarations)
    it "declines one inside a declaration" $
      misplaced
        [ "module M where",
          "",
          "f = g",
          "  where",
          "{- TILIA_OFF -}",
          "    g = 1"
        ]
        `shouldBe` Just (5, NotBetweenDeclarations)
    it "declines one that leaves a directive as written" $
      misplaced
        [ "{-# LANGUAGE CPP #-}",
          "module M where",
          "",
          "{- TILIA_OFF -}",
          "#if X",
          "f = 1",
          "#endif",
          "{- TILIA_ON -}"
        ]
        `shouldBe` Just (4, AroundDirective)
    it "honours one below the pragmas of a module without a header" $
      misplaced
        [ "{-# LANGUAGE LambdaCase #-}",
          "{- TILIA_OFF -}",
          "f = 1",
          "{- TILIA_ON -}",
          "",
          "g = 2"
        ]
        `shouldBe` Nothing
    it "declines one among the pragmas of a module without a header" $
      misplaced
        [ "{-# LANGUAGE LambdaCase #-}",
          "{- TILIA_OFF -}",
          "{-# LANGUAGE MultiWayIf #-}",
          "f = 1",
          "{- TILIA_ON -}"
        ]
        `shouldBe` Just (2, NotBetweenDeclarations)

-- | The lines a module of these lines leaves as written.
preserved :: [Text] -> [(Int, Int)]
preserved = preservedLines . pmSource . parsed . T.unlines

-- | The first magic comment of a module of these lines that is not
-- honoured, read from the module with its directives blanked.
misplaced :: [Text] -> Maybe (Int, Misplacement)
misplaced ls =
  misplacedMagicComment
    (T.unlines ls)
    (pure (parsed (T.unlines (fmap blanked ls))))
  where
    blanked l = if isDirective l then "" else l
