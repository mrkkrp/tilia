{-# LANGUAGE OverloadedStrings #-}

-- | Questions about a document, held against what it prints.
module Tilia.DocSpec (spec) where

import Data.Char (isSpace)
import Data.Text qualified as T
import Test.Hspec
import Test.QuickCheck

import Tilia.Doc
import Tilia.Doc.Combinators
import Tilia.Gen
import Tilia.TestUtils (withEachSettings)

spec :: Spec
spec = withEachSettings $ \settings -> do
  let out = printDoc settings
  describe "beginsWith" $
    it "admits what a document prints first after text on its line" $
      property $ \(PlainDoc d) ->
        case T.uncons (T.drop 1 (out (broken (txt "|" <> d)))) of
          Just (c, _)
            | not (isSpace c) ->
                counterexample
                  (show (c, edgeTexts OpeningBracket d))
                  (beginsWith (== c) d)
          _ -> property True

  describe "printsNothing" $
    it "holds only of a document that prints nothing" $
      property $ \(AnyDoc d) ->
        classify (printsNothing d) "prints nothing" $
          not (printsNothing d) || T.null (out d)
