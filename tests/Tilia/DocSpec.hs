{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Questions about a document, held against what it prints.
module Tilia.DocSpec (spec) where

import Data.Choice (pattern Don't)
import Data.Text qualified as T
import Test.Hspec
import Test.QuickCheck

import Tilia.Doc
import Tilia.Gen
import Tilia.TestUtils (withEachSettings)

spec :: Spec
spec = withEachSettings $ \settings -> do
  let out = printDoc settings (Don't #unboxedSumOrTuples)
  describe "printsNothing" $
    it "holds only of a document that prints nothing" $
      property $ \(AnyDoc d) ->
        classify (printsNothing d) "prints nothing" $
          not (printsNothing d) || T.null (out d)
