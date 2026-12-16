{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Rendering one configuration of a module.
module Tilia.RenderSpec (spec) where

import Data.Choice (pattern Don't)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Comments (renderComment)
import Tilia.Doc (printDoc)
import Tilia.Render
import Tilia.TestUtils (parsed)

spec :: Spec
spec =
  describe "renderConfiguration" $ do
    it "hands back a comment the syntax tree does not carry" $ do
      let (printed, loose) =
            rendered ["module M where", "", "-- note", "x = 1"]
      loose `shouldBe` ["-- note"]
      printed `shouldNotSatisfy` T.isInfixOf "note"

    it "keeps a Haddock in the document" $ do
      let (printed, loose) =
            rendered ["module M where", "", "-- | A Haddock.", "x = 1"]
      loose `shouldBe` []
      printed `shouldSatisfy` T.isInfixOf "-- | A Haddock."

-- | Render the given lines as one configuration, giving back what the
-- document prints and the comments left to attach.
rendered :: [Text] -> (Text, [Text])
rendered ls =
  ( printDoc
      (rcSettings defaultRenderConfig)
      (Don't #unboxedSumOrTuples)
      doc,
    loose
  )
  where
    (doc, comments) =
      renderConfiguration defaultRenderConfig (parsed (T.unlines ls))
    loose = fmap renderComment comments
