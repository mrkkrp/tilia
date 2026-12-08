-- | The span algebra.
module Tilia.SpanSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Tilia.Gen (AnySpan (..))
import Tilia.Span

spec :: Spec
spec = do
  it "recognises a single-line span" $
    isSingleLine (mkSpan (3, 1) (3, 40)) `shouldBe` True
  it "recognises a multi-line span" $
    isSingleLine (mkSpan (3, 1) (4, 1)) `shouldBe` False
  it "unions to cover both operands" $
    mkSpan (1, 5) (1, 9) <> mkSpan (3, 2) (4, 1)
      `shouldBe` mkSpan (1, 5) (4, 1)
  it "takes the earlier start column when starts share a line" $
    mkSpan (1, 9) (1, 20) <> mkSpan (1, 3) (1, 5)
      `shouldBe` mkSpan (1, 3) (1, 20)
  it "unions associatively" $
    property $ \(AnySpan a) (AnySpan b) (AnySpan c) ->
      (a <> b) <> c === a <> (b <> c)
  it "unions to something covering both operands" $
    property $ \(AnySpan a) (AnySpan b) ->
      let u = a <> b
       in counterexample (show u) (covers u a && covers u b)
  it "is idempotent under union" $
    property $
      \(AnySpan a) -> a <> a === a
  it "unions commutatively" $
    property $
      \(AnySpan a) (AnySpan b) -> a <> b === b <> a
  it "covers itself" $
    property $
      \(AnySpan a) -> covers a a
  it "covers its own start and end" $
    property $
      \(AnySpan a) -> covers a (startOf a) && covers a (endOf a)
  it "starts and ends with spans of zero width" $
    property $
      \(AnySpan a) -> zeroWidth (startOf a) && zeroWidth (endOf a)
  it "intersects a span that begins where it ends" $
    intersects (mkSpan (1, 1) (1, 5)) (mkSpan (1, 5) (1, 9)) `shouldBe` True
  it "does not intersect a span that begins after it ends" $
    intersects (mkSpan (1, 1) (1, 5)) (mkSpan (1, 6) (1, 9)) `shouldBe` False
  it "intersects symmetrically" $
    property $
      \(AnySpan a) (AnySpan b) -> intersects a b === intersects b a
  it "follows on the line the first ends on" $
    followsOnLine (Just (mkSpan (1, 1) (2, 4))) (Just (mkSpan (2, 6) (3, 1)))
      `shouldBe` True
  it "does not follow on a later line" $
    followsOnLine (Just (mkSpan (1, 1) (2, 4))) (Just (mkSpan (3, 1) (3, 5)))
      `shouldBe` False
  it "does not follow on the line the first starts on but not ends on" $
    followsOnLine (Just (mkSpan (1, 1) (2, 4))) (Just (mkSpan (1, 9) (1, 12)))
      `shouldBe` False
  it "does not follow where either is missing" $ do
    followsOnLine Nothing (Just (mkSpan (1, 1) (1, 2))) `shouldBe` False
    followsOnLine (Just (mkSpan (1, 1) (1, 2))) Nothing `shouldBe` False
