{-# LANGUAGE OverloadedStrings #-}

-- | What can be asked of the lines of a module without a parse.
module Tilia.Source.LinesSpec (spec) where

import Test.Hspec

import Tilia.Source.Lines

spec :: Spec
spec = do
  describe "how deep in block comments a line leaves a module" $ do
    it "is as deep as it began after nothing but white space" $
      commentDepthAfter 2 "   " `shouldBe` Just 2

    it "is one deeper after a comment the line opens" $
      commentDepthAfter 0 "  {- a" `shouldBe` Just 1

    it "is shallower after the comments the line closes" $
      commentDepthAfter 2 "a -} b -}" `shouldBe` Just 0

    it "takes in a line comment after the block comments close" $
      commentDepthAfter 1 "a -} -- b" `shouldBe` Just 0

    it "is nothing where the line holds code" $ do
      commentDepthAfter 1 "a -} x = 1" `shouldBe` Nothing
      commentDepthAfter 0 "--> y" `shouldBe` Nothing

  describe "the end of a block comment" $ do
    it "is where as many comments close as are open" $
      blockCommentEnd 2 "a -} b -} c" `shouldBe` Right " c"

    it "is past the comments nested in it" $
      blockCommentEnd 1 "a {- b -} c -} d" `shouldBe` Right " d"

    it "is how deep the text still is where it ends first" $
      blockCommentEnd 3 "a -} b {- c" `shouldBe` Left 3

    it "is where the text begins, outside any comment" $
      blockCommentEnd 0 "a -} b" `shouldBe` Right "a -} b"
