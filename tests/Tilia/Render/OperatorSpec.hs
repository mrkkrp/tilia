{-# LANGUAGE LambdaCase #-}

-- | Regrouping operator chains by precedence.
module Tilia.Render.OperatorSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Tilia.Fixity (Direction (..), Fixity (..))
import Tilia.Render.Operator

spec :: Spec
spec = do
  describe "flatten" $ do
    it "leaves a leaf alone" $
      flatten split (Leaf 'a') `shouldBe` (Leaf 'a' :| [], [])
    it "reads a chain left to right" $
      flatten split (Apply (Apply (Leaf 'a') '+' (Leaf 'b')) '*' (Leaf 'c'))
        `shouldBe` (Leaf 'a' :| [Leaf 'b', Leaf 'c'], ['+', '*'])
    it "reads a chain nested to the right left to right" $
      flatten split (Apply (Leaf 'a') '+' (Apply (Leaf 'b') '*' (Leaf 'c')))
        `shouldBe` (Leaf 'a' :| [Leaf 'b', Leaf 'c'], ['+', '*'])
    it "does not go inside a leaf" $
      flatten
        split
        (Apply (Leaf 'a') '+' (Opaque (Apply (Leaf 'b') '*' (Leaf 'c'))))
        `shouldBe` ( Leaf 'a' :| [Opaque (Apply (Leaf 'b') '*' (Leaf 'c'))],
                     ['+']
                   )

  describe "flattenAround" $
    it "reads both sides of a node already taken apart" $ do
      let l = Apply (Leaf 'a') '+' (Leaf 'b')
          r = Apply (Leaf 'c') '-' (Leaf 'd')
      flattenAround split l '*' r `shouldBe` (leaves "abcd", ['+', '*', '-'])

  describe "associate" $ do
    it "makes one level of a chain that binds equally" $
      associate known (leaves "abc") ['+', '+']
        `shouldBe` Chain
          (Operand (Leaf 'a') :| [Operand (Leaf 'b'), Operand (Leaf 'c')])
          ['+', '+']

    it "splits at the loosest operator" $
      associate known (leaves "abc") ['*', '+']
        `shouldBe` Chain
          ( Chain (Operand (Leaf 'a') :| [Operand (Leaf 'b')]) ['*']
              :| [Operand (Leaf 'c')]
          )
          ['+']

    it "puts every level in its place" $
      associate known (leaves "abcd") ['*', '+', '*']
        `shouldBe` Chain
          ( Chain (Operand (Leaf 'a') :| [Operand (Leaf 'b')]) ['*']
              :| [Chain (Operand (Leaf 'c') :| [Operand (Leaf 'd')]) ['*']]
          )
          ['+']

    it "keeps a tighter level between two looser operators" $
      associate known (leaves "abcd") ['+', '*', '+']
        `shouldBe` Chain
          ( Operand (Leaf 'a')
              :| [ Chain (Operand (Leaf 'b') :| [Operand (Leaf 'c')]) ['*'],
                   Operand (Leaf 'd')
                 ]
          )
          ['+', '+']

    it "keeps a single operand as one" $
      associate known (Leaf 'a' :| []) []
        `shouldBe` Operand (Leaf 'a')

    -- What the author wrote is the only information left when a fixity
    -- cannot be established, so it is what the layout follows.
    it "leaves the chain flat when one fixity is unknown" $
      associate known (leaves "abc") ['*', '?']
        `shouldBe` Chain
          (Operand (Leaf 'a') :| [Operand (Leaf 'b'), Operand (Leaf 'c')])
          ['*', '?']

    it "leaves the chain flat when no fixity is known" $
      associate known (leaves "abc") ['?', '?']
        `shouldBe` Chain
          (Operand (Leaf 'a') :| [Operand (Leaf 'b'), Operand (Leaf 'c')])
          ['?', '?']

    it "folds over the operands in the order written" $
      toList (associate known (leaves "abcd") ['+', '*', '+'])
        `shouldBe` toList (leaves "abcd")

  describe "links" $ do
    it "pairs each operator with its operands and the operator after them" $
      links (Operand 'a' :| [Operand 'b', Operand 'c']) ['+', '*']
        `shouldBe` [ (Operand 'a', '+', Operand 'b', Just '*'),
                     (Operand 'b', '*', Operand 'c', Nothing)
                   ]
    it "makes none of a lone operand" $
      links (Operand 'a' :| []) ([] :: [Char]) `shouldBe` []

----------------------------------------------------------------------------
-- A stand-in for the syntax tree

-- | Just enough of an expression to have operators in it.
data E
  = Leaf Char
  | Apply E Char E
  | -- | Something the chain builder must not look inside, standing in for a
    -- parenthesised subexpression.
    Opaque E
  deriving (Eq, Show)

split :: E -> Maybe (E, Char, E)
split = \case
  Apply l o r -> Just (l, o, r)
  _ -> Nothing

leaves :: [Char] -> NonEmpty E
leaves = \case
  [] -> error "leaves: none"
  (c : cs) -> Leaf c :| fmap Leaf cs

-- | @?@ is the operator nothing is known about.
known :: Char -> Maybe Fixity
known = \case
  '+' -> Just (Fixity LeftAssoc 6)
  '*' -> Just (Fixity LeftAssoc 7)
  _ -> Nothing
