{-# LANGUAGE LambdaCase #-}

-- | Regrouping a chain of infix operators by precedence.
module Tilia.Render.Operator
  ( -- * Chains
    OpChain (..),
    isChain,
    firstOperand,
    lastOperand,
    links,

    -- * Regrouping by precedence
    flatten,
    flattenAround,
    associate,
  )
where

import Data.List (zip4)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isNothing, mapMaybe)

import Tilia.Fixity (Fixity (..))

----------------------------------------------------------------------------
-- Chains

-- | A chain of operator applications, folding over its operands.
--
-- A level holds @n + 1@ operands and @n@ operators, all of which bind
-- equally tightly.
data OpChain op a
  = -- | A lone operand.
    Operand a
  | -- | One level: its operands and the operators between them.
    Chain (NonEmpty (OpChain op a)) [op]
  deriving (Eq, Show)

instance Foldable (OpChain op) where
  foldMap f = \case
    Operand x -> f x
    Chain xs _ -> foldMap (foldMap f) xs
  {-# INLINABLE foldMap #-}

-- | Is this a chain of operators rather than a lone operand?
isChain :: OpChain op a -> Bool
isChain = \case
  Chain{} -> True
  Operand _ -> False

-- | The leftmost operand of a chain.
firstOperand :: OpChain op a -> a
firstOperand = \case
  Operand x -> x
  Chain xs _ -> firstOperand (NE.head xs)

-- | The rightmost operand of a chain.
lastOperand :: OpChain op a -> a
lastOperand = \case
  Operand x -> x
  Chain xs _ -> lastOperand (NE.last xs)

-- | Each operator of a level with the operands either side of it, and the
-- operator after the second of them, if there is one.
links ::
  -- | The operands of the level.
  NonEmpty (OpChain op a) ->
  -- | The operators between them.
  [op] ->
  [(OpChain op a, op, OpChain op a, Maybe op)]
links (firstOne :| rest) operators =
  zip4
    (firstOne : rest)
    operators
    rest
    (fmap Just (drop 1 operators) <> repeat Nothing)

----------------------------------------------------------------------------
-- Regrouping by precedence

-- | Take a binary application tree apart into one flat run.
flatten ::
  -- | Take one node apart, if it comes apart.
  (a -> Maybe (a, op, a)) ->
  -- | The root of the tree.
  a ->
  (NonEmpty a, [op])
flatten split x = go x [] []
  where
    go y operands ops = case split y of
      Nothing -> (y :| operands, ops)
      Just (l, op, r) ->
        let (r' :| rs, rops) = go r operands ops
         in go l (r' : rs) (op : rops)

-- | 'flatten' for a node the caller has already taken apart.
flattenAround ::
  -- | Take one node apart, if it comes apart.
  (a -> Maybe (a, op, a)) ->
  -- | The left operand of the node already taken apart.
  a ->
  -- | Its operator.
  op ->
  -- | Its right operand.
  a ->
  (NonEmpty a, [op])
flattenAround split l op r =
  let (ls, lops) = flatten split l
      (rs, rops) = flatten split r
   in (ls <> rs, lops <> (op : rops))

-- | Regroup a flat run by precedence, the loosest operators making the top
-- level.
--
-- Where the fixity of any operator is unknown the run stays one flat level,
-- since nothing is known about how it associates.
associate ::
  -- | The fixity of an operator, if it was established.
  (op -> Maybe Fixity) ->
  -- | The operands of the run, in the order written.
  NonEmpty a ->
  -- | The operators standing between them.
  [op] ->
  OpChain op a
associate fixityOf = build
  where
    build (x :| []) _ = Operand x
    build operands ops
      | any (isNothing . precedenceOf) ops = flatLevel operands ops
      | otherwise =
          case splitOn ((== Just loosest) . precedenceOf) operands ops of
            (parts, cuts) -> Chain (fmap (uncurry build) parts) cuts
      where
        loosest = minimum (mapMaybe precedenceOf ops)
    flatLevel operands ops = Chain (Operand <$> operands) ops
    precedenceOf = fmap fixityPrecedence . fixityOf

-- | Cut a run wherever the operator satisfies the predicate.
splitOn ::
  -- | Which operators cut the run.
  (op -> Bool) ->
  -- | The operands of the run, in the order written.
  NonEmpty a ->
  -- | The operators standing between them.
  [op] ->
  (NonEmpty (NonEmpty a, [op]), [op])
splitOn cutting (x0 :| xs) ops = go (x0 :| []) [] (zip ops xs)
  where
    go current currentOps [] =
      ((NE.reverse current, reverse currentOps) :| [], [])
    go current currentOps ((op, y) : rest)
      | cutting op =
          let (parts, cuts) = go (y :| []) [] rest
           in ( NE.cons (NE.reverse current, reverse currentOps) parts,
                op : cuts
              )
      | otherwise = go (NE.cons y current) (op : currentOps) rest
