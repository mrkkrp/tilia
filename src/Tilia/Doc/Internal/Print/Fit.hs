{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Whether a part of a document fits on its line.
module Tilia.Doc.Internal.Print.Fit
  ( fracture,
    fits,
    opensUp,
  )
where

import Data.Choice (Choice, fromBool, isFalse, isTrue, pattern Isn't)
import Data.Text qualified as T

import Tilia.Doc.Internal
  ( BracketSide (..),
    CommentPlacement (..),
    Doc (..),
    Layout (..),
    unwrap,
  )
import Tilia.Doc.Internal.Print.Point
  ( Point (..),
    printedColumn,
    space,
    writing,
  )

-- | How a frangible document breaks from this point, if the line does not
-- fit flat and stops sooner broken: where the line stops, whether it ends
-- there, and whether a line inside the document may still be 'dominated'.
fracture ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | The column limit.
  Int ->
  -- | Whether the line may be 'dominated'.
  Choice "mayBeDominated" ->
  -- | Where the line has reached where it starts.
  Point ->
  -- | The document.
  Doc ->
  Maybe (Point, Bool, Choice "mayBeDominated")
fracture unboxed limit mayBeDominated from d
  | not (lineFits limit overrun),
    end <= limit || flatEnd > end =
      Just (stop, ends, fromBool (isTrue mayBeDominated && cut))
  | otherwise = Nothing
  where
    (overrun, cut) = reached unboxed limit mayBeDominated limit from flat
    (stop, ends) =
      reached unboxed limit (Isn't #mayBeDominated) maxBound from broken
    end = printedColumn stop
    flatEnd =
      printedColumn
        (fst (reached unboxed limit (Isn't #mayBeDominated) end from flat))
    flat = [(Flat, True, d)]
    broken = [(Broken, False, d)]

-- | Does a document laid out from this point begin within the column
-- limit, and does its first line fit?
fits ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | The column limit.
  Int ->
  -- | Whether the line may be 'dominated'.
  Choice "mayBeDominated" ->
  -- | Where the line has reached where it starts.
  Point ->
  -- | The layout in force.
  Layout ->
  -- | Whether a flat group around it holds it.
  Bool ->
  -- | The document.
  Doc ->
  Bool
fits unboxed limit mayBeDominated from layout held d =
  printedColumn from <= limit && lineFits limit end
  where
    (end, _) =
      reached unboxed limit mayBeDominated limit from [(layout, held, d)]

-- | Does a line that reaches this point fit: does it end within the column
-- limit, or is it 'dominated'?
lineFits ::
  -- | The column limit.
  Int ->
  -- | Where the line reaches.
  Point ->
  Bool
lineFits limit p = printedColumn p <= limit || dominated limit p

-- | Is a line dominated: does it hold a fragment of 70% of the column
-- limit, so wide that breaking the line cannot make it look right?
dominated ::
  -- | The column limit.
  Int ->
  -- | Where the line reaches.
  Point ->
  Bool
dominated limit p = 10 * pointWidest p >= 7 * limit

-- | Where a line reaches, or the first point past the bound where it is
-- 'dominated' or cannot be, and whether the line ends there rather than
-- what is laid out on it.
reached ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | The column limit.
  Int ->
  -- | Whether the line may be 'dominated', which it walks past the bound
  -- to find out.
  Choice "mayBeDominated" ->
  -- | The column past which it stops.
  Int ->
  -- | Where the line has reached where it starts.
  Point ->
  -- | What is left to lay out, each with the layout in force and whether a
  -- flat group around it holds it, even past a broken one.
  [(Layout, Bool, Doc)] ->
  (Point, Bool)
reached unboxed limit mayBeDominated bound = walk
  where
    walk p items
      | printedColumn p > bound,
        isFalse mayBeDominated || dominated limit p =
          (p, True)
      | otherwise = case items of
          [] -> (p, False)
          (layout, held, x) : rest -> item p layout held x rest
    item p layout held x rest = case x of
      DText c t
        | T.null t -> walk p rest
        | otherwise -> walk (snd (writing unboxed c t p)) rest
      DSpace -> walk (space p) rest
      DBreak -> case layout of
        Broken -> (p, True)
        _ -> walk (space p) rest
      DBreak' -> case layout of
        Broken -> (p, True)
        _ -> walk p rest
      DCat a b -> item p layout held a ((layout, held, b) : rest)
      DGroup Frangible y
        | not held -> case fracture unboxed limit mayBeDominated p y of
            Just (p', True, _) -> (p', True)
            Just (p', False, _) -> walk p' rest
            Nothing
              | opensUp y -> item p Broken held y rest
              | otherwise -> item p Flat True y rest
      DGroup l y
        | l /= Broken,
          opensUp y ->
            item p Broken held y rest
      DGroup l y ->
        let settled = if l == Broken then Broken else Flat
         in item p settled (held || settled == Flat) y rest
      DVariant flatD brokenD -> case layout of
        Broken -> item p layout held brokenD rest
        _ -> item p layout held flatD rest
      DPrefer a b
        | fitting a || not (fitting b) -> item p layout held a rest
        | otherwise -> item p layout held b rest
        where
          fitting = fits unboxed limit mayBeDominated p layout held
      DNewline -> (p, True)
      DDeclDelimiter _ -> walk p rest
      DComment placement _ y -> case placement of
        InPlace -> case uncounted p [(layout, held, y)] of
          (p', False) -> walk p' rest
          stopped -> stopped
        EndsTheLine -> (fst (uncounted (space p) [(layout, held, y)]), True)
        HeldBack _ -> walk p rest
        OnItsOwnLines _ -> (p, True)
      DVerbatimBreak{} -> (p, True)
      DCppChoice{} -> (p, True)
      DCppDirective{} -> (p, True)
      DEmpty -> walk p rest
      DDeclarationsStart -> walk p rest
      _
        | Just (_, y) <- unwrap x -> item p layout held y rest
        | otherwise -> (p, True)
    uncounted p items =
      case reached unboxed limit mayBeDominated bound p items of
        (p', ended) -> (p'{pointWidest = pointWidest p}, ended)

-- | Does a comment end a line inside a bracket that a document opens, with
-- more of the document to follow, where it is laid out flat?
--
-- Only the document's own level counts: a group inside it settles that
-- for itself.
opensUp :: Doc -> Bool
opensUp d = case go' (Bracketing 0 False False) d of
  Bracketing _ _ opens -> opens
  where
    go' b@(Bracketing open ended opens) = \case
      DText _ t
        | T.null t -> b
        | otherwise -> printed
      DBracket side _ _ ->
        Bracketing
          (if side == OpeningBracket then open + 1 else open - 1)
          ended
          (opens || ended)
      DComment placement _ _ -> case placement of
        EndsTheLine -> ending
        OnItsOwnLines _ -> ending
        InPlace -> printed
        HeldBack _ -> b
      DGroup _ _ -> printed
      DCat x y -> after x y
      DVariant flatD _ -> go' b flatD
      DPrefer a _ -> go' b a
      DNewline -> lineEnded
      DVerbatimBreak{} -> lineEnded
      DCppChoice{} -> lineEnded
      DCppDirective{} -> lineEnded
      x -> maybe b (go' b . snd) (unwrap x)
      where
        printed = Bracketing open ended (opens || ended)
        ending = Bracketing open (ended || open > 0) opens
        lineEnded = Bracketing open False opens
        after x y = case go' b x of
          b'@(Bracketing _ _ True) -> b'
          b' -> go' b' y

-- | What 'opensUp' has found so far of the level of a document it walks.
data Bracketing
  = Bracketing
      -- | How many brackets were opened and not closed.
      !Int
      -- | Whether a comment ended a line inside one of them since a line
      -- last ended.
      !Bool
      -- | Whether more of the document followed such a comment.
      !Bool
