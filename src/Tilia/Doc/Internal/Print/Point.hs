{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where a line has reached, and how text is written there: the space it
-- takes back before it, or the space that keeps it apart from a token it
-- would run into.
module Tilia.Doc.Internal.Print.Point
  ( Point (..),
    startingAt,
    startedAtMargin,
    space,
    printedColumn,
    writing,
  )
where

import Data.Char (GeneralCategory (..), generalCategory, isAlphaNum)
import Data.Choice (Choice, isTrue)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Parser.CharClass (is_symbol)

import Tilia.Doc.Internal (TextClass (..))

-- | What a line ends with, so far as a space asked for next, text that
-- 'takesSpaceBack' and text that 'clashes' depend on it.
data Seam
  = -- | Text ending in these two characters, the first a space where the
    -- line holds only one: a space asked for is printed.
    AfterText !Char !Char
  | -- | A space laid out after text ending in these two characters: a space
    -- asked for is not printed, and text that 'takesSpaceBack' takes it
    -- back.
    AfterSpace !Char !Char
  | -- | Nothing, or a space that is part of the text: a space asked for is
    -- not printed, and there is none to take back.
    AfterNothing

-- | Where a line has reached: its column, counting a space laid out at its
-- end, what it ends with, and the widest fragment written on it.
data Point = Point
  { -- | The column.
    pointColumn :: !Int,
    -- | What the line ends with.
    pointSeam :: !Seam,
    -- | The width of the widest fragment written on the line.
    pointWidest :: !Int
  }

-- | A line that nothing was written to yet, which starts at this column.
startingAt :: Int -> Point
startingAt column = Point column AfterNothing 0

-- | A line that reproduced text started at the margin, where a space laid
-- out is printed.
startedAtMargin :: Point
startedAtMargin = Point 0 (AfterText ' ' ' ') 0

-- | The column a line reaches as printed, without a space laid out at its
-- end.
printedColumn :: Point -> Int
printedColumn p = case pointSeam p of
  AfterSpace _ _ -> pointColumn p - 1
  _ -> pointColumn p
{-# INLINE printedColumn #-}

-- | Lay out a space, unless the line ends in one or in nothing, writing it
-- with the text that comes after it.
space :: Point -> Point
space p = case pointSeam p of
  AfterText before final ->
    p{pointColumn = pointColumn p + 1, pointSeam = AfterSpace before final}
  _ -> p
{-# INLINE space #-}

-- | Write a fragment that is not empty: whether a space goes right before
-- it, and where the line reaches after it.
writing ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | What the fragment is.
  TextClass ->
  -- | The fragment.
  Text ->
  -- | Where the line has reached.
  Point ->
  (Bool, Point)
writing unboxed c t (Point column seam widest) =
  ( spaced,
    Point
      (column - laid + fromEnum spaced + width)
      (seamAfter (if spaced then ' ' else final) c t)
      (max widest width)
  )
  where
    width = T.length t
    (spaced, final, laid) = case seam of
      AfterText before f -> (clashes unboxed before f t, f, 0)
      AfterSpace before f ->
        (not (takesSpaceBack c) || clashes unboxed before f t, f, 1)
      AfterNothing -> (False, ' ', 0)
{-# INLINE writing #-}

-- | Does text of this class take back a space laid out right before it?
takesSpaceBack :: TextClass -> Bool
takesSpaceBack = \case
  Plain -> False
  Hugging -> True
  QuotationOpener -> False

-- | Would text written right after text ending in these two characters lex
-- as other than the two of them, running into one operator or one name, or
-- opening a block comment, a character literal, or, where they are
-- brackets, @(#@ or @#)@?
clashes ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | The character before the last one written, a space where there is
  -- none.
  Char ->
  -- | The last character written.
  Char ->
  -- | The text to write.
  Text ->
  Bool
clashes unboxed before final t = case T.uncons t of
  Nothing -> False
  Just (first, rest) ->
    (symbolic final && symbolic first)
      || (namish final && (word first || first == '\''))
      || (final == '{' && first == '-')
      || (before == '\'' && first == '\'')
      || (final == '\'' && before /= '\'' && T.take 1 rest == "'")
      || ( isTrue unboxed
             && ( (final == '(' && first == '#')
                    || ( final == '#'
                           && T.elem before " (),;[]{}`"
                           && first == ')'
                       )
                )
         )
  where
    word c = isAlphaNum c || c == '_'
    namish c = word c || (c == '\'' && word before)

-- | What a line ends with once a fragment of a class is written to it:
-- past the opening bracket of a quotation, text that nothing 'clashes'
-- with.
seamAfter ::
  -- | The character right before the fragment, a space where there is
  -- none.
  Char ->
  -- | What the fragment is.
  TextClass ->
  -- | The fragment.
  Text ->
  Seam
seamAfter before c t = case T.unsnoc t of
  Nothing -> AfterNothing
  Just _ | c == QuotationOpener -> AfterText ' ' ' '
  Just (_, ' ') -> AfterNothing
  Just (rest, final) -> AfterText (maybe before snd (T.unsnoc rest)) final

-- | Does GHC's lexer read this character as part of an operator?
symbolic :: Char -> Bool
symbolic c
  | c <= '\127' = is_symbol c
  | otherwise = case generalCategory c of
      ConnectorPunctuation -> True
      DashPunctuation -> True
      OtherPunctuation -> True
      MathSymbol -> True
      CurrencySymbol -> True
      ModifierSymbol -> True
      OtherSymbol -> True
      _ -> False
