{-# LANGUAGE DataKinds #-}

-- | Where the lines the printer's walk writes begin: at the indentation of
-- the innermost relation or alignment, a relation counting its steps from
-- the base of the referent it points to.
module Tilia.Doc.Internal.Print.Indent
  ( Nest (..),
    margin,
    point,
    text,
    referent,
    indented,
    aligned,
    passedOver,
    branch,
  )
where

import Data.Choice (Choice)
import Data.Foldable (asum)
import Data.HashMap.Strict qualified as HashMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Doc.Internal (Ptr (..), TextClass)
import Tilia.Doc.Internal.Print.Out (Out (..), Referents (..))
import Tilia.Doc.Internal.Print.Page (Page (..), current)
import Tilia.Doc.Internal.Print.Page qualified as Page
import Tilia.Doc.Internal.Print.Point (Point (..), startingAt)
import Tilia.Span (Span)

-- | Where the lines of what is walked begin.
data Nest = Nest
  { -- | Columns per indentation step.
    nestStep :: !Int,
    -- | The column a new line starts at.
    nestIndent :: !Int,
    -- | The column 'nestIndent' was counted from: the indentation without
    -- the steps of the innermost 'DIndented', or 'nestIndent' itself where
    -- a 'DAligned' was entered inside it.
    nestBase :: !Int,
    -- | The line the innermost 'DIndented' was entered on, unless a
    -- 'DAligned' was entered inside it.
    nestWithin :: !Int
  }

-- | Lines at the margin.
margin ::
  -- | Columns per indentation step.
  Int ->
  Nest
margin columns = Nest columns 0 0 (-1)

-- | Where what is written next begins: where the line has reached, or the
-- indentation where it has not begun.
point ::
  -- | Where lines begin.
  Nest ->
  -- | The output so far.
  Out ->
  Point
point nest out
  | pageStarted page = pagePoint page
  | otherwise = startingAt (nestIndent nest)
  where
    page = outPage out

-- | Write a fragment, settling the provisional bases: that of a referent
-- entered on an earlier line becomes the indentation it was entered at.
text ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | Where lines begin.
  Nest ->
  -- | What the fragment is.
  TextClass ->
  -- | The fragment.
  Text ->
  -- | The output so far.
  Out ->
  Out
text unboxed nest c t out
  | T.null t = out
  | otherwise =
      Out
        { outPage = Page.text unboxed (nestIndent nest) c t page,
          outReferents = case referentsProvisional refs of
            [] -> refs
            ks ->
              refs
                { referentsBase = foldr place (referentsBase refs) ks,
                  referentsProvisional = []
                }
        }
  where
    page = outPage out
    refs = outReferents out
    place (k, line, indent)
      | line == pageBegun page = id
      | otherwise = HashMap.adjust (const indent) k

-- | Walk a referent, recording where steps from it count from, unless it
-- has a region that a referent was recorded with already.
referent ::
  -- | Where lines begin.
  Nest ->
  -- | Its region.
  Maybe Span ->
  -- | Write its document, as the walk lays it out.
  (Out -> Out) ->
  -- | The output so far.
  Out ->
  Out
referent nest k writeReferent out
  | isJust k, HashMap.member k (referentsBase refs) = writeReferent out
  | pageStarted page,
    pageBegun page == nestWithin nest =
      writeReferent
        out
          { outReferents =
              (recorded k (nestBase nest) refs)
                { referentsProvisional =
                    (k, pageBegun page, nestIndent nest)
                      : referentsProvisional refs
                }
          }
  | otherwise =
      writeReferent out{outReferents = recorded k (nestIndent nest) refs}
  where
    page = outPage out
    refs = outReferents out
{-# INLINE referent #-}

-- | Walk a document so many steps in from the base of the referent a
-- pointer names, recording each region it names as having that base.
indented ::
  -- | Where lines begin around it.
  Nest ->
  -- | The steps.
  Int ->
  -- | The pointer.
  Ptr ->
  -- | Write the document, as the walk lays it out from where its
  -- lines begin.
  (Nest -> Out -> Out) ->
  -- | The output so far.
  Out ->
  Out
indented nest n (Ptr names) writeIndented out =
  writeIndented
    nest
      { nestIndent = nestedBy (nestStep nest) n base,
        nestBase = base,
        nestWithin = current (outPage out)
      }
    out{outReferents = aliased}
  where
    refs = outReferents out
    bases = referentsBase refs
    base =
      fromMaybe (error "Tilia: dangling pointer") . asum $
        fmap (`HashMap.lookup` bases) names
    aliased = case names of
      _ :| [] -> refs
      _ -> foldr (`recorded` base) refs names
{-# INLINE indented #-}

-- | Walk a document with its lines so many columns right of the column it
-- begins at.
aligned ::
  -- | Where lines begin around it.
  Nest ->
  -- | The columns.
  Int ->
  -- | Write the document, as the walk lays it out from where its
  -- lines begin.
  (Nest -> Out -> Out) ->
  -- | The output so far.
  Out ->
  Out
aligned nest n writeAligned out =
  writeAligned nest{nestIndent = c, nestBase = c, nestWithin = -1} out
  where
    c = pointColumn (point nest out) + n
{-# INLINE aligned #-}

-- | Walk a comment as no part of the referents it is written in, the
-- lines it takes not counting as theirs.
passedOver ::
  -- | Write the comment, as the walk lays it out.
  (Out -> Out) ->
  -- | The output so far.
  Out ->
  Out
passedOver writeComment out =
  out'
    { outReferents =
        (outReferents out')
          { referentsProvisional =
              [(k, line + taken, i) | (k, line, i) <- referentsProvisional refs]
          }
    }
  where
    refs = outReferents out
    out' = writeComment out{outReferents = refs{referentsProvisional = []}}
    taken = pageBegun (outPage out') - pageBegun (outPage out)
{-# INLINE passedOver #-}

-- | Walk an alternative of a choice from the referents before the choice,
-- what it or an alternative before it placed staying placed.
branch ::
  -- | The output before the choice.
  Out ->
  -- | Write the alternative, as the walk lays it out.
  (Out -> Out) ->
  -- | The output so far.
  Out ->
  Out
branch before writeAlternative out =
  out'
    { outReferents =
        Referents
          { referentsBase = foldl' place (referentsBase earlier) placed,
            referentsProvisional =
              filter
                (`elem` referentsProvisional this)
                (referentsProvisional earlier),
            referentsRecorded =
              referentsRecorded this <> referentsRecorded earlier
          }
    }
  where
    from = outReferents before
    earlier = outReferents out
    out' = writeAlternative out{outReferents = from{referentsRecorded = []}}
    this = outReferents out'
    placed =
      referentsRecorded this <> [k | (k, _, _) <- referentsProvisional from]
    place bases k
      | baseOf earlier == baseOf from,
        Just base <- baseOf this =
          HashMap.insert k base bases
      | otherwise = bases
      where
        baseOf = HashMap.lookup k . referentsBase

-- | Record the base of a region.
recorded ::
  -- | The region.
  Maybe Span ->
  -- | Its base.
  Int ->
  -- | What is known of the referents written so far.
  Referents ->
  Referents
recorded k base refs =
  refs
    { referentsBase = HashMap.insert k base (referentsBase refs),
      referentsRecorded = k : referentsRecorded refs
    }

-- | The indentation so many steps in from another, where a step wider than
-- two columns is taken from the nearest multiple of itself at or left of
-- it, as Fourmolu does.
nestedBy ::
  -- | Columns per indentation step.
  Int ->
  -- | The steps.
  Int ->
  -- | The indentation to step in from.
  Int ->
  Int
nestedBy columns steps indent
  | columns > 2, steps > 0 = indent `div` columns * columns + steps * columns
  | otherwise = indent + steps * columns
