{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The printer.
module Tilia.Doc.Internal.Print
  ( printDoc,
  )
where

import Data.Choice (Choice, pattern Is)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Doc.Internal
import Tilia.Doc.Internal.Print.Comment (comment, uncrowded)
import Tilia.Doc.Internal.Print.Event (printEvents)
import Tilia.Doc.Internal.Print.Fit (fits, fracture, opensUp)
import Tilia.Doc.Internal.Print.Indent
import Tilia.Doc.Internal.Print.Out (Out (..), emptyOut, onPage)
import Tilia.Doc.Internal.Print.Page
  ( emptyLine,
    emptyPage,
    endLine,
    finished,
    opener,
    space,
    verbatimBreak,
  )
import Tilia.Doc.Internal.Print.Page qualified as Page
import Tilia.Settings (Settings (..), indentationColumns)

-- | Turn a document into text.
printDoc ::
  -- | What to print it with.
  Settings ->
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | The document.
  Doc ->
  Text
printDoc settings unboxed =
  printEvents . finished . outPage . uncrowded walk
  where
    walk d = go env d (emptyOut emptyPage)
    env =
      Env
        { envLimit = settingsColumnLimit settings,
          envUnboxed = unboxed,
          envNest = margin (indentationColumns (settingsIndentation settings)),
          envLayout = Broken,
          envHeldFlat = False,
          envMayBeDominated = Is #mayBeDominated
        }

-- | The environment we maintain while we walk 'Doc'.
data Env = Env
  { -- | The column limit.
    envLimit :: !Int,
    -- | Whether @(#@ and @#)@ lex as brackets.
    envUnboxed :: !(Choice "unboxedSumOrTuples"),
    -- | Where lines begin.
    envNest :: !Nest,
    -- | The layout of the innermost group as it settled, 'Frangible' where
    -- a frangible group settled flat, so that each alternative of a choice
    -- in it, which fitting does not measure, settles on its own.
    envLayout :: !Layout,
    -- | Whether a 'Frangible' group here stays flat whatever its width, as
    -- in a group that settled flat or a declaration joined to a neighbour,
    -- unless a broken group or an alternative of a choice is in between.
    envHeldFlat :: !Bool,
    -- | Whether a line here may be dominated, as none is inside a group
    -- that broke because its line was not.
    envMayBeDominated :: !(Choice "mayBeDominated")
  }

-- | Walk a document, writing what it lays out.
go ::
  -- | What is in force where the document is.
  Env ->
  -- | The document.
  Doc ->
  -- | The output so far.
  Out ->
  Out
go env = \case
  DEmpty -> id
  DText c t -> text (envUnboxed env) (envNest env) c t
  DSpace -> onPage space
  DBreak
    | broken -> onPage endLine
    | otherwise -> onPage space
  DBreak'
    | broken -> onPage endLine
    | otherwise -> id
  DNewline -> onPage endLine
  DVerbatimBreak lineStart trailing -> onPage (verbatimBreak lineStart trailing)
  d@(DCat _ _)
    | runsInto d -> run env (concatenated d)
    | otherwise -> along d
  DReferent k d -> referent (envNest env) k (go env d)
  DIndented n ptr d -> indented (envNest env) n ptr (within d)
  DAligned n d -> aligned (envNest env) n (within d)
  DCppMarginNote d ->
    onPage (Page.note False) . go env d . onPage (Page.note True)
  DGroup l d -> \out -> case settled env out l d of
    (layout, mayBeDominated) ->
      go
        env
          { envLayout = layout,
            envHeldFlat = layout /= Broken,
            envMayBeDominated = mayBeDominated
          }
        d
        out
  DVariant flatD brokenD
    | broken -> go env brokenD
    | otherwise -> go env flatD
  DPrefer a b -> \out ->
    let fitting =
          fits
            (envUnboxed env)
            (envLimit env)
            (envMayBeDominated env)
            (point (envNest env) out)
            (envLayout env)
            (envHeldFlat env)
     in go env (if fitting a || not (fitting b) then a else b) out
  DLocated _ d -> go env d
  DFence _ d -> go env d
  DDeclDelimiter DeclSeparate -> onPage emptyLine
  DDeclDelimiter _ -> id
  DSeparator LeadingSeparator l@(DCat _ DSpace) _ ->
    onPage opener . go env l
  DSeparator LeadingSeparator l _ -> go env l
  DSeparator TrailingSeparator _ t -> go env t
  DBracket OpeningBracket _ d -> onPage opener . go env d
  DBracket ClosingBracket _ d -> go env d
  DComment placement c d ->
    comment (nestIndent (envNest env)) placement c d (go env d)
  DCppChoice cs branches fallback -> choice env cs branches fallback
  DCppDirective _ t -> onPage (Page.directive False ("#" <> t))
  DDeclarationsStart -> id
  where
    broken = envLayout env == Broken
    within d nest = go env{envNest = nest} d
    along = \case
      DCat a b -> along b . along a
      x -> go env x

-- | The layout a group settles on, broken where it opens up, or where it
-- is frangible, nothing holds it flat and it does not fit, and whether a
-- line in it may be dominated.
settled ::
  -- | What is in force where the group is.
  Env ->
  -- | The output so far.
  Out ->
  -- | The layout it asks for.
  Layout ->
  -- | Its document.
  Doc ->
  (Layout, Choice "mayBeDominated")
settled env out l d = case l of
  Frangible
    | not (envHeldFlat env),
      Just (_, _, mayBeDominated) <-
        fracture
          (envUnboxed env)
          (envLimit env)
          (envMayBeDominated env)
          (point (envNest env) out)
          d ->
        (Broken, mayBeDominated)
  _ | l /= Broken, opensUp d -> (Broken, envMayBeDominated env)
  _ -> (l, envMayBeDominated env)

-- | Write a choice the preprocessor makes: each alternative under its
-- directive, written from the referents before the choice, then @#endif@.
--
-- The alternatives stay held where a run holds the choice, the layout in
-- force broken, but not where a flat group does.
choice ::
  -- | What is in force where the choice is.
  Env ->
  -- | The conditionals of the input it was printed from.
  [Conditional] ->
  -- | Each alternative with the guard of the directive above it.
  [(Text, Doc)] ->
  -- | The alternative under @#else@.
  Doc ->
  -- | The output so far.
  Out ->
  Out
choice env cs branches fallback out =
  onPage
    (Page.directive True ("#endif" <> afterEndif))
    (foldl' alternative out alternatives)
  where
    conditional = listToMaybe cs
    guards = maybe (fmap fst branches) conditionalGuards conditional
    afterElse = foldMap conditionalElse conditional
    afterEndif = foldMap conditionalEndif conditional
    alternatives =
      zip3 (False : repeat True) guards (fmap snd branches)
        <> [ (True, "else" <> afterElse, fallback)
           | not (printsNothing fallback && T.null afterElse)
           ]
    alternative o (ends, g, d) =
      branch
        out
        (go env{envHeldFlat = envHeldFlat env && broken} (regrouped d))
        (onPage (Page.directive ends ("#" <> g)) o)
    regrouped d = case envLayout env of
      Frangible -> DGroup Frangible d
      _ -> d
    broken = envLayout env == Broken

-- | Walk the things a run concatenates, keeping every 'Frangible' group
-- flat in each that 'glued' says a gap leaving no empty line is next to.
run ::
  -- | What is in force where the run is.
  Env ->
  -- | The things it concatenates.
  [Doc] ->
  -- | The output so far.
  Out ->
  Out
run env xs out = foldl' item out (zip (glued xs) xs)
  where
    item o (holding, x) = go env{envHeldFlat = envHeldFlat env || holding} x o

-- | Does a gap among the things a document concatenates leave no empty
-- line, holding the items of a run on either side of it?
runsInto :: Doc -> Bool
runsInto = \case
  DCat a b -> runsInto a || runsInto b
  DDeclDelimiter style -> style == DeclJoined
  _ -> False

-- | For each of the things a run concatenates, whether the nearest gap
-- above or below it, on its side of where the declarations begin, leaves
-- no empty line.
glued :: [Doc] -> [Bool]
glued xs = zipWith (||) (above xs) (drop 1 (reverse (above (reverse xs))))
  where
    above = scanl nearest False
    nearest g = \case
      DDeclDelimiter style -> style == DeclJoined
      DDeclarationsStart -> False
      _ -> g

-- | The things a document concatenates.
concatenated :: Doc -> [Doc]
concatenated = \case
  DCat a b -> concatenated a <> concatenated b
  DEmpty -> []
  d -> [d]
