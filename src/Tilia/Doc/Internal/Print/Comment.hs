{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Low-level comment handling.
module Tilia.Doc.Internal.Print.Comment
  ( comment,
    uncrowded,
  )
where

import Data.Maybe (isNothing)
import Data.Text (Text)

import Tilia.Doc.Internal
  ( CommentPlacement (..),
    Doc (..),
    LineStart (..),
    Spill (..),
    unwrap,
    wrap,
  )
import Tilia.Doc.Internal.Print.Indent (passedOver)
import Tilia.Doc.Internal.Print.Out (Out (..), onPage)
import Tilia.Doc.Internal.Print.Page
import Tilia.Span (Span)

-- | Put a comment among the lines around it according to its placement.
comment ::
  -- | The indentation in force.
  Int ->
  -- | How it is placed.
  CommentPlacement ->
  -- | Where it was written.
  Span ->
  -- | Its document.
  Doc ->
  -- | Write its document, as the walk lays it out.
  (Out -> Out) ->
  -- | The output so far.
  Out ->
  Out
comment indent placement c d writeComment = passedOver $ case placement of
  InPlace -> writeComment . onPage (crowding False . begins)
  EndsTheLine ->
    onPage endLine . writeComment . onPage (space . crowding True . begins)
  HeldBack spill ->
    onPage $
      crowding False . holdBack indent c (heldBackLines spill d) . begins
  OnItsOwnLines gap ->
    onPage endLine . writeComment . onPage (begins . apart gap)
  where
    begins = commentBegins c
    apart gap page
      | pageOpened page, isNothing (pageRemark page) = space page
      | gap = emptyLine (endLine page)
      | otherwise = endLine page
{-# INLINE comment #-}

-- | Write a document, and where a remark held back for the end of a line
-- was crowded out, write it again with that remark ending its line where
-- it stands, until no remark is crowded out.
uncrowded ::
  -- | Write a document on a page with nothing on it, as the walk
  -- lays it out.
  (Doc -> Out) ->
  -- | The document.
  Doc ->
  Out
uncrowded writeDocument doc = case pageCrowded (outPage out) of
  [] -> out
  crowded -> uncrowded writeDocument (endingTheirLines crowded doc)
  where
    out = writeDocument doc

-- | The lines of a comment to hold back for the end of a line, each with
-- where it goes once it spills under that line: at the margin where a break
-- to the margin begins it, and as told otherwise.
heldBackLines ::
  -- | Where a line that spills goes.
  Spill ->
  -- | The comment.
  Doc ->
  [(Spill, Text)]
heldBackLines spill d = reverse (collect d [(spill, "")])
  where
    collect = \case
      DText _ t -> \case
        (s, l) : ls -> (s, l <> t) : ls
        [] -> [(spill, t)]
      DVerbatimBreak AtMargin _ -> ((SpillAtMargin, "") :)
      DVerbatimBreak AtIndent _ -> ((spill, "") :)
      DCat a b -> collect b . collect a
      x -> maybe id (collect . snd) (unwrap x)

-- | The document with each of these remarks ending its line where it stands
-- rather than held back to the end of it.
endingTheirLines ::
  -- | Where the remarks were written.
  [Span] ->
  -- | The document.
  Doc ->
  Doc
endingTheirLines crowded = go
  where
    go = \case
      DComment (HeldBack _) c d | c `elem` crowded -> DComment EndsTheLine c d
      DCat a b -> DCat (go a) (go b)
      DVariant a b -> DVariant (go a) (go b)
      DPrefer a b -> DPrefer (go a) (go b)
      DCppChoice cs bs e -> DCppChoice cs [(t, go d) | (t, d) <- bs] (go e)
      d
        | Just (w, x) <- unwrap d -> wrap w (go x)
        | otherwise -> d
