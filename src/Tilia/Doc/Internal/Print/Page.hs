{-# LANGUAGE DataKinds #-}

-- | What the printer's walk has written, and what it knows of the line it
-- is writing: where that line has reached and what it ends with.
module Tilia.Doc.Internal.Print.Page
  ( Page (..),
    emptyPage,
    finished,
    current,
    text,
    space,
    opener,
    endLine,
    emptyLine,
    verbatimBreak,
    directive,
    note,
    commentBegins,
    holdBack,
    crowding,
  )
where

import Data.Choice (Choice)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Doc.Internal
  ( LineStart (..),
    Spill,
    TextClass,
    TrailingWhitespace,
  )
import Tilia.Doc.Internal.Print.Event (Event (..))
import Tilia.Doc.Internal.Print.Point
  ( Point (..),
    startedAtMargin,
    startingAt,
    writing,
  )
import Tilia.Doc.Internal.Print.Point qualified as Point
import Tilia.Span (Span)

-- | What has been written, and what is known of the line being written, so
-- far as what is written next depends on it.
data Page = Page
  { -- | What was written, most recent first.
    pageEvents :: [Event],
    -- | How many lines were begun.
    pageBegun :: !Int,
    -- | The remarks held back for a line that what came after them crowded
    -- out, which end their lines where they stand when the document is
    -- printed again.
    pageCrowded :: ![Span],
    -- | Whether the line being written has begun, with something written
    -- to it or with what it reproduces starting it at the margin.
    pageStarted :: !Bool,
    -- | The first remark held back for the line, and the column it had
    -- reached when it was.
    pageRemark :: !(Maybe (Span, Int)),
    -- | Whether the line ends with an opener, spaces aside: an opening
    -- bracket, or a leading separator that keeps what it leads on its line.
    pageOpened :: !Bool,
    -- | Where the line has reached.
    pagePoint :: !Point
  }

-- | A page with nothing written on it.
emptyPage :: Page
emptyPage =
  Page
    { pageEvents = [],
      pageBegun = 0,
      pageCrowded = [],
      pageStarted = False,
      pageRemark = Nothing,
      pageOpened = False,
      pagePoint = startingAt 0
    }

-- | What was written, in order, with the line being written ended.
finished :: Page -> [Event]
finished = reverse . pageEvents . endLine

-- | Note what was written.
written :: Event -> Page -> Page
written e page = page{pageEvents = e : pageEvents page}

-- | The line being written, counted by 'pageBegun', if it has begun.
current :: Page -> Int
current page = if pageStarted page then pageBegun page else -1

-- | Write a fragment that is not empty, starting the line at the
-- indentation if this is the first thing on it, after what goes right
-- before it there.
text ::
  -- | Whether @(#@ and @#)@ lex as brackets.
  Choice "unboxedSumOrTuples" ->
  -- | The indentation in force.
  Int ->
  -- | What the fragment is.
  TextClass ->
  -- | The fragment.
  Text ->
  -- | The page so far.
  Page ->
  Page
text unboxed indent c t page =
  page
    { pageEvents =
        EText begins t
          : (if spaced then ESpace : pageEvents page else pageEvents page),
      pageStarted = True,
      pageOpened = False,
      pagePoint = after
    }
  where
    (spaced, after) = writing unboxed c t from
    (begins, from)
      | pageStarted page = (Nothing, pagePoint page)
      | otherwise = (Just indent, startingAt indent)

-- | Lay out a space, unless the line has not started or already ends in
-- one, writing it with the text that comes after it.
space :: Page -> Page
space page = page{pagePoint = Point.space (pagePoint page)}

-- | Note that the line being written ends with an opener.
opener :: Page -> Page
opener page = page{pageOpened = True}

-- | End the line if anything is on it, and do nothing otherwise.
endLine :: Page -> Page
endLine page
  | pageStarted page = fresh (written EEnd page)
  | otherwise = page

-- | Ask for an empty line where a line has just ended, and do nothing on a
-- line with something on it.
emptyLine :: Page -> Page
emptyLine page
  | pageStarted page = page
  | otherwise = written EEmptyLine page

-- | Begin a new line.
fresh :: Page -> Page
fresh page =
  page
    { pageBegun = pageBegun page + 1,
      pageStarted = False,
      pageRemark = Nothing,
      pageOpened = False,
      pagePoint = startingAt 0
    }

-- | End the line between two lines of reproduced text, which crowds out a
-- remark held back for it.
verbatimBreak ::
  -- | Where the next line begins.
  LineStart ->
  -- | What to do with the whitespace the line ends in.
  TrailingWhitespace ->
  -- | The page so far.
  Page ->
  Page
verbatimBreak lineStart trailing page = case lineStart of
  AtMargin ->
    broken{pageStarted = True, pagePoint = startedAtMargin}
  AtIndent -> broken
  where
    broken =
      fresh (written (EVerbatimBreak trailing) (crowding True page))

-- | Put a directive at the margin, on a line of its own.
directive ::
  -- | Does it end a branch?
  Bool ->
  -- | The directive.
  Text ->
  -- | The page so far.
  Page ->
  Page
directive ends t = fresh . written (EDirective ends t) . endLine

-- | Note whether what is written from here on is a note.
note :: Bool -> Page -> Page
note = written . ENote

-- | Note that a comment written at this region begins, and whether the
-- line ends with an opener there.
commentBegins :: Span -> Page -> Page
commentBegins c page = written (EComment c (pageOpened page)) page

-- | Hold the lines of a remark back for the end of the line, or write them
-- on lines of their own where nothing is on the line, noting the remark as
-- the line's where it is the first held back for it.
holdBack ::
  -- | The indentation in force.
  Int ->
  -- | Where the remark was written.
  Span ->
  -- | Its lines, each with where it goes if it spills under the line.
  [(Spill, Text)] ->
  -- | The page so far.
  Page ->
  Page
holdBack indent r ls page
  | isNothing (pageRemark page),
    pageStarted page =
      held{pageRemark = Just (r, pointColumn (pagePoint page))}
  | otherwise = held
  where
    held = foldl' (\p (spill, t) -> holdBackLine indent spill t p) page ls

-- | Hold a line of a comment back until the line ends, or write it on a
-- line of its own where nothing is on the line.
holdBackLine ::
  -- | The indentation in force.
  Int ->
  -- | Where it goes if it spills under the line.
  Spill ->
  -- | The line of the comment.
  Text ->
  -- | The page so far.
  Page ->
  Page
holdBackLine indent spill t page
  | pageStarted page =
      written (EHeldBack spill t) page
  | T.null t = page
  | otherwise =
      fresh (written EEnd (written (EText (Just indent) t) page))

-- | Record the remark held back for the line as crowded out where what
-- comes next would come before it: a comment after code written after it,
-- or a comment or a verbatim break that ends the line.
crowding ::
  -- | Does what comes next end the line?
  Bool ->
  -- | The page so far.
  Page ->
  Page
crowding ends page = case pageRemark page of
  Just (r, column)
    | ends || pointColumn (pagePoint page) > column ->
        page{pageCrowded = r : pageCrowded page, pageRemark = Nothing}
  _ -> page
