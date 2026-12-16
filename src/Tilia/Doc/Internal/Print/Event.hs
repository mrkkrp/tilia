{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Rendering 'Event's as 'Text'.
module Tilia.Doc.Internal.Print.Event
  ( Event (..),
    printEvents,
  )
where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Comments
  ( continuesHaddock,
    opensHaddock,
    opensLineHaddock,
    plainLineComment,
    triggered,
  )
import Tilia.Cpp.Expansion (endsInBackslash)
import Tilia.Doc.Internal
  ( Spill (..),
    TrailingWhitespace (..),
  )
import Tilia.Source.Lines (commentDepthAfter, opensLineComment)
import Tilia.Span (Span)

-- | A lower-level representation of what we print.
data Event
  = -- | Text, and the indentation of the line it begins, if it begins one.
    EText !(Maybe Int) !Text
  | -- | A space.
    ESpace
  | -- | A line of a comment held back for the end of the line, and where it
    -- goes if it spills under the line.
    EHeldBack !Spill !Text
  | -- | The end of a line with something on it.
    EEnd
  | -- | An empty line, asked for where nothing is on the line.
    EEmptyLine
  | -- | A break between two lines of reproduced text, and what to do with
    -- the whitespace the line ends in.
    EVerbatimBreak !TrailingWhitespace
  | -- | Whether what is written from here on is a note, which goes to the
    -- margin right above a directive.
    ENote !Bool
  | -- | A comment begins, where it was written, and whether the line ends
    -- with an opener.
    EComment !Span !Bool
  | -- | A directive on a line of its own, and whether it ends a branch.
    EDirective !Bool !Text

-- | The text what the walk wrote makes: one trailing newline, no blank
-- lines at the end, and trailing whitespace only where a verbatim line
-- keeps it.
printEvents :: [Event] -> Text
printEvents = go (Assembly [] [] emptyTail False Nothing Nothing) emptyDraft
  where
    go !a !x = \case
      [] ->
        T.concat . reverse
          $ foldr printLine (assemblyPrinted a)
          $ dropWhile (T.null . lineBody) (assemblyOpen a)
      e : es -> case e of
        EText Nothing t ->
          go
            (settled a)
            (commented a False t (appendText t (noting (assemblyNote a) x)))
            es
        EText (Just indent) t ->
          go
            (settled (apartFromComment t x (underHaddock t x a)))
            ( commented a True t . appendText t $
                emptyDraft{draftIndent = indent, draftNote = assemblyNote a}
            )
            es
        ESpace -> go a (appendText " " x) es
        EHeldBack spill t ->
          go
            (settled a)
            (noting False x{draftHeldBack = draftHeldBack x <> [(spill, t)]})
            es
        EEnd -> go (completing TrimWhitespace x a) emptyDraft es
        EEmptyLine
          | repeatsBlank a -> go a x es
          | otherwise -> go (completing TrimWhitespace x a) emptyDraft es
        EVerbatimBreak trailing ->
          go
            (completing trailing x a)
            emptyDraft{draftNote = assemblyNote a}
            es
        ENote note -> go a{assemblyNote = note} x es
        EComment c opened
          | assemblyComment a == Just c -> go a x es
          | otherwise ->
              go
                a{assemblyComment = Just c, assemblyPending = Just opened}
                x
                es
        EDirective ends t ->
          go
            ( completing TrimWhitespace (appendText t emptyDraft)
                . onOpen notesToMargin
                $ if ends then onOpen unspaced a else a
            )
            emptyDraft
            es
    settled a = case assemblyPending a of
      Nothing -> a
      Just _ -> a{assemblyPending = Nothing}
    commented a begins t = case assemblyPending a of
      Just opened
        | begins || opened,
          plainLineComment t ->
            \x -> x{draftComment = True}
      _ -> id
    onOpen f a = a{assemblyOpen = f (assemblyOpen a)}
    unspaced ls = case span (T.null . lineBody) ls of
      (blank : _, l : rest) | endsInBackslash (lineBody l) -> blank : l : rest
      (_, rest) -> rest
    notesToMargin = \case
      l : ls | lineNote l -> l{lineIndent = 0} : notesToMargin ls
      ls -> ls

-- | Lines put together from what the walk wrote, and what they tell the
-- lines after them.
data Assembly = Assembly
  { -- | The text of the lines that no directive can change any more, in
    -- pieces, most recent first.
    assemblyPrinted :: [Text],
    -- | The lines a directive may still change, most recent first: the run
    -- of empty lines and notes finished last, and the line under them.
    assemblyOpen :: [Line],
    -- | The tail of the line finished last.
    assemblyTail :: !Tail,
    -- | Whether what is written now is a note.
    assemblyNote :: !Bool,
    -- | The region of the comment written last, which a comment of the
    -- same region carries on, as the merge cuts one into lines.
    assemblyComment :: !(Maybe Span),
    -- | Whether the line ends with an opener where a comment that does not
    -- carry on the one before it began, until its first text: that text is
    -- kept apart from a Haddock above it where it begins a line, and the
    -- comment ends its line where it 'plainLineComment' and begins the line
    -- or follows nothing but an opener.
    assemblyPending :: !(Maybe Bool)
  }

-- | A line being put together, until it is finished.
data Draft = Draft
  { -- | The indentation it was started at.
    draftIndent :: !Int,
    -- | What has been written to it after its indentation, most recent
    -- first.
    draftFragments :: [Text],
    -- | Fragments held back until it ends, in the order they were given.
    -- The first goes at its end; any after it get lines of their own under
    -- it.
    draftHeldBack :: ![(Spill, Text)],
    -- | Whether a note is all that was written to it.
    draftNote :: !Bool,
    -- | Whether a fragment written to it 'opensLineHaddock'.
    draftHaddock :: !Bool,
    -- | Whether a comment that 'plainLineComment' ends it.
    draftComment :: !Bool
  }

-- | A line being put together with nothing on it.
emptyDraft :: Draft
emptyDraft =
  Draft
    { draftIndent = 0,
      draftFragments = [],
      draftHeldBack = [],
      draftNote = False,
      draftHaddock = False,
      draftComment = False
    }

-- | How a finished line ends, so far as the line under it depends on it.
data Tail = Tail
  { -- | The column of a remark it ends with or is put at, which a line of
    -- nothing but comments under it is put at where it would begin right
    -- of it.
    tailRemark :: !(Maybe Int),
    -- | Whether a Haddock written as @--@ lines runs to its end, so that
    -- the lexer reads a line under it that 'continuesHaddock' as more of
    -- it.
    tailHaddock :: !Bool,
    -- | Whether a comment that 'plainLineComment' ends it, other than a
    -- remark held back for its end.
    tailComment :: !Bool
  }

-- | The tail of a line that the line under it does not depend on.
emptyTail :: Tail
emptyTail = Tail Nothing False False

-- | Append a fragment, noting a Haddock it opens that 'opensLineHaddock'.
appendText ::
  -- | The fragment.
  Text ->
  -- | The line being put together.
  Draft ->
  Draft
appendText t x =
  x
    { draftFragments = t : draftFragments x,
      draftHaddock = draftHaddock x || opensLineHaddock t
    }

-- | Note that the line holds more than a note, unless what is about to be
-- written to it is one.
noting ::
  -- | Is what is about to be written a note?
  Bool ->
  -- | The line being put together.
  Draft ->
  Draft
noting note x
  | note || not (draftNote x) = x
  | otherwise = x{draftNote = False}

-- | Leave an empty line where a Haddock is about to begin a line right
-- under one that a comment ends.
apartFromComment ::
  -- | The text about to begin the line.
  Text ->
  -- | The line being put together, with nothing written to it yet.
  Draft ->
  -- | The lines so far.
  Assembly ->
  Assembly
apartFromComment t x a
  | tailComment (assemblyTail a), opensHaddock t = completing TrimWhitespace x a
  | otherwise = a

-- | Leave an empty line where a comment is about to begin a line that the
-- lexer would read as more of a Haddock written as @--@ lines above it.
underHaddock ::
  -- | The text about to begin the line.
  Text ->
  -- | The line being put together, with nothing written to it yet.
  Draft ->
  -- | The lines so far.
  Assembly ->
  Assembly
underHaddock t x a
  | isJust (assemblyPending a),
    continuesHaddock t,
    tailHaddock (assemblyTail a) =
      completing TrimWhitespace x a
  | otherwise = a

-- | Finish a line, with the held-back fragments that spill under it.
completing ::
  -- | What to do with whitespace the lines end in.
  TrailingWhitespace ->
  -- | The line.
  Draft ->
  -- | The lines so far.
  Assembly ->
  Assembly
completing trailing x a
  | null (draftHeldBack x) = placed (Line indent fragments note) (own Nothing) a
  | otherwise =
      foldl'
        spilledUnder
        (placed (Line indent body note) (own remark) a)
        (zip columns spilled)
  where
    indent = draftIndent x
    note = draftNote x
    own r = Tail r (draftHaddock x) (draftComment x)
    fragments =
      adjustTrailingWhitespace
        trailing
        (T.concat (reverse (draftFragments x)))
    (heldBack, spilled) = case draftHeldBack x of
      (_, t) : rest -> (adjustTrailingWhitespace trailing t, rest)
      [] -> ("", [])
    body
      | T.null fragments = heldBack
      | T.null heldBack = fragments
      | otherwise = fragments <> " " <> heldBack
    heldAt = T.length body - T.length heldBack
    remark
      | null spilled,
        heldAt > 0,
        "--" `T.isPrefixOf` heldBack =
          Just (indent + heldAt)
      | otherwise = Nothing
    columns = drop 1 (scanl columnFor (indent + heldAt) (fmap fst spilled))
    spilledUnder a' (column, (spill, t)) =
      placed
        ( Line
            (if spill == SpillAtMargin then 0 else column)
            (adjustTrailingWhitespace trailing t)
            False
        )
        emptyTail
          { tailComment = spill /= SpillUnderPrevious && plainLineComment t
          }
        a'
    columnFor previous = \case
      SpillAtIndentation -> indent + commaLed body
      SpillUnderPrevious -> previous
      SpillAtMargin -> previous

-- | Add a finished line under the line finished before it, printing every
-- line before it that no directive can change any more.
placed ::
  -- | The line.
  Line ->
  -- | The tail it ends with.
  Tail ->
  -- | The lines so far.
  Assembly ->
  Assembly
placed l own a = case under (assemblyTail a) (l, own) of
  (tail', l')
    | T.null (lineBody l') || lineNote l' ->
        a{assemblyTail = tail', assemblyOpen = l' : assemblyOpen a}
    | otherwise ->
        a
          { assemblyTail = tail',
            assemblyPrinted =
              foldr printLine (assemblyPrinted a) (assemblyOpen a),
            assemblyOpen = [l']
          }

-- | Put a finished line under the line finished before it, at the column
-- of the remark that line ends with or is put at where it holds nothing but
-- comments that would begin right of it, which is where a comment carrying
-- the remark on goes and how it is read again, with the tail it leaves.
under ::
  -- | The tail of the line above.
  Tail ->
  -- | The line, and the tail it ends with.
  (Line, Tail) ->
  (Tail, Line)
under above (l, own) = case tailRemark above of
  Just column
    | lineIndent l > column,
      maybe False plain (commentOpening (lineBody l)),
      isJust (commentDepthAfter 0 (lineBody l)) ->
        (carried{tailRemark = Just column}, l{lineIndent = column})
  _ -> (carried, l)
  where
    carried
      | tailHaddock above,
        continuesHaddock (lineBody l) =
          own{tailHaddock = True}
      | otherwise = own
    plain = not . triggered . T.stripStart

-- | What follows the opening of a comment that text begins with, rather
-- than an operator made of dashes or a pragma, if it begins with one.
commentOpening :: Text -> Maybe Text
commentOpening t
  | opensLineComment t = Just (T.dropWhile (== '-') t)
  | Just inside <- T.stripPrefix "{-" t,
    not ("#" `T.isPrefixOf` inside) =
      Just inside
  | otherwise = Nothing

-- | The width of the leading comma a line begins with, if it begins with
-- one, which what lines up with the line lines up past.
commaLed :: Text -> Int
commaLed body = if ", " `T.isPrefixOf` body then 2 else 0

-- | Would an empty line here be the first line or a second empty one in a
-- row?
repeatsBlank :: Assembly -> Bool
repeatsBlank a = case assemblyOpen a of
  l : _ -> T.null (lineBody l)
  [] -> True

-- | Handle the given line according to the 'TrailingWhitespace' style.
adjustTrailingWhitespace ::
  -- | What to do with the whitespace.
  TrailingWhitespace ->
  -- | The line.
  Text ->
  Text
adjustTrailingWhitespace = \case
  TrimWhitespace -> T.stripEnd
  KeepWhitespace -> id

-- | A finished line.
data Line = Line
  { -- | Its indentation.
    lineIndent :: !Int,
    -- | What it holds after its indentation.
    lineBody :: !Text,
    -- | Whether a note is all it holds, which puts it at the margin right
    -- above a directive.
    lineNote :: !Bool
  }

-- | Put the text of a line before what was printed before it.
printLine ::
  -- | The line.
  Line ->
  -- | What was printed, in pieces, most recent first.
  [Text] ->
  [Text]
printLine l printed
  | T.null (lineBody l) = "\n" : printed
  | otherwise = "\n" : lineBody l : T.replicate (lineIndent l) " " : printed
