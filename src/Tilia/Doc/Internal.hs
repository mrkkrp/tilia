{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The document representation and the engine that turns it into text.
module Tilia.Doc.Internal
  ( -- * Documents
    Doc (..),
    LineStart (..),
    TrailingWhitespace (..),
    Layout (..),
    SeparatorSide (..),
    BracketSide (..),
    Clash (..),
    DeclDelimiterStyle (..),
    CommentPlacement (..),
    Spill (..),
    Conditional (..),
    conditionalRange,
    printsNothing,
    namesOnly,
    referentIn,
    Wrapper (..),
    unwrap,
    wrap,
    layoutInside,

    -- * Rendering
    printDoc,
  )
where

import Control.Applicative ((<|>))
import Data.Foldable (asum)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.List (unsnoc)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Parser.CharClass (is_symbol)

import Tilia.Comments
  ( continuesHaddock,
    isDivider,
    opensHaddock,
    opensLineHaddock,
    triggered,
  )
import Tilia.Cpp.Expansion (endsInBackslash)
import Tilia.Settings (Settings (..), indentationColumns)
import Tilia.Source.Lines (commentDepthAfter, opensLineComment)
import Tilia.Span (Span)

----------------------------------------------------------------------------
-- Documents

-- | A description of what to print.
data Doc
  = -- | Print nothing.
    DEmpty
  | -- | Concatenation.
    DCat !Doc !Doc
  | -- | A literal fragment. Must not contain a line break, use 'DNewline'
    -- instead.
    DText !Text
  | -- | A space. Repeats collapse, and one at the end of a line is dropped.
    DSpace
  | -- | A space only where the texts printed either side of it would lex as
    -- one, as the clash says, and nothing otherwise.
    DSpaceGuardAgainst !Clash
  | -- | A space when the enclosing group is flat, a line break when it is
    -- broken.
    DBreak
  | -- | Nothing when the enclosing group is flat, a line break when it is
    -- broken.
    DBreak'
  | -- | The start of a new line, whatever the enclosing group: it ends the
    -- line if anything is on it and does nothing otherwise, so that no
    -- number of them leaves an empty line.
    DNewline
  | -- | A line break between two lines of text that is being reproduced
    -- rather than laid out.
    DVerbatimBreak !LineStart !TrailingWhitespace
  | -- | Lay the enclosed document out flat or broken.
    DGroup !Layout !Doc
  | -- | Choose between two documents according to the enclosing group: the
    -- first when it is flat, the second when it is broken. For the
    -- constructs whose two layouts differ by more than where the breaks
    -- fall.
    --
    -- Both fields are lazy, and that is not an oversight. The engine walks
    -- one of them and never looks at the other, so the branch not taken
    -- should cost nothing. Were they strict, building a variant would build
    -- both layouts of everything inside it; a construct nested @n@ deep
    -- would be built @2^n@ times.
    DVariant Doc Doc
  | -- | A referent identifies an element which provides the reference
    -- indentation level for relative indentation encoded by 'DIndented'.
    DReferent !(Maybe Span) !Doc
  | -- | Print the left 'Doc', then the right one indented by so many steps
    -- relative to the first referent found in the left 'Doc'. Steps entered
    -- on one line with no line begun between them count once: the same
    -- principle as with consecutive newlines and spaces.
    DIndented !Int !Doc !Doc
  | -- | Print the 'Doc' with its lines so many columns right of the column
    -- it begins at. This interrupts collapsing of consecutive indentation
    -- steps.
    DAligned !Int !Doc
  | -- | Start the enclosed document's lines at the margin if they come out
    -- right above a preprocessor directive.
    DCppMarginNote !Doc
  | -- | Record that the enclosed document was produced from the given
    -- region of the input.
    --
    -- This carries no layout meaning and the engine ignores it. Keeping
    -- provenance separate from grouping is deliberate: the two coincide
    -- often, but a construct can need one without the other.
    DLocated !Span !Doc
  | -- | Fence prevents comments inside from floating out and attaching to
    -- elements they are not supposed to attach to.
    DFence !Span !Doc
  | -- | A separator between two parts, such as a comma: its current side,
    -- how it is written leading the part after it, and how it is written
    -- trailing the part before it. The engine prints the form for the side
    -- identified by the first argument; the other form is for the merge,
    -- which may move it and switch sides.
    DSeparator !SeparatorSide !Doc !Doc
  | -- | A bracket, which of its pair it is, and where it was written.
    DBracket !BracketSide !(Maybe Span) !Doc
  | -- | The boundary between two declarations, which leaves an empty line
    -- where it keeps them apart and a line has just ended.
    DDeclDelimiter !DeclDelimiterStyle
  | -- | A comment, put among the lines around it as its placement says, and
    -- where it was written.
    DComment !CommentPlacement !Span !Doc
  | -- | A choice the preprocessor makes: the conditionals of the input it
    -- was printed from, each alternative with the directive above it, and
    -- the alternative under @#else@.
    DCppChoice ![Conditional] ![(Text, Doc)] !Doc
  | -- | A preprocessor line that is not a conditional, reproduced, and the
    -- region of the input it was written in. The span is included so that
    -- two directives can be told apart.
    DCppDirective !Span !Text
  | -- | Print nothing, marking where a module's declarations begin.
    DDeclarationsStart
  deriving (Eq, Show)

instance Semigroup Doc where
  DEmpty <> b = b
  a <> DEmpty = a
  a <> b = DCat a b

instance Monoid Doc where
  mempty = DEmpty

-- | Where the line after a 'DVerbatimBreak' begins.
data LineStart
  = -- | At the indentation in force, as any other break would.
    AtIndent
  | -- | At column zero, whatever the indentation.
    AtMargin
  deriving (Eq, Show)

-- | What to do with the whitespace a finished line ends in.
data TrailingWhitespace
  = -- | Trim it.
    TrimWhitespace
  | -- | Keep it.
    KeepWhitespace
  deriving (Eq, Show)

-- | Whether a group is laid out on one line or across several.
data Layout
  = -- | On one line, every break printed as a space or as nothing.
    Flat
  | -- | Across lines, every break printed as a line break.
    Broken
  | -- | Flat where it fits within the column limit, broken where it does
    -- not.
    Frangible
  deriving (Eq, Show)

-- | Which side of the part it goes with a 'DSeparator' is written on.
data SeparatorSide
  = -- | Before it: the separator leads the part after it.
    LeadingSeparator
  | -- | After it: the separator trails the part before it.
    TrailingSeparator
  deriving (Eq, Show)

-- | Which of its pair a 'DBracket' is.
data BracketSide
  = -- | The one that opens what the pair holds.
    OpeningBracket
  | -- | The one that closes it.
    ClosingBracket
  deriving (Eq, Show)

-- | Two texts printed next to each other that would lex as one, which a
-- 'DSpaceGuardAgainst' between them keeps apart.
data Clash
  = -- | A text ending in @(@ and one beginning with @#@, which read as the
    -- opening of an unboxed tuple.
    UnboxedOpening
  | -- | The operator @#@ and a text beginning with @)@, which read as the
    -- closing of an unboxed tuple.
    UnboxedClosing
  | -- | A text ending in a symbol and one beginning with a symbol, which
    -- read as one operator; a comment between them is held off both.
    OneOperator
  | -- | A ticked bracket's @[@ or @(@ and a text beginning with a tick,
    -- which read as a character literal.
    CharacterLiteral
  | -- | A tick and a text whose second character is a tick, which read as
    -- a character literal; a comment between them is held off both.
    Tick
  deriving (Eq, Show)

-- | What a boundary between two declarations does.
data DeclDelimiterStyle
  = -- | Keeps them together, with no empty line between them, and holds
    -- the declarations on either side on their lines: every 'Frangible'
    -- group in them stays flat.
    DeclJoined
  | -- | Keeps them together, with no empty line between them, holding
    -- neither.
    DeclAdjacent
  | -- | Keeps them apart, with an empty line between them.
    DeclSeparate
  deriving (Eq, Show)

-- | How a comment is printed among the lines of the code around it.
data CommentPlacement
  = -- | Spliced into its line, with code able to follow it there.
    InPlace
  | -- | After what comes before it on its line, closing the line.
    EndsTheLine
  | -- | Held back to the end of whatever line of output it lands on,
    -- however much of that line is still to be written.
    HeldBack !Spill
  | -- | On lines of its own, under an empty line where told to, but on the
    -- line of an opener it follows, with nothing held back for that line.
    OnItsOwnLines !Bool
  deriving (Eq, Show)

-- | Where text held back for the end of a line goes when something was held
-- back for it first.
data Spill
  = -- | On a line of its own, at the indentation of the line it was held
    -- back for.
    SpillAtIndentation
  | -- | On a line of its own, lined up with what was held back before it.
    SpillUnderPrevious
  | -- | On a line of its own at the margin, leaving what is held back after
    -- it to line up as if it were not there.
    SpillAtMargin
  deriving (Eq, Show)

-- | A conditional as its author wrote it.
data Conditional = Conditional
  { -- | The lines of its directives, the @#if@ first and the @#endif@ last.
    conditionalLines :: [Int],
    -- | What follows the hash of its @#if@ and of each @#elif@.
    conditionalGuards :: [Text],
    -- | What follows the keyword of its @#else@.
    conditionalElse :: Text,
    -- | What follows the keyword of its @#endif@.
    conditionalEndif :: Text
  }
  deriving (Eq, Ord, Show)

-- | The lines of a conditional's @#if@ and @#endif@.
conditionalRange :: Conditional -> Maybe (Int, Int)
conditionalRange c =
  (,) <$> listToMaybe ls <*> fmap snd (unsnoc ls)
  where
    ls = conditionalLines c

-- | Does this document put nothing at all on the page?
printsNothing :: Doc -> Bool
printsNothing = \case
  DEmpty -> True
  DDeclarationsStart -> True
  DCat a b -> printsNothing a && printsNothing b
  DIndented _ a b -> printsNothing a && printsNothing b
  DVariant flatD brokenD -> printsNothing flatD && printsNothing brokenD
  DDeclDelimiter style -> style /= DeclSeparate
  d -> maybe False (printsNothing . snd) (unwrap d)

-- | Is this document nothing but pointers to parts printed elsewhere?
namesOnly :: Doc -> Bool
namesOnly = \case
  DEmpty -> True
  DReferent _ DEmpty -> True
  DCat a b -> namesOnly a && namesOnly b
  _ -> False

-- | The name of the first referent a document holds, if it holds one.
referentIn :: Doc -> Maybe (Maybe Span)
referentIn = \case
  DReferent k _ -> Just k
  DCat a b -> referentIn a <|> referentIn b
  DIndented _ a b -> referentIn a <|> referentIn b
  DVariant flatD brokenD -> referentIn flatD <|> referentIn brokenD
  DCppChoice _ bs e -> asum (fmap (referentIn . snd) bs) <|> referentIn e
  d -> referentIn . snd =<< unwrap d

-- | The names of the referents a document holds side by side.
referentsIn :: Doc -> [Maybe Span]
referentsIn = \case
  DReferent k _ -> [k]
  DCat a b -> referentsIn a <> referentsIn b
  _ -> []

-- | A node holding exactly one document, less the document.
data Wrapper
  = WLocated !Span
  | WFence !Span
  | -- | A 'DSeparator' less the form for its side, holding the other.
    WSeparator !SeparatorSide !Doc
  | WBracket !BracketSide !(Maybe Span)
  | WComment !CommentPlacement !Span
  | WReferent !(Maybe Span)
  | WIndented !Int !Doc
  | WAligned !Int
  | WCppMarginNote
  | WGroup !Layout
  deriving (Eq, Show)

-- | A document as the wrapper it is and the document it holds.
unwrap :: Doc -> Maybe (Wrapper, Doc)
unwrap = \case
  DLocated s d -> Just (WLocated s, d)
  DFence s d -> Just (WFence s, d)
  DSeparator LeadingSeparator l t -> Just (WSeparator LeadingSeparator t, l)
  DSeparator TrailingSeparator l t -> Just (WSeparator TrailingSeparator l, t)
  DBracket b s d -> Just (WBracket b s, d)
  DComment s c d -> Just (WComment s c, d)
  DReferent k d -> Just (WReferent k, d)
  DIndented n a d | namesOnly a -> Just (WIndented n a, d)
  DAligned n d -> Just (WAligned n, d)
  DCppMarginNote d -> Just (WCppMarginNote, d)
  DGroup l d -> Just (WGroup l, d)
  _ -> Nothing
{-# INLINE unwrap #-}

-- | Put a document in a wrapper.
wrap ::
  -- | The wrapper.
  Wrapper ->
  -- | The document to put in it.
  Doc ->
  Doc
wrap = \case
  WLocated s -> DLocated s
  WFence s -> DFence s
  WSeparator LeadingSeparator t -> \l -> DSeparator LeadingSeparator l t
  WSeparator TrailingSeparator l -> DSeparator TrailingSeparator l
  WBracket b s -> DBracket b s
  WComment s c -> DComment s c
  WReferent k -> DReferent k
  WIndented n a -> DIndented n a
  WAligned n -> DAligned n
  WCppMarginNote -> DCppMarginNote
  WGroup l -> DGroup l

-- | The layout inside a wrapper laid out like this.
layoutInside ::
  -- | The layout of the group the wrapper is printed in.
  Layout ->
  -- | The wrapper.
  Wrapper ->
  Layout
layoutInside layout = \case
  WGroup l -> l
  _ -> layout

----------------------------------------------------------------------------
-- Rendering

-- | Columns per indentation step.
step :: Settings -> Int
step = indentationColumns . settingsIndentation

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

-- | What the engine carries while walking a document.
data Env = Env
  { -- | The column a new line starts at.
    envIndent :: !Int,
    -- | The indentation without the steps of the innermost 'DIndented'.
    envBase :: !Int,
    -- | The line, counted by 'outBegun', the innermost 'DIndented' was
    -- entered on, unless a 'DAligned' was entered inside it.
    envWithin :: !Int,
    -- | The layout of the innermost group as it settled, 'Frangible' where
    -- a frangible group settled flat.
    envLayout :: !Layout,
    -- | Whether what is written now is a note, which goes to the margin
    -- right above a preprocessor directive.
    envNote :: !Bool,
    -- | Whether a group laid out flat holds what is written now, with no
    -- broken group in between, which keeps every 'Frangible' group in it
    -- flat.
    envHeldFlat :: !Bool,
    -- | Whether what is written now is in an item of a run that runs into
    -- a neighbour, which keeps every 'Frangible' group in it flat.
    envHolding :: !Bool,
    -- | What the document is printed with.
    envSettings :: !Settings
  }

-- | Output built so far.
--
-- Lines are finished one at a time and never revisited while the document
-- is walked, but for the empty lines a directive drops right above itself.
-- Whatever about a line depends on the lines around it is settled only
-- once they are all there, in 'finish'.
data Out = Out
  { -- | Completed lines, most recent first.
    outLines :: [Line],
    -- | The line being built, but for its body, which is put together from
    -- 'outCurrent' and 'outHeldBack' once it is finished.
    outLine :: !Line,
    -- | What has been written to the line being built after its
    -- indentation, most recent first.
    outCurrent :: [Text],
    -- | Column the current line has reached.
    outColumn :: !Int,
    -- | Fragments held back until the line ends, in the order they were
    -- given. The first goes at the end of the line; any after it get lines
    -- of their own under it.
    outHeldBack :: ![(Spill, Text)],
    -- | The first remark held back for the line, and the column the line
    -- had reached when it was.
    outRemark :: !(Maybe (Span, Int)),
    -- | The remarks held back for a line that another comment was written
    -- on after code, which end their lines where they stand when the
    -- document is printed again.
    outCrowded :: ![Span],
    -- | What the line being built ends with, so far as what is written
    -- next depends on it.
    outEnding :: !Ending,
    -- | What the line being built ends with, so far as a space asked for
    -- next depends on it.
    outEdge :: !Edge,
    -- | The base of each referent written so far, by its region: its
    -- indentation without the steps entered on the line it begins on,
    -- which steps from it count from.
    outReferents :: !(HashMap (Maybe Span) Int),
    -- | The referents being written that no text was written in yet, each
    -- with the line, counted by 'outBegun', it was entered on, if that had
    -- begun, and the indentation it was entered at.
    outUnwritten :: [(Maybe Span, Int, Int)],
    -- | The referents left with no text written in them, which a later part
    -- of theirs places again.
    outVacant :: [Maybe Span],
    -- | How many lines were begun.
    outBegun :: !Int,
    -- | The region of the comment written last, which a comment of the
    -- same region carries on, as the merge cuts one into lines.
    outComment :: !(Maybe Span)
  }

-- | What the line being built ends with, so far as what is written next
-- depends on it.
data Ending
  = -- | Whatever was written to it last, or nothing yet.
    Written
  | -- | An opener, spaces aside: an opening bracket, or a leading separator
    -- that keeps what it leads on its line.
    Opened
  deriving (Eq)

-- | A line, and what the engine knew about it as it wrote it.
data Line = Line
  { -- | The indentation it was started at.
    lineIndent :: !Int,
    -- | What it holds after its indentation.
    lineBody :: !Text,
    -- | Whether what it reproduces started it at the margin, whatever the
    -- indentation, and so keeps it there.
    linePinned :: !Bool,
    -- | Whether a note is all it holds.
    lineNote :: !Bool,
    -- | Whether it is a preprocessor directive.
    lineDirective :: !Bool,
    -- | Where in its body a line comment held back for its end begins, where
    -- one was and nothing went under it.
    lineRemark :: !(Maybe Int),
    -- | Whether a Haddock written as @--@ lines runs to its end, so that
    -- the lexer reads a line under it that 'continuesHaddock' as more of it.
    lineHaddock :: !Bool,
    -- | Whether a comment that 'plainLineComment' ends it, other than a
    -- remark held back for its end.
    lineComment :: !Bool
  }

-- | A line with nothing on it and nothing known about it.
newLine :: Line
newLine =
  Line
    { lineIndent = 0,
      lineBody = "",
      linePinned = False,
      lineNote = False,
      lineDirective = False,
      lineRemark = Nothing,
      lineHaddock = False,
      lineComment = False
    }

-- | A line as it is printed.
lineText :: Line -> Text
lineText l
  | T.null (lineBody l) = ""
  | otherwise = T.replicate (lineIndent l) " " <> lineBody l

-- | Output with nothing in it.
emptyOut :: Out
emptyOut =
  Out
    { outLines = [],
      outLine = newLine,
      outCurrent = [],
      outColumn = 0,
      outHeldBack = [],
      outRemark = Nothing,
      outCrowded = [],
      outEnding = Written,
      outEdge = Bare,
      outReferents = HashMap.empty,
      outUnwritten = [],
      outVacant = [],
      outBegun = 0,
      outComment = Nothing
    }

-- | Turn a document into text.
printDoc ::
  -- | What to print it with.
  Settings ->
  -- | The document.
  Doc ->
  Text
printDoc settings = finish . settled
  where
    settled doc = case outCrowded out of
      [] -> out
      crowded -> settled (endingTheirLines crowded doc)
      where
        out = go env doc emptyOut
    env =
      Env
        { envIndent = 0,
          envBase = 0,
          envWithin = -1,
          envLayout = Broken,
          envNote = False,
          envHeldFlat = False,
          envHolding = False,
          envSettings = settings
        }

-- | Does a gap among the things a document concatenates leave no empty
-- line, holding the items of a run on either side of it?
runsInto :: Doc -> Bool
runsInto = \case
  DCat a b -> runsInto a || runsInto b
  DDeclDelimiter style -> style == DeclJoined
  _ -> False

-- | For each of the things a run concatenates, whether the nearest gap
-- above it, on its side of where the declarations begin, leaves no empty
-- line.
gluedAbove :: [Doc] -> [Bool]
gluedAbove = scanl nearest False
  where
    nearest glued = \case
      DDeclDelimiter style -> style == DeclJoined
      DDeclarationsStart -> False
      _ -> glued

-- | The things a document concatenates.
concatenated :: Doc -> [Doc]
concatenated = \case
  DCat a b -> concatenated a <> concatenated b
  DEmpty -> []
  d -> [d]

-- | Walk a document, accumulating output.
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
  DText t
    | T.null t -> id
    | otherwise ->
        placed
          . putText (envIndent env) t
          . noting (envNote env)
          . apartFromComment t
  DSpace -> putSpace
  DSpaceGuardAgainst clash -> \out ->
    out{outEdge = guarding clash (outEdge out)}
  DBreak -> case envLayout env of
    Broken -> endLine
    _ -> putSpace
  DBreak' -> case envLayout env of
    Broken -> endLine
    _ -> id
  DNewline -> endLine
  DVerbatimBreak lineStart trailing ->
    verbatimBreakLine (envNote env) lineStart trailing . crowding True
  d@(DCat a b)
    | runsInto d -> \out ->
        foldl
          (\o (held, x) -> go env{envHolding = envHolding env || held} x o)
          out
          (zip (zipWith (||) (gluedAbove xs) below) xs)
    | otherwise -> along b . along a
    where
      xs = concatenated d
      below = drop 1 (reverse (gluedAbove (reverse xs)))
      along = \case
        DCat x y -> along y . along x
        x -> go env x
  DReferent k d -> \out ->
    let naming = isJust k || printsNothing d
        recorded =
          HashMap.member k (outReferents out) && k `notElem` outVacant out
     in if naming && recorded
          then go env d out
          else
            unplaced k $
              go
                env
                d
                out
                  { outReferents =
                      HashMap.insert k (baseAt env out) (outReferents out),
                    outUnwritten =
                      (k, current out, envIndent env) : outUnwritten out,
                    outVacant = filter (/= k) (outVacant out)
                  }
  DIndented n a d -> \out ->
    let names = referentsIn a
        pointer = namesOnly a && not (null names)
        printed = if pointer then out else go env (unnamed a) out
        base
          | pointer =
              fromMaybe (error "Tilia: dangling pointer") . asum $
                fmap (`HashMap.lookup` outReferents out) names
          | otherwise = baseAt env out
        aliased = case names of
          _ : _ : _ ->
            printed
              { outReferents =
                  foldr (`HashMap.insert` base) (outReferents printed) names
              }
          _ -> printed
        column = nestedBy (step (envSettings env)) n base
     in go
          env{envIndent = column, envBase = base, envWithin = current printed}
          d
          aliased
  DAligned n d -> \out ->
    let spaced = if spacedFirst env out d then putSpace out else out
        column = columnAt env spaced + n
     in go env{envIndent = column, envBase = column, envWithin = -1} d spaced
  DCppMarginNote d -> \out ->
    go env{envNote = not (hasContent out)} d out
  DGroup l d -> \out ->
    let settled = case l of
          Frangible
            | not (envHeldFlat env),
              not (envHolding env),
              isJust
                ( fracture
                    (settingsColumnLimit (envSettings env))
                    (columnAt env out)
                    (outEdge out)
                    d
                ) ->
                Broken
          _ | l /= Broken, opensUp d -> Broken
          _ -> l
     in go env{envLayout = settled, envHeldFlat = settled /= Broken} d out
  DVariant flatD brokenD -> case envLayout env of
    Broken -> go env brokenD
    _ -> go env flatD
  DLocated _ d -> go env d
  DFence _ d -> go env d
  DDeclDelimiter DeclSeparate -> emptyLine
  DDeclDelimiter _ -> id
  DSeparator LeadingSeparator l@(DCat _ DSpace) _ -> opened . go env l
  DSeparator LeadingSeparator l _ -> go env l
  DSeparator TrailingSeparator _ t -> go env t
  DBracket OpeningBracket _ d -> opened . go env d
  DBracket ClosingBracket _ d -> go env d
  DComment placement c d ->
    (\out -> out{outComment = Just c}) . case placement of
      InPlace -> go env d . crowding False
      EndsTheLine ->
        endLine
          . go env d
          . putSpace
          . crowding True
          . endedByComment c d
          . apartFromHaddock c d
      HeldBack spill -> \out ->
        let begun = apartFromHaddock c d out
            held =
              foldl
                ( \o (s, t) ->
                    placed (putHeldBack (envIndent env) s t (noting False o))
                )
                ( crowding False $
                    if hasContent begun then begun else endedByComment c d begun
                )
                (heldBackLines spill d)
         in if isNothing (outRemark out) && not (null (outHeldBack held))
              then held{outRemark = Just (c, outColumn out)}
              else held
      OnItsOwnLines gap -> \out ->
        let begun
              | outEnding out == Opened && null (outHeldBack out) = putSpace out
              | gap = emptyLine (endLine out)
              | otherwise = endLine out
         in endLine
              (go env d (endedByComment c d (apartFromHaddock c d begun)))
  DCppChoice cs branches fallback -> \out ->
    let afterElse = foldMap conditionalElse (listToMaybe cs)
        afterEndif = foldMap conditionalEndif (listToMaybe cs)
        guards = maybe (fmap fst branches) conditionalGuards (listToMaybe cs)
        alternative d o =
          let o' =
                go
                  env{envHeldFlat = False}
                  ( case envLayout env of
                      Frangible -> DGroup Frangible d
                      _ -> d
                  )
                  o
                    { outReferents = outReferents out,
                      outUnwritten = outUnwritten out,
                      outVacant = outVacant out
                    }
              placedIn x =
                HashMap.differenceWith
                  (\new old -> if new == old then Nothing else Just new)
                  (outReferents x)
                  (outReferents out)
           in o'
                { outReferents =
                    HashMap.unions [placedIn o, placedIn o', outReferents out],
                  outUnwritten =
                    filter (`elem` outUnwritten o') (outUnwritten o),
                  outVacant = filter (`elem` outVacant o') (outVacant o)
                }
        steps =
          [ [directive ends ("#" <> guard'), alternative taken]
          | (ends, guard', (_, taken)) <-
              zip3 (False : repeat True) guards branches
          ]
            <> [ [ directive True ("#else" <> afterElse),
                   alternative fallback
                 ]
               | not (printsNothing fallback && T.null afterElse)
               ]
            <> [[directive True ("#endif" <> afterEndif)]]
     in foldr (flip (.)) id (concat steps) out
  DCppDirective _ t -> directive False ("#" <> t)
  DDeclarationsStart -> id

-- | Leave an empty line where a comment is about to begin a line right
-- under the end of a Haddock written as @--@ lines, which the lexer would
-- read it as more of.
apartFromHaddock ::
  -- | Where the comment was written.
  Span ->
  -- | The comment.
  Doc ->
  -- | The output so far.
  Out ->
  Out
apartFromHaddock c d out
  | not (hasContent out),
    outComment out /= Just c,
    l : _ <- outLines out,
    lineHaddock l,
    maybe False continuesHaddock (firstText d) =
      completing TrimWhitespace out
  | otherwise = out

-- | Note that a comment that 'plainLineComment' ends the line being built,
-- where nothing but an opener is on it yet.
endedByComment ::
  -- | Where the comment was written.
  Span ->
  -- | The comment.
  Doc ->
  -- | The output so far.
  Out ->
  Out
endedByComment c d out
  | not (hasContent out) || outEnding out == Opened,
    outComment out /= Just c,
    maybe False plainLineComment (firstText d) =
      out{outLine = (outLine out){lineComment = True}}
  | otherwise = out

-- | Does this text begin a comment written as @--@ lines, other than a
-- divider or a Haddock, which a Haddock under it is kept apart from?
plainLineComment :: Text -> Bool
plainLineComment t =
  "--" `T.isPrefixOf` t && not (isDivider t) && not (opensHaddock t)

-- | Leave an empty line where a Haddock is about to begin a line right
-- under one that a comment ends.
apartFromComment ::
  -- | The text about to be written.
  Text ->
  -- | The output so far.
  Out ->
  Out
apartFromComment t out
  | not (hasContent out),
    l : _ <- outLines out,
    lineComment l,
    opensHaddock t =
      completing TrimWhitespace out
  | otherwise = out

-- | The first text a document prints, if it prints any.
firstText :: Doc -> Maybe Text
firstText = \case
  DText t | not (T.null t) -> Just t
  DCat a b -> firstText a <|> firstText b
  d -> firstText . snd =<< unwrap d

-- | Where a step from a part entered here counts from: 'envBase' on the
-- line the innermost relation was entered on, the indentation elsewhere.
baseAt ::
  -- | What is in force.
  Env ->
  -- | The output so far.
  Out ->
  Int
baseAt env out
  | started out, outBegun out == envWithin env = envBase env
  | otherwise = envIndent env

-- | A part with the mark that makes it a referent taken off it.
unnamed :: Doc -> Doc
unnamed = \case
  DReferent _ d -> d
  d -> d

-- | Leave the referent with this region begun where it was entered if
-- nothing was written in it, until a later part of it is.
unplaced ::
  -- | The region.
  Maybe Span ->
  -- | The output so far.
  Out ->
  Out
unplaced k out
  | any (\(k', _, _) -> k' == k) (outUnwritten out) =
      out
        { outUnwritten = filter (\(k', _, _) -> k' /= k) (outUnwritten out),
          outVacant = k : outVacant out
        }
  | otherwise = out

-- | Note that text was written in each referent being written, the base
-- of one that begins a later line than it was entered on becoming the
-- indentation it was entered at.
placed :: Out -> Out
placed out = case outUnwritten out of
  [] -> out
  ks ->
    out
      { outReferents = foldr place (outReferents out) ks,
        outUnwritten = []
      }
  where
    place (k, entered, indent)
      | entered == outBegun out = id
      | otherwise = HashMap.adjust (const indent) k

-- | The column what is written next begins at.
columnAt ::
  -- | What is in force.
  Env ->
  -- | The output so far.
  Out ->
  Int
columnAt env out
  | started out = outColumn out
  | otherwise = envIndent env

-- | The line being written, counted by 'outBegun', if it has begun.
current :: Out -> Int
current out = if started out then outBegun out else -1

-- | Where the first line of a frangible document laid out broken stops, if
-- it breaks from this column: if it runs past the column limit flat and
-- stops sooner broken.
fracture ::
  -- | The column limit.
  Int ->
  -- | The column it starts at.
  Int ->
  -- | What the line ends with where it starts.
  Edge ->
  -- | The document.
  Doc ->
  Maybe (Int, Edge, Bool)
fracture limit column edge d
  | flat limit > limit, end <= limit || flat end > end = Just broken
  | otherwise = Nothing
  where
    flat bound =
      let (c, _, _) =
            columnReached limit bound column edge [(Flat, True, d)]
       in c
    broken@(end, _, _) =
      columnReached limit maxBound column edge [(Broken, False, d)]

-- | The column a line reaches, or the first one past the bound, what it
-- ends with there, and whether the line ends there rather than what is laid
-- out on it.
columnReached ::
  -- | The column limit.
  Int ->
  -- | The column past which it stops.
  Int ->
  -- | The column it starts at.
  Int ->
  -- | What the line ends with where it starts.
  Edge ->
  -- | What is left to lay out, each with the layout in force and whether a
  -- flat group around it holds it, even past a broken one.
  [(Layout, Bool, Doc)] ->
  (Int, Edge, Bool)
columnReached limit bound = walk
  where
    walk column edge items
      | column > bound = (column, edge, True)
      | otherwise = case items of
          [] -> (column, edge, False)
          (layout, held, x) : rest -> item column edge layout held x rest
    item column edge layout held x rest = case x of
      DText t
        | T.null t -> walk column edge rest
        | otherwise ->
            let spaced = if spacedBefore edge t then 1 else 0
             in walk (column + spaced + T.length t) (afterText t) rest
      DSpace -> space column edge rest
      DSpaceGuardAgainst clash -> walk column (guarding clash edge) rest
      DBreak -> case layout of
        Broken -> (column, edge, True)
        _ -> space column edge rest
      DBreak' -> case layout of
        Broken -> (column, edge, True)
        _ -> walk column edge rest
      DCat a b -> item column edge layout held a ((layout, held, b) : rest)
      DIndented _ a b ->
        item column edge layout held a ((layout, held, b) : rest)
      DGroup Frangible y
        | not held -> case fracture limit column edge y of
            Just (c, s, True) -> (c, s, True)
            Just (c, s, False) -> walk c s rest
            Nothing
              | opensUp y -> item column edge Broken held y rest
              | otherwise -> item column edge Flat True y rest
      DGroup l y
        | l /= Broken,
          opensUp y ->
            item column edge Broken held y rest
      DGroup l y ->
        let settled = if l == Broken then Broken else Flat
         in item column edge settled (held || settled == Flat) y rest
      DVariant flatD brokenD -> case layout of
        Broken -> item column edge layout held brokenD rest
        _ -> item column edge layout held flatD rest
      DNewline -> (column, edge, True)
      DDeclDelimiter _ -> walk column edge rest
      DComment placement _ y -> case placement of
        InPlace -> item column edge layout held y rest
        EndsTheLine ->
          space
            column
            edge
            ((layout, held, y) : (layout, held, DNewline) : rest)
        HeldBack _ -> walk column edge rest
        OnItsOwnLines _ -> (column, edge, True)
      DVerbatimBreak{} -> (column, edge, True)
      DCppChoice{} -> (column, edge, True)
      DCppDirective{} -> (column, edge, True)
      DEmpty -> walk column edge rest
      DDeclarationsStart -> walk column edge rest
      _
        | Just (_, y) <- unwrap x -> item column edge layout held y rest
        | otherwise -> (column, edge, True)
    space column edge rest = case edge of
      After{} -> walk (column + 1) Bare rest
      Bare -> walk column Bare rest

-- | Does the first text a document prints here take a space guarded
-- against a clash before it?
spacedFirst ::
  -- | What is in force.
  Env ->
  -- | The output so far.
  Out ->
  -- | The document.
  Doc ->
  Bool
spacedFirst env out d = case outEdge out of
  edge@(After _ (_ : _)) ->
    case columnReached limit column column edge [(layout, held, d)] of
      (reached, After t [], _) -> reached > column + T.length t
      _ -> False
  _ -> False
  where
    limit = settingsColumnLimit (envSettings env)
    column = columnAt env out
    layout = envLayout env
    held = envHeldFlat env || envHolding env

-- | What a line ends with, so far as a space asked for next depends on
-- it.
data Edge
  = -- | Nothing, or a space, so that neither is printed.
    Bare
  | -- | A text, and the clashes guarded against since it.
    After !Text ![Clash]

-- | What a line ends with once a text is written to it.
afterText :: Text -> Edge
afterText t = case T.unsnoc t of
  Just (_, ' ') -> Bare
  _ -> After t []

-- | Does a text written where a line ends like this take a space before it?
spacedBefore ::
  -- | What the line ends with.
  Edge ->
  -- | The text.
  Text ->
  Bool
spacedBefore Bare _ = False
spacedBefore (After before cs) after = any clash cs
  where
    commented = "-}" `T.isSuffixOf` before || "{-" `T.isPrefixOf` after
    clash = \case
      UnboxedOpening -> "(" `T.isSuffixOf` before && "#" `T.isPrefixOf` after
      UnboxedClosing -> before == "#" && ")" `T.isPrefixOf` after
      OneOperator ->
        commented
          || maybe False (is_symbol . snd) (T.unsnoc before)
            && maybe False (is_symbol . fst) (T.uncons after)
      CharacterLiteral ->
        any (`T.isSuffixOf` before) ["[", "("] && "'" `T.isPrefixOf` after
      Tick -> commented || before == "'" && T.take 1 (T.drop 1 after) == "'"

-- | What a line ends with once a space is guarded against a clash on it.
guarding :: Clash -> Edge -> Edge
guarding clash = \case
  After t cs -> After t (clash : cs)
  Bare -> Bare

-- | Record whether the line holds nothing but a note, given whether what is
-- about to be written to it is one.
noting ::
  -- | Is what is about to be written a note?
  Bool ->
  -- | The output so far.
  Out ->
  Out
noting note out
  | note' == lineNote l = out
  | otherwise = out{outLine = l{lineNote = note'}}
  where
    l = outLine out
    note' = note && (not (started out) || lineNote l)

-- | Put a directive at the margin, on a line of its own, with no empty line
-- above one that ends a branch but the one cpp joins to a line ending in a
-- backslash.
directive ::
  -- | Does it end a branch?
  Bool ->
  -- | The directive.
  Text ->
  -- | The output so far.
  Out ->
  Out
directive ends t =
  endLine . typed . putText 0 t . (if ends then unspaced else id) . endLine
  where
    typed out =
      out{outLine = (outLine out){lineNote = False, lineDirective = True}}
    unspaced out = out{outLines = unspacedLines (outLines out)}
    unspacedLines ls = case span (T.null . lineBody) ls of
      (blank : _, l : rest) | endsInBackslash (lineBody l) -> blank : l : rest
      (_, rest) -> rest

-- | Append a fragment, starting the line at the indentation if this is the
-- first thing on it, and noting a Haddock it opens that 'opensLineHaddock'.
putText ::
  -- | The indentation in force.
  Int ->
  -- | The fragment.
  Text ->
  -- | The output so far.
  Out ->
  Out
putText indent t out0
  | T.null t = out0
  | spacedBefore (outEdge out0) t = putText indent t (putSpace out0)
  | started out =
      out
        { outCurrent = t : outCurrent out,
          outColumn = outColumn out + T.length t
        }
  | otherwise =
      out
        { outCurrent = [t],
          outColumn = indent + T.length t,
          outLine = (outLine out){lineIndent = indent}
        }
  where
    written = out0{outEnding = Written, outEdge = afterText t}
    out
      | opensLineHaddock t =
          written{outLine = (outLine out0){lineHaddock = True}}
      | otherwise = written

-- | Hold a fragment back until the line ends.
putHeldBack ::
  -- | The indentation in force.
  Int ->
  -- | Where it goes if it spills under the line.
  Spill ->
  -- | The fragment.
  Text ->
  -- | The output so far.
  Out ->
  Out
putHeldBack indent spill t out
  | started out || not (null (outHeldBack out)) =
      out{outHeldBack = outHeldBack out <> [(spill, t)], outEnding = Written}
  | otherwise = endLine (putText indent t out)

-- | Append a space, unless the line has not started or already ends in one.
putSpace :: Out -> Out
putSpace out = case outEdge out of
  Bare -> out
  After{} ->
    out
      { outCurrent = " " : outCurrent out,
        outColumn = outColumn out + 1,
        outEdge = Bare
      }

-- | End the current line if anything is on it, and do nothing otherwise.
endLine :: Out -> Out
endLine out
  | hasContent out = completing TrimWhitespace out
  | otherwise = out

-- | Leave an empty line where a line has just ended, unless that would
-- repeat an empty line, and do nothing on a line with something on it.
emptyLine :: Out -> Out
emptyLine out
  | hasContent out || repeatsBlank out = out
  | otherwise = completing TrimWhitespace out

-- | Begin a new line, leaving the one being built unfinished.
fresh :: Out -> Out
fresh out =
  out
    { outBegun = outBegun out + 1,
      outLine = newLine,
      outCurrent = [],
      outColumn = 0,
      outHeldBack = [],
      outRemark = Nothing,
      outEnding = Written,
      outEdge = Bare
    }

-- | Finish the current line, with the held-back fragments that spill under
-- it, and begin a new one.
completing ::
  -- | What to do with whitespace the lines end in.
  TrailingWhitespace ->
  -- | The output so far.
  Out ->
  Out
completing trailing out =
  fresh out{outLines = reverse (finished : spilledLines) <> outLines out}
  where
    finished =
      (outLine out)
        { lineBody = body,
          lineRemark = remark,
          lineHaddock = lineHaddock (outLine out) || carriedOn
        }
    carriedOn = case outLines out of
      l : _ -> lineHaddock l && continuesHaddock body
      [] -> False
    body
      | T.null written = heldBack
      | T.null heldBack = written
      | otherwise = written <> " " <> heldBack
    written =
      adjustTrailingWhitespace trailing (T.concat (reverse (outCurrent out)))
    heldBack =
      maybe
        ""
        (adjustTrailingWhitespace trailing . snd)
        (listToMaybe (outHeldBack out))
    heldAt = T.length body - T.length heldBack
    remark
      | [_] <- outHeldBack out,
        heldAt > 0,
        "--" `T.isPrefixOf` heldBack =
          Just heldAt
      | otherwise = Nothing
    spilled = drop 1 (outHeldBack out)
    spilledLines = zipWith below columns spilled
    columns =
      drop 1 (scanl columnFor (lineIndent finished + heldAt) (fmap fst spilled))
    below column (spill, t) =
      newLine
        { lineIndent = if spill == SpillAtMargin then 0 else column,
          lineBody = adjustTrailingWhitespace trailing t,
          lineComment = spill /= SpillUnderPrevious && plainLineComment t
        }
    columnFor previous = \case
      SpillAtIndentation -> lineIndent finished + commaLed body
      SpillUnderPrevious -> previous
      SpillAtMargin -> previous

-- | The width of the leading comma a line begins with, if it begins with
-- one, which what lines up with the line lines up past.
commaLed :: Text -> Int
commaLed body = if ", " `T.isPrefixOf` body then 2 else 0

-- | Finish the current line between two lines of reproduced text.
verbatimBreakLine ::
  -- | Whether the next line is part of a note.
  Bool ->
  -- | Where the next line begins.
  LineStart ->
  -- | What to do with the whitespace the line ends in.
  TrailingWhitespace ->
  -- | The output so far.
  Out ->
  Out
verbatimBreakLine note lineStart trailing out =
  (completing trailing out)
    { outLine = newLine{linePinned = lineStart == AtMargin, lineNote = note}
    }

-- | Would this empty line be the first line or a second empty one in a
-- row?
repeatsBlank :: Out -> Bool
repeatsBlank out = case outLines out of
  (l : _) -> T.null (lineBody l)
  [] -> True

-- | Has the current line begun, with something written to it or with what
-- it reproduces starting it at the margin?
started :: Out -> Bool
started out = not (null (outCurrent out)) || linePinned (outLine out)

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
      DText t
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
      DIndented _ x y -> after x y
      DVariant flatD _ -> go' b flatD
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

-- | Record the remark held back for the line as crowded where what comes
-- next would come before it: a comment after code written after it, or a
-- comment or a verbatim break that ends the line.
crowding ::
  -- | Does what comes next end the line?
  Bool ->
  -- | The output so far.
  Out ->
  Out
crowding ends out = case outRemark out of
  Just (r, column)
    | ends || outColumn out > column ->
        out{outCrowded = r : outCrowded out, outRemark = Nothing}
  _ -> out

-- | The document with each of these remarks ending its line where it
-- stands rather than held back to the end of it.
endingTheirLines ::
  -- | Where the remarks were written.
  [Span] ->
  -- | The document.
  Doc ->
  Doc
endingTheirLines crowded = go'
  where
    go' = \case
      DComment (HeldBack _) c d | c `elem` crowded -> DComment EndsTheLine c d
      DCat a b -> DCat (go' a) (go' b)
      DIndented n a b -> DIndented n (go' a) (go' b)
      DVariant a b -> DVariant (go' a) (go' b)
      DCppChoice cs bs e -> DCppChoice cs [(t, go' d) | (t, d) <- bs] (go' e)
      d
        | Just (w, x) <- unwrap d -> wrap w (go' x)
        | otherwise -> d

-- | Note that the line ends with an opener.
opened :: Out -> Out
opened out = out{outEnding = Opened}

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
      DText t -> \case
        (s, l) : ls -> (s, l <> t) : ls
        [] -> [(spill, t)]
      DVerbatimBreak AtMargin _ -> ((SpillAtMargin, "") :)
      DVerbatimBreak AtIndent _ -> ((spill, "") :)
      DCat a b -> collect b . collect a
      x -> maybe id (collect . snd) (unwrap x)

-- | Is there anything on the current line, written or held back?
hasContent :: Out -> Bool
hasContent out = started out || not (null (outHeldBack out))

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

-- | Assemble the final text: one trailing newline, no blank lines at the
-- end, and trailing whitespace only where a verbatim line keeps it.
finish :: Out -> Text
finish out =
  case dropWhile (T.null . lineBody) (outLines (endLine out)) of
    [] -> ""
    ls ->
      T.unlines . fmap lineText $
        remarksCarriedOn (notesToMargin (reverse ls))

-- | Put the lines of nothing but comments right under a line that ends
-- with a remark at the remark's column where they would begin right of it,
-- which is where a comment carrying the remark on goes and how they are
-- read again.
remarksCarriedOn :: [Line] -> [Line]
remarksCarriedOn = \case
  l : ls
    | Just at <- lineRemark l,
      not (linePinned l) ->
        let column = lineIndent l + at
            (under, rest) = span (rightOf column) ls
         in l
              : fmap (\c -> c{lineIndent = column}) under
                <> remarksCarriedOn rest
  l : ls -> l : remarksCarriedOn ls
  [] -> []
  where
    rightOf column c =
      not (linePinned c)
        && lineIndent c > column
        && maybe False plain (commentOpening (lineBody c))
        && isJust (commentDepthAfter 0 (lineBody c))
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

-- | Move every note right above a directive to the margin.
notesToMargin :: [Line] -> [Line]
notesToMargin = fst . foldr place ([], False)
  where
    place l (ls, above)
      | lineDirective l = (l : ls, True)
      | above, lineNote l = (l{lineIndent = 0} : ls, True)
      | otherwise = (l : ls, False)
