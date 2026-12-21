{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The document representation.
module Tilia.Doc.Internal
  ( Doc (..),
    TextClass (..),
    LineStart (..),
    TrailingWhitespace (..),
    Layout (..),
    Ptr (..),
    SeparatorSide (..),
    BracketSide (..),
    DeclDelimiterStyle (..),
    CommentPlacement (..),
    Spill (..),
    Conditional (..),
    conditionalRange,
    printsNothing,
    Wrapper (..),
    unwrap,
    wrap,
    layoutInside,
    mapChildren,
    spine,
  )
where

import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe)
import Data.Text (Text)

import Tilia.Span (Span)

-- | A description of what to print.
data Doc
  = -- | Print nothing.
    DEmpty
  | -- | Concatenation.
    DCat !Doc !Doc
  | -- | A literal fragment. Must not contain a line break, use 'DNewline'
    -- instead.
    DText !TextClass !Text
  | -- | A space. Repeats collapse, and one at the end of a line is dropped.
    DSpace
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
  | -- | Choose the second document where the two begin within the column
    -- limit and its first line, laid out where it stands, fits and the
    -- first's does not, and the first otherwise.
    --
    -- The fields are lazy for the reason a variant's are. What reads a
    -- document without laying it out reads the first.
    DPrefer Doc Doc
  | -- | A referent identifies an element which provides the reference
    -- indentation level for relative indentation encoded by 'DIndented'.
    DReferent !(Maybe Span) !Doc
  | -- | Print the 'Doc' indented by so many steps relative to the referent
    -- the pointer names. Steps entered on one line with no line begun
    -- between them count once: the same principle as with consecutive
    -- newlines and spaces.
    DIndented !Int !Ptr !Doc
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

-- | Different classes of 'DText'.
data TextClass
  = -- | Text with nothing special about it: a space laid out right before
    -- it stays, and text written after it is kept apart from it where the
    -- two would lex as one token.
    Plain
  | -- | Text that hugs what comes before it, a closing bracket or a
    -- separator, taking back a space laid out right before it.
    Hugging
  | -- | The opening bracket of a quotation, such as @[|@, which the lexer
    -- reads as one token whatever follows it, so that no space is needed
    -- after it to keep the next token apart.
    QuotationOpener
  deriving (Eq, Show)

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

-- | The names of the referents a relation measures from. The renderer gives
-- a relation one name, which is the normal case. However, the CPP merge may
-- need to join pointers from different configurations and this is why it is
-- 'NonEmpty' underneath.
newtype Ptr = Ptr (NonEmpty (Maybe Span))
  deriving (Eq, Show)

instance Semigroup Ptr where
  Ptr a <> Ptr b = Ptr (NE.nub (a <> b))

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
  DVariant flatD brokenD -> printsNothing flatD && printsNothing brokenD
  DPrefer a b -> printsNothing a && printsNothing b
  DDeclDelimiter style -> style /= DeclSeparate
  d -> maybe False (printsNothing . snd) (unwrap d)

-- | A node holding exactly one document, less the document.
data Wrapper
  = WLocated !Span
  | WFence !Span
  | -- | A 'DSeparator' less the form for its side, holding the other.
    WSeparator !SeparatorSide !Doc
  | WBracket !BracketSide !(Maybe Span)
  | WComment !CommentPlacement !Span
  | WReferent !(Maybe Span)
  | WIndented !Int !Ptr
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
  DIndented n p d -> Just (WIndented n p, d)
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
  WIndented n p -> DIndented n p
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

-- | Rewrite the documents directly inside this one, both documents of a
-- variant or a preference included.
mapChildren ::
  -- | How to rewrite each document inside.
  (Doc -> Doc) ->
  -- | The document.
  Doc ->
  Doc
mapChildren f = \case
  DCat a b -> f a <> f b
  DVariant a b -> DVariant (f a) (f b)
  DPrefer a b -> DPrefer (f a) (f b)
  DCppChoice cs bs e -> DCppChoice cs [(g, f d) | (g, d) <- bs] (f e)
  d -> maybe d (\(w, x) -> wrap w (f x)) (unwrap d)
{-# INLINE mapChildren #-}

-- | A document as the sequence of things it concatenates.
spine :: Doc -> [Doc]
spine = \case
  DEmpty -> []
  DCat a b -> spine a <> spine b
  d -> [d]
