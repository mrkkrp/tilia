{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Support for formatting literate Haskell in all three styles: bird
-- tracks, code blocks, and markdown.
module Tilia.Literate
  ( -- * Styles
    LiterateStyle (..),
    literateStyle,
    markdownExtensions,

    -- * Literate modules
    Literate,
    readLiterate,
    literateModule,
    writeLiterate,
    haskellIn,
  )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (isSuffixOf)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as T
import System.FilePath (takeExtension)

import Tilia.Utils (tshow)

----------------------------------------------------------------------------
-- Styles

-- | What takes the code out of a literate module.
data LiterateStyle
  = -- | GHC's @unlit@: lines with bird tracks and @\\begin{code}@ blocks.
    Unlit
  | -- | @markdown-unlit@: fenced code blocks of the class @haskell@, less
    -- those of the class @ignore@.
    MarkdownUnlit
  deriving (Eq, Show)

-- | What takes the code out of a file, if it is a literate module: a
-- Markdown file, or a @.lhs@ file whose only code is in fenced blocks, is
-- read as @markdown-unlit@ reads it, and any other @.lhs@ file as @unlit@
-- does.
literateStyle ::
  -- | The file.
  FilePath ->
  -- | What it holds.
  Text ->
  Maybe LiterateStyle
literateStyle path text
  | takeExtension path `elem` markdownExtensions = Just MarkdownUnlit
  | ".lhs" `isSuffixOf` path =
      Just $
        if not (any isCodeLine (kindsOf Unlit ls))
          && any (isJust . opens MarkdownUnlit) ls
          then MarkdownUnlit
          else Unlit
  | otherwise = Nothing
  where
    ls = T.lines text
    isCodeLine = \case
      Code _ -> True
      _ -> False

-- | The extensions of Markdown files.
markdownExtensions :: [String]
markdownExtensions = [".md", ".markdown"]

----------------------------------------------------------------------------
-- Literate modules

-- | A literate module, as the module it holds and the prose around it.
data Literate = Literate
  { -- | What took the module out of it.
    literateFrom :: LiterateStyle,
    -- | The module, on the lines it was written on, each run of prose
    -- between lines of code held by a placeholder over the lines it takes.
    literateText :: Text,
    -- | The run of prose above all code, if any.
    literateAbove :: [Piece],
    -- | The runs of prose between lines of code, by number, each with the
    -- line it begins on.
    literateBetween :: IntMap (Int, [Text]),
    -- | The run of prose below all code, if any.
    literateBelow :: [Piece],
    -- | The indentation every line of code has, a bird track counting as a
    -- column of it.
    literateIndent :: Int
  }

-- | A part of a literate module.
data Piece
  = -- | A run of prose, with the line it begins on.
    Run Int [Text]
  | -- | A line of the module, empty where it is blank.
    Line Text

-- | Read a literate module.
readLiterate ::
  -- | What takes the code out of it.
  LiterateStyle ->
  -- | What it holds.
  Text ->
  Literate
readLiterate style text =
  Literate
    { literateFrom = style,
      literateText =
        T.unlines (replicate (sum (fmap size above)) "" <> held 0 within),
      literateAbove = [r | r@Run{} <- above],
      literateBetween =
        IntMap.fromList (zip [0 ..] [(n, run) | Run n run <- within]),
      literateBelow = [r | r@Run{} <- below],
      literateIndent = indent
    }
  where
    ls = T.lines text
    kinds = kindsOf style ls
    indent = case [columns c | Code c <- kinds, not (T.all isSpace c)] of
      [] -> 0
      cs -> minimum cs
    pieces = piecesOf indent (zip3 [1 ..] ls kinds)
    (above, rest) = break isCode pieces
    (below, within) = both reverse (break isCode (reverse rest))
    both f (x, y) = (f x, f y)
    size = \case
      Run _ run -> length run
      Line _ -> 1
    held i = \case
      [] -> []
      Run _ run : ps -> placeholder i (length run) <> held (i + 1) ps
      Line l : ps -> l : held i ps

-- | The module a literate module holds.
literateModule :: Literate -> Text
literateModule = literateText

-- | Write a literate module back around the module it holds, as printed,
-- or say the line of the prose that printing moved.
writeLiterate ::
  -- | The literate module.
  Literate ->
  -- | The module it holds, as printed.
  Text ->
  Either Int Text
writeLiterate literate printed =
  case misplaced (IntMap.size between) (catMaybes numbers) of
    Just i -> Left (fst (between IntMap.! i))
    Nothing ->
      T.unlines
        <$> written
          (literateFrom literate)
          (literateIndent literate)
          (literateAbove literate <> pieces <> literateBelow literate)
  where
    between = literateBetween literate
    (numbers, pieces) = unzip (holesIn between (T.lines printed))

-- | The Haskell that a module's file holds, which is the module a literate
-- one holds, each line where it was written.
haskellIn ::
  -- | The file.
  FilePath ->
  -- | What it holds.
  Text ->
  Text
haskellIn path text = case literateStyle path text of
  Just style -> literateModule (readLiterate style text)
  Nothing -> text

----------------------------------------------------------------------------
-- Reading

-- | How a line of a literate module is read.
data Kind
  = -- | Prose, a delimiter of a code block, or a @#!@ line.
    Prose
  | -- | Code, less the indentation its block takes off, a bird track
    -- turned into a space.
    Code Text
  | -- | A line beginning with @#@, which cpp reads.
    Directive Text
  | -- | A line of nothing but whitespace.
    Blank

-- | How each line of a literate module is read.
kindsOf ::
  -- | What takes the code out of it.
  LiterateStyle ->
  -- | Its lines.
  [Text] ->
  [Kind]
kindsOf style = go Nothing
  where
    go block = \case
      [] -> []
      l : ls -> case block of
        Just (Block code n closedBy)
          | closedBy l -> Prose : go Nothing ls
          | not code -> Prose : go block ls
          | otherwise -> within (dedented n l) : go block ls
        Nothing
          | Unlit <- style,
            "#" `T.isPrefixOf` l,
            not ("#!" `T.isPrefixOf` l) ->
              Directive l : go block ls
          | T.all isSpace l -> Blank : go block ls
          | Unlit <- style,
            Just code <- T.stripPrefix ">" l ->
              Code (" " <> code) : go Nothing ls
          | otherwise -> Prose : go (opens style l) ls
    within l
      | "#" `T.isPrefixOf` l = Directive l
      | T.all isSpace l = Blank
      | otherwise = Code l

-- | A block a literate module opens: whether it holds code, how many
-- columns of indentation it takes off its lines, and whether a line closes
-- it.
data Block = Block Bool Int (Text -> Bool)

-- | The block a line of a literate module opens, if it opens one.
opens ::
  -- | What takes the code out of the module.
  LiterateStyle ->
  -- | The line.
  Text ->
  Maybe Block
opens style l = case style of
  Unlit
    | "\\begin{code}" `T.isPrefixOf` T.stripStart l ->
        Just (Block True 0 ("\\end{code}" `T.isPrefixOf`))
    | otherwise -> Nothing
  MarkdownUnlit -> do
    let line = T.stripStart l
    c <- fst <$> T.uncons line
    guard (c `elem` ['`', '~'])
    let (fence, info) = T.span (== c) line
    guard (T.length fence >= 3)
    let classes = case T.stripPrefix "{" (T.strip info) of
          Just attributes ->
            [ name
            | word <- T.words (T.takeWhile (/= '}') attributes),
              Just name <- [T.stripPrefix "." word]
            ]
          Nothing -> T.words info
    pure $
      Block
        ("haskell" `elem` classes && "ignore" `notElem` classes)
        (columns l)
        ( \closing ->
            let closer = T.strip closing
             in T.length closer >= T.length fence && T.all (== c) closer
        )

-- | The pieces of a literate module.
piecesOf ::
  -- | The indentation every line of code has.
  Int ->
  -- | The lines, each with its number and how it is read.
  [(Int, Text, Kind)] ->
  [Piece]
piecesOf indent = \case
  [] -> []
  (n, l, Prose) : rest ->
    let (more, after) = span (proseOrBlank . kindOf) rest
        (blanks, run) = span (isBlank . kindOf) (reverse more)
     in Run n (l : reverse (fmap textOf run))
          : fmap (const (Line "")) blanks
            <> piecesOf indent after
  (_, _, Code c) : rest -> Line (undented c) : piecesOf indent rest
  (_, _, Directive d) : rest -> Line d : piecesOf indent rest
  (_, _, Blank) : rest -> Line "" : piecesOf indent rest
  where
    kindOf (_, _, k) = k
    textOf (_, l, _) = l
    proseOrBlank = \case
      Prose -> True
      Blank -> True
      _ -> False
    isBlank = \case
      Blank -> True
      _ -> False
    undented c
      | T.all isSpace c = ""
      | otherwise = dedented indent c

-- | The comment holding the place of the run of prose with this number,
-- over as many lines as it takes.
placeholder ::
  -- | The number of the run.
  Int ->
  -- | How many lines it takes.
  Int ->
  [Text]
placeholder i size
  | size == 1 = [opening <> " -}"]
  | otherwise = opening : replicate (size - 2) "" <> ["-}"]
  where
    opening = "{- TILIA_PROSE " <> tshow i

-- | Is this piece a line of code?
isCode :: Piece -> Bool
isCode = \case
  Line l -> not (T.null l)
  Run{} -> False

----------------------------------------------------------------------------
-- Writing

-- | The pieces of a printed module, each placeholder the run of prose it
-- holds the place of, with the run's number.
holesIn ::
  -- | The runs of prose between lines of code, by number.
  IntMap (Int, [Text]) ->
  -- | The lines of the module.
  [Text] ->
  [(Maybe Int, Piece)]
holesIn between = \case
  [] -> []
  l : ls
    | Just body <- T.stripPrefix "{- TILIA_PROSE " (T.strip l),
      Right (i, after) <- T.decimal body,
      Just (n, run) <- IntMap.lookup i between,
      Just rest <- closed after ls ->
        (Just i, Run n run) : holesIn between rest
    | otherwise ->
        (Nothing, Line (if T.all isSpace l then "" else l)) : holesIn between ls
  where
    closed after ls
      | after == " -}" = Just ls
      | T.null after,
        (_, close : rest) <- span (T.all isSpace) ls,
        T.strip close == "-}" =
          Just rest
      | otherwise = Nothing

-- | The number of the first run of prose not where it was written.
misplaced ::
  -- | How many runs there are.
  Int ->
  -- | The numbers of their placeholders, in the order printed.
  [Int] ->
  Maybe Int
misplaced n numbers = case dropWhile (uncurry (==)) (zip numbers [0 ..]) of
  (i, j) : _ -> Just (min i j)
  []
    | length numbers < n -> Just (length numbers)
    | otherwise -> Nothing

-- | What was last written.
data Last
  = -- | Prose.
    LastProse
  | -- | Code with a bird track.
    LastTracked
  | -- | Anything else.
    LastOther
  deriving (Eq)

-- | The lines of a literate module, or the line of the prose last written
-- before code that cannot be written where it is.
written ::
  -- | What took the module out of it.
  LiterateStyle ->
  -- | The indentation every line of code has.
  Int ->
  -- | The pieces.
  [Piece] ->
  Either Int [Text]
written style indent pieces =
  go Nothing LastOther firstRun (untouching pieces)
  where
    firstRun = fromMaybe 1 (listToMaybe [n | Run n _ <- pieces])
    go block lastWritten lastRun = \case
      [] -> Right []
      Run n run : rest ->
        ((["" | lastWritten == LastTracked] <> run) <>)
          <$> go (foldl' after block run) LastProse n rest
      Line l : rest
        | T.null l -> (l :) <$> go block LastOther lastRun rest
        | "#" `T.isPrefixOf` l ->
            (margin block <> l :) <$> go block LastOther lastRun rest
        | Just (Block True _ closedBy) <- block,
          indented <- margin block <> T.replicate indent " " <> l,
          not (closedBy indented) ->
            (indented :) <$> go block LastOther lastRun rest
        | isNothing block,
          Unlit <- style,
          indent > 0 ->
            ((["" | lastWritten == LastProse] <> [tracked l]) <>)
              <$> go block LastTracked lastRun rest
        | otherwise -> Left lastRun
    tracked l = ">" <> T.replicate (indent - 1) " " <> l
    margin = \case
      Just (Block _ n _) -> T.replicate n " "
      Nothing -> ""
    after block l = case block of
      Just (Block _ _ closedBy) | closedBy l -> Nothing
      Just _ -> block
      Nothing -> opens style l

-- | The pieces without the blank lines next to runs of prose.
untouching :: [Piece] -> [Piece]
untouching = \case
  [] -> []
  r@Run{} : rest -> r : untouching (dropWhile isBlankLine rest)
  ps@(p : rest)
    | isBlankLine p,
      (blanks, after) <- span isBlankLine ps ->
        case after of
          Run{} : _ -> untouching after
          _ -> blanks <> untouching after
    | otherwise -> p : untouching rest

-- | Is this piece a blank line?
isBlankLine :: Piece -> Bool
isBlankLine = \case
  Line l -> T.null l
  Run{} -> False

----------------------------------------------------------------------------
-- Indentation

-- | A line less up to this many columns of indentation.
dedented ::
  -- | How many columns to take off.
  Int ->
  -- | The line.
  Text ->
  Text
dedented n l
  | n == 0 = l
  | otherwise =
      T.replicate (max 0 (columns l - n)) " " <> T.dropWhile isIndentation l

-- | How many columns a line is indented by, a tab advancing to the next
-- multiple of eight.
columns :: Text -> Int
columns = T.foldl' advance 0 . T.takeWhile isIndentation
  where
    advance c = \case
      '\t' -> c + 8 - c `mod` 8
      _ -> c + 1

-- | Is this character indentation?
isIndentation :: Char -> Bool
isIndentation c = c == ' ' || c == '\t'
