{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Literate modules, read into the module GHC's @unlit@ takes out of them,
-- with each run of prose between lines of code held in its place by a
-- comment, and written back around that module once it is printed.
module Tilia.Literate
  ( isLiterate,
    Literate,
    readLiterate,
    literateModule,
    writeLiterate,
  )
where

import Data.Char (isSpace)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (isSuffixOf)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as T

import Tilia.Utils (tshow)

-- | Is a file a literate module?
isLiterate :: FilePath -> Bool
isLiterate = isSuffixOf ".lhs"

-- | A literate module, as the module it holds and the prose around it.
data Literate = Literate
  { -- | The module, on the lines it was written on, each run of prose
    -- between lines of code held by a placeholder over the lines it takes.
    literateModule :: Text,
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

-- | How @unlit@ reads a line of a literate module.
data Kind
  = -- | Prose, a delimiter of a code block, or a @#!@ line.
    Prose
  | -- | Code, its bird track turned into a space.
    Code Text
  | -- | A line beginning with @#@, which cpp reads.
    Directive
  | -- | A line of nothing but whitespace.
    Blank

-- | A part of a literate module.
data Piece
  = -- | A run of prose, with the line it begins on.
    Run Int [Text]
  | -- | A line of the module, empty where it is blank.
    Line Text

-- | What was last written.
data Last
  = -- | Prose.
    LastProse
  | -- | Code with a bird track.
    LastTracked
  | -- | Anything else.
    LastOther
  deriving (Eq)

-- | Read a literate module.
readLiterate :: Text -> Literate
readLiterate text =
  Literate
    { literateModule =
        T.unlines (replicate (sum (fmap size above)) "" <> held 0 within),
      literateAbove = [r | r@Run{} <- above],
      literateBetween =
        IntMap.fromList (zip [0 ..] [(n, run) | Run n run <- within]),
      literateBelow = [r | r@Run{} <- below],
      literateIndent = indent
    }
  where
    ls = T.lines text
    kinds = kindsOf ls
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
          (literateIndent literate)
          (literateAbove literate <> pieces <> literateBelow literate)
  where
    between = literateBetween literate
    (numbers, pieces) = unzip (holesIn between (T.lines printed))

-- | How @unlit@ reads each line of a literate module.
kindsOf :: [Text] -> [Kind]
kindsOf = go False
  where
    go inBlock = \case
      [] -> []
      l : ls
        | inBlock, "\\end{code}" `T.isPrefixOf` l -> Prose : go False ls
        | "#" `T.isPrefixOf` l,
          inBlock || not ("#!" `T.isPrefixOf` l) ->
            Directive : go inBlock ls
        | T.all isSpace l -> Blank : go inBlock ls
        | inBlock -> Code l : go True ls
        | Just code <- T.stripPrefix ">" l -> Code (" " <> code) : go False ls
        | otherwise -> Prose : go (opensBlock l) ls

-- | The pieces of a literate module.
piecesOf ::
  -- | The indentation every line of code has.
  Int ->
  -- | The lines, each with its number and how @unlit@ reads it.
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
  (_, _, Code c) : rest -> Line (dedented c) : piecesOf indent rest
  (_, l, Directive) : rest -> Line l : piecesOf indent rest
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
    dedented c
      | T.all isSpace c = ""
      | indent == 0 = c
      | otherwise =
          T.replicate (columns c - indent) " " <> T.dropWhile isIndentation c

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

-- | The lines of a literate module, or the line of the prose last written
-- before code that cannot be written where it is.
written ::
  -- | The indentation every line of code has.
  Int ->
  -- | The pieces.
  [Piece] ->
  Either Int [Text]
written indent pieces = go False LastOther firstRun (untouching pieces)
  where
    firstRun = fromMaybe 1 (listToMaybe [n | Run n _ <- pieces])
    go inBlock lastWritten lastRun = \case
      [] -> Right []
      Run n run : rest ->
        ((["" | lastWritten == LastTracked] <> run) <>)
          <$> go (foldl' delimited inBlock run) LastProse n rest
      Line l : rest
        | T.null l || "#" `T.isPrefixOf` l ->
            (l :) <$> go inBlock LastOther lastRun rest
        | inBlock,
          indent > 0 || not ("\\end{code}" `T.isPrefixOf` l) ->
            (T.replicate indent " " <> l :)
              <$> go inBlock LastOther lastRun rest
        | not inBlock,
          indent > 0 ->
            ((["" | lastWritten == LastProse] <> [tracked l]) <>)
              <$> go inBlock LastTracked lastRun rest
        | otherwise -> Left lastRun
    tracked l = ">" <> T.replicate (indent - 1) " " <> l
    delimited inBlock l
      | inBlock = not ("\\end{code}" `T.isPrefixOf` l)
      | otherwise = opensBlock l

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

-- | Does this line open a code block?
opensBlock :: Text -> Bool
opensBlock = T.isPrefixOf "\\begin{code}" . T.stripStart

-- | Is this piece a line of code?
isCode :: Piece -> Bool
isCode = \case
  Line l -> not (T.null l)
  Run{} -> False

-- | Is this piece a blank line?
isBlankLine :: Piece -> Bool
isBlankLine = \case
  Line l -> T.null l
  Run{} -> False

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
