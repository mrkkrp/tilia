{-# LANGUAGE OverloadedStrings #-}

-- | The lines of a module, and the questions that can be asked of them
-- without a parse.
module Tilia.Source.Lines
  ( -- * The lines
    Lines,
    linesOf,
    dropping,
    lineTexts,
    lineTextsFrom,
    lineAt,
    blankAt,

    -- * Columns
    offsetOf,
    columnOf,
    contentColumn,

    -- * The preprocessor
    directivePresentOnLine,
    directiveWrittenOnLine,
    directiveOnLine,
    isDirective,
    endsInBackslash,
    conditionalKeywords,
    opensGroup,
    continuesGroup,
    opaqueKeywords,

    -- * Comments
    opensLineComment,
    commentDepthAfter,
    blockCommentEnd,
  )
where

import Data.Char (isAsciiLower, isSpace)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Lexeme (okSymChar)

----------------------------------------------------------------------------
-- The lines

-- | The lines of a source, numbered from one as the compiler numbers them,
-- but also the lines that a particular CPP configuration does not contain.
data Lines = Lines
  { -- | Every line of the module as written.
    lnWritten :: !(IntMap Text),
    -- | The ones this configuration does not contain.
    lnDropped :: !IntSet
  }

-- | Read the lines of a module, every one of which it has.
linesOf :: Text -> Lines
linesOf text =
  Lines
    { lnWritten = IntMap.fromDistinctAscList (zip [1 ..] (T.lines text)),
      lnDropped = IntSet.empty
    }

-- | Drop the given ranges from the 'Lines'.
dropping :: [(Int, Int)] -> Lines -> Lines
dropping ranges ls =
  ls
    { lnDropped =
        IntSet.union
          (lnDropped ls)
          (IntSet.fromList (concat [[from .. to] | (from, to) <- ranges]))
    }

-- | Every line of the module as written, in order, whatever this
-- configuration has of them.
lineTexts :: Lines -> [Text]
lineTexts = IntMap.elems . lnWritten

-- | The text of the lines from the given one on.
lineTextsFrom ::
  -- | The first line to give.
  Int ->
  -- | The lines.
  Lines ->
  [Text]
lineTextsFrom n = IntMap.elems . snd . IntMap.split (n - 1) . lnWritten

-- | The text of a line, if this configuration of the module has one.
lineAt :: Int -> Lines -> Maybe Text
lineAt n ls
  | IntSet.member n (lnDropped ls) = Nothing
  | otherwise = IntMap.lookup n (lnWritten ls)

-- | Was this line empty?
blankAt :: Int -> Lines -> Bool
blankAt n = maybe False (T.all isSpace) . lineAt n

----------------------------------------------------------------------------
-- Columns

-- | How many characters of a line come before the compiler's column.
--
-- A column is not a character offset. The lexer counts a tab as advancing to
-- the next multiple of eight, so a line with a tab in it has more columns
-- than it has characters, and cutting the text at a column would cut in the
-- wrong place. In a file indented with tabs that is every line.
offsetOf :: Text -> Int -> Int
offsetOf line column = T.foldr walk (\i !_ -> i) line 0 1
  where
    walk ch next i c
      | c < column = next (i + 1) (afterChar ch c)
      | otherwise = i

-- | The compiler's column for the character at this offset.
columnOf :: Text -> Int -> Int
columnOf line offset = T.foldl' (flip afterChar) 1 (T.take offset line)

-- | The compiler's column for the first character of a line that is not
-- white space.
contentColumn :: Text -> Int
contentColumn l = columnOf l (T.length (T.takeWhile isSpace l))

-- | Where the column moves to once this character has been read.
afterChar :: Char -> Int -> Int
afterChar ch c
  | ch == '\t' = ((c - 1) `div` 8 + 1) * 8 + 1
  | otherwise = c + 1

----------------------------------------------------------------------------
-- The preprocessor

-- | Does this line hold a preprocessor directive?
directivePresentOnLine ::
  -- | The line's number.
  Int ->
  -- | The lines.
  Lines ->
  Bool
directivePresentOnLine n ls = any isDirective (lineAt n ls)

-- | Was this line written as a preprocessor directive, whether or not this
-- configuration has it?
directiveWrittenOnLine ::
  -- | The line's number.
  Int ->
  -- | The lines.
  Lines ->
  Bool
directiveWrittenOnLine n = any isDirective . IntMap.lookup n . lnWritten

-- | The keyword a directive line opens with, and everything after its @#@.
--
-- The @#@ is the first character of the line: cpp, in the traditional mode
-- GHC runs it in, passes a line indented further on to GHC, which may read
-- an OverloadedLabels label there.
directiveOnLine :: Text -> Maybe (Text, Text)
directiveOnLine l = case T.uncons l of
  Just ('#', rest)
    | keyword `elem` directiveKeywords -> Just (keyword, body)
    where
      body = T.stripStart rest
      keyword = T.takeWhile isAsciiLower body
  _ -> Nothing

-- | Does this line begin with a preprocessor directive?
isDirective :: Text -> Bool
isDirective = isJust . directiveOnLine

-- | Does cpp join the line after this one to it?
endsInBackslash :: Text -> Bool
endsInBackslash l
  | T.null l = False
  | otherwise = case T.last l of
      '\\' -> True
      c -> isSpace c && endsInBackslash (T.init l)

-- | Every directive the C preprocessor takes, whether or not this module
-- can do anything with the ones it names.
directiveKeywords :: [Text]
directiveKeywords = conditionalKeywords <> opaqueKeywords

-- | The directives that ask a question, and so split a module in two.
conditionalKeywords :: [Text]
conditionalKeywords = opensGroup <> continuesGroup <> ["endif"]

-- | The keywords that open a group or continue one.
opensGroup, continuesGroup :: [Text]
opensGroup = ["if", "ifdef", "ifndef"]
continuesGroup = ["elif", "elifdef", "elifndef", "else"]

-- | The unconditional directives that do not split the source code.
opaqueKeywords :: [Text]
opaqueKeywords =
  ["define", "undef", "include", "line", "error", "warning", "pragma"]

----------------------------------------------------------------------------
-- Comments

-- | Does a line comment begin here, rather than an operator made of dashes?
opensLineComment :: Text -> Bool
opensLineComment t = case T.stripPrefix "--" t of
  Nothing -> False
  Just rest ->
    maybe True (not . okSymChar . fst) (T.uncons (T.dropWhile (== '-') rest))

-- | How deep in block comments a line leaves a module, given how deep it
-- begins, if the line holds nothing but comments and white space.
commentDepthAfter ::
  -- | How many block comments are open where the line begins.
  Int ->
  -- | The line.
  Text ->
  Maybe Int
commentDepthAfter depth t = case blockCommentEnd depth t of
  Left open -> Just open
  Right after -> case T.uncons after of
    Nothing -> Just 0
    Just (c, rest)
      | Just inner <- T.stripPrefix "{-" after -> commentDepthAfter 1 inner
      | isSpace c -> commentDepthAfter 0 rest
      | opensLineComment after -> Just 0
      | otherwise -> Nothing

-- | What follows the end of the block comment a text is this deep in, or
-- how deep it still is where the text ends.
blockCommentEnd ::
  -- | How many block comments are open where the text begins.
  Int ->
  -- | The text.
  Text ->
  Either Int Text
blockCommentEnd 0 t = Right t
blockCommentEnd depth t
  | T.null rest = Left depth
  | Just after <- T.stripPrefix "{-" rest = blockCommentEnd (depth + 1) after
  | Just after <- T.stripPrefix "-}" rest = blockCommentEnd (depth - 1) after
  | otherwise = blockCommentEnd depth (T.drop 1 rest)
  where
    rest = T.dropWhile (\c -> c /= '{' && c /= '-') t
