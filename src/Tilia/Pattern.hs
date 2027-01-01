{-# LANGUAGE LambdaCase #-}

-- | Patterns of files, written the way Git's ignore files write them.
module Tilia.Pattern
  ( Pattern,
    readPattern,
    matches,
    selects,
    patternBase,
    patternExtension,
  )
where

import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.Char
  ( isAlpha,
    isAlphaNum,
    isControl,
    isDigit,
    isHexDigit,
    isLower,
    isPrint,
    isPunctuation,
    isSpace,
    isSymbol,
    isUpper,
  )
import Data.List (isPrefixOf, isSuffixOf, tails)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (takeExtension)

-- | A pattern, written as a line of an ignore file is.
data Pattern = Pattern
  { -- | Whether it ends with @/@ and so matches directories alone.
    patternDirectoryOnly :: Bool,
    -- | What it matches, a segment of a path at a time, from the directory
    -- it is written for.
    patternSegments :: [Segment]
  }

-- | What a pattern matches in the segments of a path.
data Segment
  = -- | @**@, any number of directories, or everything inside where it is
    -- last.
    Directories
  | -- | One name.
    Name [Token]

-- | One piece of a name.
data Token
  = -- | A character that stands for itself.
    Literal Char
  | -- | @?@, any character.
    AnyChar
  | -- | @*@, any run of characters.
    AnyRun
  | -- | A bracket expression, whether it is negated, and what it holds.
    Bracket Bool [Char -> Bool]

----------------------------------------------------------------------------
-- Reading

-- | Read a pattern written as a line of an ignore file is, unless the line
-- is blank, a comment, or re-includes what it matches.
readPattern :: Text -> Maybe Pattern
readPattern written = case trimmed (T.unpack written) of
  "" -> Nothing
  '#' : _ -> Nothing
  '!' : _ -> Nothing
  line -> do
    let directoryOnly = "/" `isSuffixOf` line
        body = if directoryOnly then init line else line
        relative = case body of
          '/' : rest -> rest
          _ -> body
    guard (not (null relative))
    segments <- segmentsOf relative
    pure
      Pattern
        { patternDirectoryOnly = directoryOnly,
          patternSegments = [Directories | '/' `notElem` body] <> segments
        }

-- | A line without the spaces it ends in, except one escaped with @\\@.
trimmed :: String -> String
trimmed = reverse . go . reverse
  where
    go = \case
      ' ' : '\\' : rest -> ' ' : '\\' : rest
      ' ' : rest -> go rest
      other -> other

-- | Split a pattern into its segments, or 'Nothing' where a bracket is left
-- open.
segmentsOf :: String -> Maybe [Segment]
segmentsOf s = do
  (segment, rest) <- case s of
    '*' : '*' : rest
      | null rest || "/" `isPrefixOf` rest -> Just (Directories, rest)
    _ -> first Name <$> nameOf s
  case rest of
    [] -> Just [segment]
    _ : more -> (segment :) <$> segmentsOf more

-- | Split a name into its pieces, up to the @/@ that ends it, or 'Nothing'
-- where a bracket is left open.
nameOf :: String -> Maybe ([Token], String)
nameOf = \case
  [] -> Just ([], [])
  rest@('/' : _) -> Just ([], rest)
  '*' : rest -> first (AnyRun :) <$> nameOf (dropWhile (== '*') rest)
  '?' : rest -> first (AnyChar :) <$> nameOf rest
  '[' : rest -> do
    (token, rest') <- bracket rest
    first (token :) <$> nameOf rest'
  '\\' : c : rest -> first (Literal c :) <$> nameOf rest
  c : rest -> first (Literal c :) <$> nameOf rest

-- | Read a bracket expression after its @[@.
bracket :: String -> Maybe (Token, String)
bracket = \case
  c : rest | c `elem` ['!', '^'] -> members True [] True rest
  rest -> members False [] True rest
  where
    members negated acc isFirst = \case
      ']' : rest | not isFirst -> Just (Bracket negated acc, rest)
      '[' : ':' : rest
        | (name, ':' : ']' : rest') <- break (== ':') rest,
          Just p <- lookup name posixClasses ->
            members negated (p : acc) False rest'
      '\\' : c : rest -> range negated acc c rest
      c : rest -> range negated acc c rest
      [] -> Nothing
    range negated acc lo = \case
      '-' : hi : rest
        | hi /= ']' ->
            let hi' = case (hi, rest) of
                  ('\\', h : _) -> h
                  _ -> hi
                rest' = if hi == '\\' then drop 1 rest else rest
             in members negated ((\c -> lo <= c && c <= hi') : acc) False rest'
      rest -> members negated ((== lo) : acc) False rest

-- | The character classes a bracket expression can name.
posixClasses :: [(String, Char -> Bool)]
posixClasses =
  [ ("alnum", isAlphaNum),
    ("alpha", isAlpha),
    ("blank", (`elem` [' ', '\t'])),
    ("cntrl", isControl),
    ("digit", isDigit),
    ("graph", \c -> isPrint c && not (isSpace c)),
    ("lower", isLower),
    ("print", isPrint),
    ("punct", \c -> isPunctuation c || isSymbol c),
    ("space", isSpace),
    ("upper", isUpper),
    ("xdigit", isHexDigit)
  ]

----------------------------------------------------------------------------
-- Matching

-- | Whether a pattern matches a path.
matches ::
  -- | The pattern.
  Pattern ->
  -- | The path, as segments relative to the directory the pattern is
  -- written for.
  [FilePath] ->
  -- | Whether the path is a directory.
  Bool ->
  Bool
matches p path isDirectory =
  (isDirectory || not (patternDirectoryOnly p))
    && segmentsMatch (patternSegments p) path

-- | Whether a pattern selects a file, given as segments relative to the
-- directory the pattern is written for: the file itself, or a directory it
-- is in.
selects :: Pattern -> [FilePath] -> Bool
selects p path =
  any (\n -> matches p (take n path) True) [1 .. length path - 1]
    || matches p path False

-- | Whether the segments of a pattern match the segments of a path.
segmentsMatch :: [Segment] -> [FilePath] -> Bool
segmentsMatch = \case
  [] -> null
  [Directories] -> not . null
  Directories : ss -> any (segmentsMatch ss) . tails
  Name ts : ss -> \case
    x : xs -> nameMatches ts x && segmentsMatch ss xs
    [] -> False

-- | Whether the pieces of a name match a name.
nameMatches :: [Token] -> String -> Bool
nameMatches = \case
  [] -> null
  Literal c : ts -> \case
    x : xs | x == c -> nameMatches ts xs
    _ -> False
  AnyChar : ts -> \case
    _ : xs -> nameMatches ts xs
    [] -> False
  Bracket negated ps : ts -> \case
    x : xs | any ($ x) ps /= negated -> nameMatches ts xs
    _ -> False
  AnyRun : ts -> any (nameMatches ts) . tails

----------------------------------------------------------------------------
-- Literal parts

-- | The directory everything a pattern can select lies under, as segments
-- relative to the directory the pattern is written for.
patternBase :: Pattern -> [FilePath]
patternBase p =
  [name | Just name <- takeWhile isJust (fmap spelled parents)]
  where
    segments = patternSegments p
    parents
      | patternDirectoryOnly p = segments
      | otherwise = init segments
    spelled = \case
      Name ts -> traverse literal ts
      Directories -> Nothing

-- | The extension every file a pattern matches has, where the name it
-- ends in spells one out, as @.md@ for @docs/*.md@.
patternExtension :: Pattern -> Maybe String
patternExtension p
  | not (patternDirectoryOnly p),
    Name ts <- last (patternSegments p),
    extension@(_ : _) <- takeExtension (reverse (ending ts)) =
      Just extension
  | otherwise = Nothing
  where
    ending ts = [c | Just c <- takeWhile isJust (fmap literal (reverse ts))]

-- | The character a piece stands for, if it stands for itself.
literal :: Token -> Maybe Char
literal = \case
  Literal c -> Just c
  _ -> Nothing
