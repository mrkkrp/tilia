{-# LANGUAGE LambdaCase #-}

-- | Patterns of files, written the way Git's ignore files write them.
module Tilia.Pattern
  ( Pattern,
    patNegated,
    parsePattern,
    matches,
    readPattern,
    selects,
    patternBase,
  )
where

import Control.Monad (guard)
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
import Data.List (inits, intercalate, isPrefixOf, isSuffixOf, tails)
import Data.Text (Text)
import Data.Text qualified as T

-- | A pattern, written as a line of an ignore file is.
data Pattern = Pattern
  { -- | Whether it begins with @!@ and so re-includes what it matches.
    patNegated :: Bool,
    -- | Whether it ends with @/@ and so matches directories alone.
    patDirectoryOnly :: Bool,
    -- | Whether it holds a @/@ other than a trailing one, and so matches
    -- the path from the ignore file's directory rather than the last name.
    patAnchored :: Bool,
    -- | What it matches.
    patTokens :: [Token]
  }

-- | One piece of a pattern.
data Token
  = -- | A character that stands for itself.
    Literal Char
  | -- | @?@, any character but @/@.
    AnyChar
  | -- | @*@, any run of characters without @/@.
    AnyRun
  | -- | @**/@ at the start, any number of leading directories.
    LeadingDirectories
  | -- | @/**/@, a @/@ with any number of directories inside it.
    InnerDirectories
  | -- | @/**@ at the end, everything below the directory before it.
    Everything
  | -- | A bracket expression, whether it is negated, and what it holds.
    Bracket Bool [Char -> Bool]

-- | Read a pattern written on a line, where the line holds one.
parsePattern :: String -> Maybe Pattern
parsePattern line0 = case trimmed line0 of
  "" -> Nothing
  '#' : _ -> Nothing
  '!' : rest -> pattern True rest
  line -> pattern False line
  where
    pattern negated body = do
      let directoryOnly = "/" `isSuffixOf` body
          stripped = if directoryOnly then init body else body
          anchored = '/' `elem` stripped
          relative = case stripped of
            '/' : rest -> rest
            _ -> stripped
      tokens <- tokenize relative
      guard (not (null tokens))
      pure
        Pattern
          { patNegated = negated,
            patDirectoryOnly = directoryOnly,
            patAnchored = anchored,
            patTokens = tokens
          }

-- | A line without the spaces it ends in, except one escaped with @\\@.
trimmed :: String -> String
trimmed = reverse . go . reverse
  where
    go = \case
      ' ' : '\\' : rest -> ' ' : '\\' : rest
      ' ' : rest -> go rest
      other -> other

-- | Split a pattern into its pieces, or 'Nothing' where a bracket is left
-- open.
tokenize :: String -> Maybe [Token]
tokenize = go True
  where
    go atStart = \case
      [] -> Just []
      '*' : '*' : '/' : rest
        | atStart -> (LeadingDirectories :) <$> go True rest
      '/' : '*' : '*' : '/' : rest -> (InnerDirectories :) <$> go True rest
      "/**" -> Just [Everything]
      '*' : rest -> (AnyRun :) <$> go False (dropWhile (== '*') rest)
      '?' : rest -> (AnyChar :) <$> go False rest
      '[' : rest -> do
        (token, rest') <- bracket rest
        (token :) <$> go False rest'
      '\\' : c : rest -> (Literal c :) <$> go False rest
      c : rest -> (Literal c :) <$> go (c == '/') rest

-- | Read a bracket expression after its @[@.
bracket :: String -> Maybe (Token, String)
bracket = \case
  c : rest | c `elem` ['!', '^'] -> members True [] True rest
  rest -> members False [] True rest
  where
    members negated acc first = \case
      ']' : rest | not first -> Just (Bracket negated acc, rest)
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

-- | Whether a pattern matches a path, given relative to the directory of
-- the ignore file the pattern is in, and whether that path is a directory.
matches :: Pattern -> [FilePath] -> Bool -> Bool
matches p segments isDirectory
  | patDirectoryOnly p && not isDirectory = False
  | patAnchored p = wildmatch (patTokens p) (intercalate "/" segments)
  | otherwise = case reverse segments of
      name : _ -> wildmatch (patTokens p) name
      [] -> False

-- | Read a pattern written on its own, unless it re-includes what it
-- matches.
readPattern :: Text -> Maybe Pattern
readPattern written = do
  p <- parsePattern (T.unpack written)
  guard (not (patNegated p))
  pure p

-- | Whether a pattern selects a file, given as segments relative to the
-- directory the pattern is written for: the file itself, or a directory it
-- is in.
selects :: Pattern -> [FilePath] -> Bool
selects p path =
  any (\n -> matches p (take n path) True) [1 .. length path - 1]
    || matches p path False

-- | The directory everything a pattern can select lies under, as segments
-- relative to the directory the pattern is written for.
patternBase :: Pattern -> [FilePath]
patternBase p
  | not (patAnchored p) = []
  | otherwise = case rest of
      InnerDirectories : _ -> parts
      [Everything] -> parts
      [] | patDirectoryOnly p -> parts
      _ -> take (length parts - 1) parts
  where
    (literal, rest) = span isLiteral (patTokens p)
    parts =
      T.unpack
        <$> T.splitOn (T.singleton '/') (T.pack [c | Literal c <- literal])
    isLiteral = \case
      Literal _ -> True
      _ -> False

-- | Whether the pieces of a pattern match a path, @/@ and all.
wildmatch :: [Token] -> String -> Bool
wildmatch = \case
  [] -> null
  Literal c : ts -> \case
    x : xs | x == c -> wildmatch ts xs
    _ -> False
  AnyChar : ts -> \case
    x : xs | x /= '/' -> wildmatch ts xs
    _ -> False
  Bracket negated ps : ts -> \case
    x : xs | x /= '/', any ($ x) ps /= negated -> wildmatch ts xs
    _ -> False
  AnyRun : ts -> \s ->
    any
      (wildmatch ts)
      [rest | (skipped, rest) <- splits s, '/' `notElem` skipped]
  LeadingDirectories : ts -> \s ->
    any
      (wildmatch ts)
      (s : [rest | (skipped, rest) <- splits s, "/" `isSuffixOf` skipped])
  InnerDirectories : ts -> \s ->
    any
      (wildmatch ts)
      [ rest
      | (skipped, rest) <- splits s,
        "/" `isPrefixOf` skipped,
        "/" `isSuffixOf` skipped
      ]
  Everything : _ -> \case
    '/' : _ : _ -> True
    _ -> False
  where
    splits s = zip (inits s) (tails s)
