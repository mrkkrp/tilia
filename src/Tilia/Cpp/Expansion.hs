{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Reading a module as cpp, in the traditional mode GHC runs it in, hands
-- it to GHC.
module Tilia.Cpp.Expansion
  ( -- * Directives
    directivePresentOnLine,
    directiveWrittenOnLine,
    directiveOnLine,
    isDirective,
    endsInBackslash,
    conditionalKeywords,
    opensGroup,
    continuesGroup,
    opaqueKeywords,
    Directive (..),
    dSpan,
    directives,
    blanking,

    -- * What cpp hands to GHC
    cppExpansion,
    hashLines,
    changedByCpp,
    usesCpp,

    -- * Macro definitions
    Macro (..),
    definedMacros,

    -- * Macro uses
    macroArguments,
    macroLines,
  )
where

import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.Choice (Choice, fromBool)
import Data.List (sortOn, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.LanguageExtensions.Type (Extension (..))

import Tilia.Cpp.Macros (isNameChar, isNameStart)
import Tilia.Source.Lines
  ( Lines,
    columnOf,
    contentColumn,
    lineAt,
    opensLineComment,
    writtenLineAt,
  )
import Tilia.Span (Span, mkSpan)

----------------------------------------------------------------------------
-- Directives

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
directiveWrittenOnLine n = any isDirective . writtenLineAt n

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

-- | One preprocessor directive, as written.
data Directive = Directive
  { -- | The line it begins on.
    dLine :: !Int,
    -- | The last line the directive is written on, which is its first unless
    -- a line of it ends in a backslash.
    dLastLine :: !Int,
    -- | The keyword after its hash, such as @define@ or @if@.
    dKeyword :: !Text,
    -- | What follows its hash, on every line it is written on.
    dText :: !Text
  }
  deriving (Eq, Show)

-- | The lines a directive was written on, as a span.
dSpan :: Directive -> Span
dSpan d = mkSpan (dLine d, 1) (dLastLine d, 1)

-- | Every directive in a module, in the order they are written.
directives :: Text -> [Directive]
directives = go 1 "" . T.lines
  where
    go !n above = \case
      [] -> []
      l : ls
        | Just (keyword, body) <- directiveOnLine l,
          not (endsInBackslash above) ->
            case joinedTo l ls of
              (continued, rest) ->
                let next = n + 1 + length continued
                 in Directive
                      { dLine = n,
                        dLastLine = next - 1,
                        dKeyword = keyword,
                        dText =
                          T.intercalate
                            "\n"
                            (fmap T.stripEnd (body : continued))
                      }
                      : go next "" rest
        | otherwise -> go (n + 1) l ls

-- | Replace the given line ranges with empty lines, keeping every other line
-- where it was.
blanking :: [(Int, Int)] -> Text -> Text
blanking ranges = T.unlines . go (sortOn fst ranges) . zip [1 ..] . T.lines
  where
    go rs = \case
      [] -> []
      (n, l) : ls -> case dropWhile ((< n) . snd) rs of
        rs'@((from, _) : _) | from <= n -> "" : go rs' ls
        rs' -> l : go rs' ls

-- | The lines of a module with its directives blanked.
undirectedLines :: Text -> [Text]
undirectedLines source =
  T.lines (blanking [(dLine d, dLastLine d) | d <- directives source] source)

----------------------------------------------------------------------------
-- What cpp hands to GHC

-- | A configuration as cpp hands it to GHC: lines ending in a backslash
-- joined to the next, directives blanked, and the macros it defines
-- expanded, each line keeping its number.
--
-- cpp reads a quote as running to the next one or to the end of the line
-- and expands nothing inside it, so a macro after a primed name on its line
-- is not expanded.
cppExpansion :: Text -> Text
cppExpansion = T.unlines . go Map.empty . spliced . T.lines
  where
    go macros = \case
      [] -> []
      l : ls
        | Just (keyword, body) <- directiveOnLine l ->
            "" : go (defining keyword body macros) ls
        | Map.null macros -> l : go macros ls
        | otherwise ->
            let (pieces, taken, rest) = scan macros Set.empty l ls
             in T.concat pieces : replicate taken "" <> go macros rest

-- | The lines cpp acts on but for the directives of conditionals, and the
-- lines GHC reads past, such as line markers, with lines joined as cpp
-- joins them and spaces after the hash and at the end left out.
--
-- cpp passes any other line beginning with a hash on to GHC as it is.
hashLines :: Text -> [Text]
hashLines = mapMaybe hashed . spliced . T.lines
  where
    hashed l = do
      rest <- T.stripStart <$> T.stripPrefix "#" l
      case directiveOnLine l of
        Just (keyword, _) | keyword `notElem` conditionalKeywords -> pure ()
        Nothing | Just (c, _) <- T.uncons rest, c == '!' || isDigit c -> pure ()
        _ -> Nothing
      pure ("#" <> T.stripEnd rest)

-- | Does cpp change a module before GHC reads it: is a line a directive,
-- or one it joins to the next?
changedByCpp :: Text -> Bool
changedByCpp = any (\l -> isDirective l || endsInBackslash l) . T.lines

-- | Is CPP enabled and there is at least one CPP directive present?
usesCpp ::
  -- | The extensions in force.
  Set Extension ->
  -- | The module.
  Text ->
  Choice "cppUsed"
usesCpp extensions source =
  fromBool (Set.member Cpp extensions && any isDirective (T.lines source))

-- | Lines with the backslash ending each joined to the next, as cpp joins
-- them, and an empty line in place of each line joined on.
spliced :: [Text] -> [Text]
spliced = \case
  [] -> []
  l : ls -> case joinedTo l ls of
    (continued, rest) ->
      T.concat (cut l continued) : ("" <$ continued) <> spliced rest
  where
    cut l = \case
      [] -> [l]
      n : ns -> T.dropEnd 1 (T.stripEnd l) : cut n ns

-- | The lines cpp joins to a line, each because the line before it ends in
-- a backslash, and the lines after them.
joinedTo ::
  -- | The line.
  Text ->
  -- | The lines after it.
  [Text] ->
  ([Text], [Text])
joinedTo l = \case
  n : ls | endsInBackslash l -> case joinedTo n ls of
    (more, rest) -> (n : more, rest)
  ls -> ([], ls)

----------------------------------------------------------------------------
-- Macro definitions

-- | A macro: its parameters, unless it is object-like, and its body.
data Macro = Macro (Maybe [Text]) Text

-- | The macros once a directive is read.
defining ::
  -- | The directive's keyword.
  Text ->
  -- | What follows its hash.
  Text ->
  -- | The macros before it is read.
  Map Text Macro ->
  Map Text Macro
defining keyword body macros = case keyword of
  "define"
    | Just (name, macro) <- definition body -> Map.insert name macro macros
  "undef" -> Map.delete (fst (named body)) macros
  _ -> macros

-- | The name a @#define@ gives a macro, and the macro.
definition :: Text -> Maybe (Text, Macro)
definition body = case named body of
  (name, rest)
    | T.null name -> Nothing
    | otherwise -> Just (name, macroOf rest)
  where
    macroOf rest = case T.stripPrefix "(" rest of
      Just inside
        | (written, after) <- T.breakOn ")" inside,
          not (T.null after) ->
            Macro
              (Just [p | p <- fmap T.strip (T.splitOn "," written), p /= ""])
              (bodyOf (T.drop 1 after))
      _ -> Macro Nothing (bodyOf rest)
    bodyOf = T.strip . uncommented
    uncommented t = case T.breakOn "/*" t of
      (before, after)
        | T.null after -> t
        | otherwise ->
            before <> uncommented (T.drop 2 (snd (T.breakOn "*/" after)))

-- | The name a directive is about, and what follows it.
named :: Text -> (Text, Text)
named = T.span isNameChar . T.stripStart . T.dropWhile isAsciiLower

-- | The macros a module defines, in whichever configuration, each with its
-- name.
definedMacros :: Text -> [(Text, Macro)]
definedMacros source =
  [ macro
  | d <- directives source,
    dKeyword d == "define",
    Just macro <- [definition (dText d)]
  ]

----------------------------------------------------------------------------
-- Macro uses

-- | Expand the macros used on a line, taking the lines after it that the
-- arguments of a use go on to: the pieces of the line, how many lines it
-- took, and the lines left.
scan ::
  -- | The macros defined where the line is.
  Map Text Macro ->
  -- | The macros not to expand again, being expanded already.
  Set Text ->
  -- | The line.
  Text ->
  -- | The lines after it.
  [Text] ->
  ([Text], Int, [Text])
scan macros off t ls = case T.uncons t of
  Nothing -> ([], 0, ls)
  Just (c, _)
    | isQuote c ->
        let (q, after) = quoted t in q `before` scan macros off after ls
    | isNameStart c,
      (name, after) <- T.span isNameChar t ->
        case Map.lookup name macros of
          Just (Macro params body)
            | Set.notMember name off,
              Just (bound, after', taken, ls') <- usedWith params after ls ->
                let expanded =
                      rescanned (Set.insert name off) (substituted bound body)
                    (pieces, more, ls'') = scan macros off after' ls'
                 in (expanded : pieces, taken + more, ls'')
          _ -> name `before` scan macros off after ls
    | otherwise ->
        let (plain, after) = T.break special t
         in plain `before` scan macros off after ls
  where
    before x (xs, n, rest) = (x : xs, n, rest)
    special ch = isQuote ch || isNameStart ch
    rescanned off' text =
      let (pieces, _, _) = scan macros off' text [] in T.concat pieces

-- | Each use of one of these function-like macros whose argument list is
-- written on one line: the number of that line, what it holds, and where
-- the list begins and ends in it, brackets included.
argumentLists ::
  -- | The macros, as 'definedMacros' reads them.
  [(Text, Macro)] ->
  -- | The module's lines, with no directive among them.
  [Text] ->
  [(Int, Text, Int, Int)]
argumentLists defined written
  | Set.null names = []
  | otherwise =
      [ (n + 1, l, from, to)
      | (n, from, to) <- uses written,
        Just l <- [Map.lookup n numbered]
      ]
  where
    names = Set.fromList [name | (name, Macro (Just _) _) <- defined]
    numbered = Map.fromDistinctAscList (zip [0 ..] written)
    uses = \case
      [] -> []
      l : ls -> go 0 0 l ls
    go n at t ls = case T.uncons t of
      Nothing -> case ls of
        l : more -> go (n + 1) 0 l more
        [] -> []
      Just (c, _)
        | isQuote c ->
            let (q, after) = quoted t in go n (at + T.length q) after ls
        | isNameStart c,
          (name, after) <- T.span isNameChar t ->
            case opening n (at + T.length name) after ls of
              Just (n', from, inside, ls')
                | Set.member name names,
                  Just (_, after', _, _) <- arguments inside [],
                  to <- from + 1 + T.length inside - T.length after' ->
                    (n', from, to) : go n' to after' ls'
              _ -> go n (at + T.length name) after ls
        | otherwise ->
            let (plain, after) = T.break special t
             in go n (at + T.length plain) after ls
    special ch = isQuote ch || isNameStart ch
    opening n at t ls = case T.span isSpace t of
      (gap, rest)
        | Just inside <- T.stripPrefix "(" rest ->
            Just (n, at + T.length gap, inside, ls)
        | T.null rest, l : more <- ls -> opening (n + 1) 0 l more
      _ -> Nothing

-- | Where the argument list of each use of a function-like macro the module
-- defines was written, where it was written on one line and holds no
-- comment: cpp pastes the arguments into the macro's body as they were
-- written.
macroArguments ::
  -- | The macros the module defines, as 'definedMacros' reads them.
  [(Text, Macro)] ->
  -- | The module.
  Text ->
  [Span]
macroArguments defined source =
  [ mkSpan (n, columnOf l from) (n, columnOf l to)
  | (n, l, from, to) <- argumentLists defined (undirectedLines source),
    let list = T.take (to - from) (T.drop from l),
    not ("--" `T.isInfixOf` list || "{-" `T.isInfixOf` list)
  ]

-- | The lines that hold nothing but a use of a function-like macro the
-- module defines, each with what is written on it.
--
-- Only a use written with its parenthesis right after the name counts, since
-- the printer never writes one so, and what formatting produces must not
-- become such a line. A use indented other than the code under it, or than
-- the margin at the end of the module, carries on the code above or is
-- carried on by the code under it, which a line put back at the level of
-- that code cannot, unless that code closes a bracket, as the printer
-- closes a record under its fields.
macroLines ::
  -- | The macros the module defines, as 'definedMacros' reads them.
  [(Text, Macro)] ->
  -- | The module.
  Text ->
  [(Int, Text)]
macroLines defined source
  | Set.null alone = []
  | otherwise =
      [ (n, T.strip l)
      | (n, l) : below <- tails (zip [1 ..] written),
        Set.member n alone,
        case take 1 (filter code below) of
          (_, l') : _ -> indentation l == indentation l' || closing l'
          [] -> indentation l == 0
      ]
  where
    written = undirectedLines source
    alone =
      Set.fromList
        [ n
        | (n, l, from, to) <- argumentLists defined written,
          let name = T.stripStart (T.take from l),
          not (T.null name),
          T.all isNameChar name,
          T.all isSpace (T.drop to l)
        ]
    code (n, l) =
      not (T.null t || opensLineComment t || Set.member n alone)
      where
        t = T.strip l
    indentation l = contentColumn l - 1
    closing =
      maybe False ((`elem` ("})]" :: String)) . fst) . T.uncons . T.stripStart

-- | The parameters of a use bound to its arguments, what follows the use,
-- how many lines after it the use took, and the lines left; 'Nothing' where
-- a function-like macro is named without arguments.
usedWith ::
  -- | The parameters, unless the macro is object-like.
  Maybe [Text] ->
  -- | What follows the name.
  Text ->
  -- | The lines after it.
  [Text] ->
  Maybe ([(Text, Text)], Text, Int, [Text])
usedWith Nothing after ls = Just ([], after, 0, ls)
usedWith (Just params) after ls = do
  (opened, skipped, ls') <- opening (T.stripStart after) 0 ls
  (args, after', taken, ls'') <- arguments opened ls'
  case (params, args) of
    ([], [a]) | T.all isSpace a -> Just ([], after', skipped + taken, ls'')
    _
      | length params == length args ->
          Just (zip params args, after', skipped + taken, ls'')
      | otherwise -> Nothing
  where
    opening t n rest = case T.uncons t of
      Just ('(', inside) -> Just (inside, n, rest)
      Nothing | l : more <- rest -> opening (T.stripStart l) (n + 1) more
      _ -> Nothing

-- | The arguments of a use from after its opening bracket, split at the
-- commas outside brackets, what follows its closing bracket, how many lines
-- after it they took, and the lines left.
arguments ::
  -- | The rest of the line after the opening bracket.
  Text ->
  -- | The lines after it.
  [Text] ->
  Maybe ([Text], Text, Int, [Text])
arguments = go (0 :: Int) [] [] 0
  where
    go depth done current taken t ls =
      let (plain, rest) = T.break (`elem` ("(),\"'" :: String)) t
          current' = plain : current
          arg = T.concat (reverse current')
       in case T.uncons rest of
            Nothing -> case ls of
              l : more -> go depth done (" " : current') (taken + 1) l more
              [] -> Nothing
            Just (c, after)
              | isQuote c ->
                  let (q, after') = quoted rest
                   in go depth done (q : current') taken after' ls
              | c == ')',
                depth == 0 ->
                  Just (reverse (arg : done), after, taken, ls)
              | c == ',', depth == 0 -> go depth (arg : done) [] taken after ls
              | otherwise ->
                  go
                    (depth + if c == '(' then 1 else if c == ')' then -1 else 0)
                    done
                    (T.singleton c : current')
                    taken
                    after
                    ls

-- | A body with its parameters replaced by the arguments bound to them,
-- inside quotes too.
substituted ::
  -- | Each parameter with its argument.
  [(Text, Text)] ->
  -- | The body.
  Text ->
  Text
substituted [] = id
substituted bound = T.concat . go
  where
    go t = case T.uncons t of
      Nothing -> []
      Just (c, _)
        | isNameStart c,
          (name, rest) <- T.span isNameChar t ->
            fromMaybe name (lookup name bound) : go rest
        | otherwise ->
            let (plain, rest) = T.break isNameStart t in plain : go rest

-- | Does a quote, as cpp reads quotes, begin with this character?
isQuote :: Char -> Bool
isQuote c = c == '"' || c == '\''

-- | The quote a text begins with, up to its closing quote or the end of the
-- line, and what follows it.
quoted :: Text -> (Text, Text)
quoted t = case T.uncons t of
  Just (q, inside) -> T.splitAt (1 + closing q inside) t
  Nothing -> (t, t)
  where
    closing q s = case T.break (\c -> c == q || c == '\\') s of
      (plain, rest) -> case T.uncons rest of
        Just ('\\', escaped) ->
          T.length plain
            + 1
            + T.length (T.take 1 escaped)
            + closing q (T.drop 1 escaped)
        Just _ -> T.length plain + 1
        Nothing -> T.length plain
