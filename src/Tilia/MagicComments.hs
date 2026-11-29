{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The magic comments @{- TILIA_OFF -}@ and @{- TILIA_ON -}@, and the
-- lines they leave as written.
module Tilia.MagicComments
  ( MagicComment (..),
    magicCommentOf,
    preservedLines,
    turnedOffThroughout,
    Misplacement (..),
    misplacedMagicComment,
  )
where

import Data.Char (isSpace)
import Data.Foldable (asum)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Hs (HsModule (..))

import Tilia.Comments (Comment (..), CommentStyle (..), commentTrailing)
import Tilia.Parser (ParsedModule (..), moduleHeaderSpan)
import Tilia.Source (Source, comments, isDirective, lineTexts, sourceLines)
import Tilia.Span
import Tilia.Span.Ghc (spanOf)
import Tilia.Utils (opensLineComment)

-- | A comment that turns formatting off or back on.
data MagicComment
  = -- | @{- TILIA_OFF -}@.
    TiliaOff
  | -- | @{- TILIA_ON -}@.
    TiliaOn
  deriving (Eq, Show)

-- | The magic comment a comment is, if it is one.
magicCommentOf ::
  -- | The comment.
  Comment ->
  Maybe MagicComment
magicCommentOf c
  | BlockComment <- commentStyle c,
    body :| [] <- commentBody c =
      magicCommentWritten body
  | otherwise = Nothing

-- | The magic comment some text spells, if it spells one.
magicCommentWritten ::
  -- | The text.
  Text ->
  Maybe MagicComment
magicCommentWritten written = case T.strip <$> inside (T.strip written) of
  Just "TILIA_OFF" -> Just TiliaOff
  Just "TILIA_ON" -> Just TiliaOn
  _ -> Nothing
  where
    inside t = T.stripPrefix "{-" =<< T.stripSuffix "-}" t

-- | The lines each @{- TILIA_OFF -}@ leaves as written, from its own line
-- to that of the next @{- TILIA_ON -}@, or to the last line of the module.
preservedLines ::
  -- | The module.
  Source ->
  [(Int, Int)]
preservedLines source = go (mapMaybe marked (comments source))
  where
    marked c = (,spanStartLine (commentSpan c)) <$> magicCommentOf c
    lastLine = length (lineTexts (sourceLines source))
    go = \case
      [] -> []
      (TiliaOff, from) : rest -> case dropWhile ((/= TiliaOn) . fst) rest of
        (_, to) : rest' -> (from, to) : go rest'
        [] -> [(from, lastLine)]
      (TiliaOn, _) : rest -> go rest

-- | Does a @{- TILIA_OFF -}@ above all of a module's code, with no
-- @{- TILIA_ON -}@ after it, leave the whole module as written?
--
-- Read from the text alone, since a module turned off may be one that
-- cannot be parsed or formatted.
turnedOffThroughout ::
  -- | The module as written.
  Text ->
  Bool
turnedOffThroughout written
  | not ("TILIA_OFF" `T.isInfixOf` written) = False
  | otherwise = go 0 (T.lines written)
  where
    go depth = \case
      [] -> False
      l : below
        | depth == 0,
          magicCommentWritten l == Just TiliaOff ->
            notElem (Just TiliaOn) (fmap magicCommentWritten below)
        | depth == 0,
          "#" `T.isPrefixOf` T.stripStart l ->
            go depth below
        | otherwise -> maybe False (`go` below) (commentsOnly depth l)

-- | How deep in block comments a line leaves a module, given how deep it
-- begins, if the line holds nothing but comments and white space.
commentsOnly ::
  -- | How many block comments are open where the line begins.
  Int ->
  -- | The line.
  Text ->
  Maybe Int
commentsOnly depth t = case T.uncons t of
  Nothing -> Just depth
  Just (c, rest)
    | Just inner <- T.stripPrefix "{-" t -> commentsOnly (depth + 1) inner
    | depth > 0,
      Just after <- T.stripPrefix "-}" t ->
        commentsOnly (depth - 1) after
    | depth > 0 || isSpace c -> commentsOnly depth rest
    | opensLineComment t -> Just depth
    | otherwise -> Nothing

-- | Why a magic comment is not honoured.
data Misplacement
  = -- | It shares its line with code, or does not stand between top-level
    -- declarations.
    NotBetweenDeclarations
  | -- | The lines it leaves as written hold a directive.
    AroundDirective
  deriving (Eq, Show)

-- | The first magic comment that is not honoured, by its line, with why,
-- in the first configuration that has one.
misplacedMagicComment ::
  -- | The module as written, directives and all.
  Text ->
  -- | Its configurations, parsed.
  NonEmpty ParsedModule ->
  Maybe (Int, Misplacement)
misplacedMagicComment written configurations
  | not ("TILIA_O" `T.isInfixOf` written) = Nothing
  | otherwise = asum (fmap misplacedIn configurations)
  where
    ls = T.lines written
    between from to = take (to - from + 1) . drop (from - 1)
    misplacedIn parsed = listToMaybe (sortOn fst (outside <> directives))
      where
        source = pmSource parsed
        hsMod = pmModule parsed
        outside =
          [ (n, NotBetweenDeclarations)
          | c <- comments source,
            isJust (magicCommentOf c),
            let n = spanStartLine (commentSpan c),
            commentTrailing c
              || commentFollowed c
              || n <= headerEnd
              || any
                (\s -> spanStartLine s <= n && n <= spanEndLine s)
                declared
          ]
        directives =
          [ (from, AroundDirective)
          | (from, to) <- preservedLines source,
            any isDirective (between from to ls)
          ]
        declared = mapMaybe spanOf (hsmodDecls hsMod)
        headerEnd =
          maximum $
            maybe 0 (subtract 1 . spanStartLine) (pmHeaderEnd parsed)
              : fmap
                spanEndLine
                ( maybeToList (moduleHeaderSpan hsMod)
                    <> mapMaybe spanOf (hsmodImports hsMod)
                )
