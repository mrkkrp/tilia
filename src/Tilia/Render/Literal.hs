{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- | String literals.
module Tilia.Render.Literal
  ( hsLit,
    writtenString,
    stringLiteral,
  )
where

import Control.Applicative ((<|>))
import Control.Monad ((>=>))
import Data.List (find, mapAccumL)
import Data.Semigroup (Min (..))
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Data.FastString (FastString, unpackFS)
import GHC.Hs (GhcPs, HsLit (..))
import GHC.Parser.CharClass (is_space)
import GHC.Types.SourceText (SourceText (..), StringLiteral (..))
import Prelude hiding (break)

import Tilia.Doc.Combinators
import Tilia.Render.Layout (Position (..), positioned)
import Tilia.Render.Name (outputable)

-- | A literal, a string one as its author wrote it.
hsLit :: HsLit GhcPs -> Doc
hsLit = \case
  HsString (SourceText s) _ -> stringLiteral s
  HsStringPrim (SourceText s) _ -> stringLiteral s
  HsMultilineString (SourceText s) _ -> stringLiteral s
  other -> outputable other

-- | A string literal as its author wrote it, or the bare text it holds where
-- none was written, as for an unquoted @SCC@ label.
writtenString :: StringLiteral -> Doc
writtenString l = case sl_st l of
  SourceText s -> stringLiteral s
  NoSourceText -> txt (T.pack (unpackFS (sl_fs l)))

-- | A string literal, from the text the author wrote.
stringLiteral :: FastString -> Doc
stringLiteral src = case takeApart (T.pack (unpackFS src)) of
  Nothing -> error ("Tilia: unparsable string literal: " <> show src)
  Just literal -> align (renderLiteral literal)

-- | Print a literal back out, on one line or across several.
renderLiteral :: Literal -> Doc
renderLiteral literal =
  txt (litOpen literal) <> body <> txt (litClose literal)
  where
    body = case litKind literal of
      Regular -> variant onOneLine acrossLines
      Multiline -> verbatimLines AtIndent KeepWhitespace (litParts literal)
    onOneLine = txt (joinParts (litParts literal))
    acrossLines =
      sepBy break (fmap continued (positioned (litParts literal)))
    continued (position, s) = case position of
      Only -> txt s
      First -> txt s <> txt "\\"
      Middle -> txt "\\" <> txt s <> txt "\\"
      Last -> txt "\\" <> txt s

-- | A literal split into the bits that may be laid out separately.
data Literal = Literal
  { -- | The opening quote.
    litOpen :: Text,
    -- | The closing quote, with any @#@ that followed it.
    litClose :: Text,
    -- | Which syntax it was written in.
    litKind :: LiteralKind,
    -- | For a regular literal, the runs between string gaps; for a
    -- multi-line one, the lines.
    litParts :: [Text]
  }
  deriving (Eq, Show)

-- | Which of the two string syntaxes a literal was written in.
data LiteralKind
  = Regular
  | Multiline
  deriving (Eq, Show)

-- | Take a literal apart into its quotes and the parts between them.
takeApart :: Text -> Maybe Literal
takeApart s = do
  literal <-
    stripMarkers Multiline "\"\"\"" s
      <|> stripMarkers Regular "\"" s
  let split = case litKind literal of
        Regular -> runsBetweenGaps
        Multiline -> splitMultiline
  pure literal{litParts = concatMap split (litParts literal)}

-- | Peel the quotes off, allowing for the @#@ that marks an unlifted
-- literal.
stripMarkers :: LiteralKind -> Text -> Text -> Maybe Literal
stripMarkers litKind marker s = do
  inner <- T.stripPrefix marker s
  litClose <- find (`T.isSuffixOf` inner) [marker <> "#", marker]
  body <- T.stripSuffix litClose inner
  pure Literal{litOpen = marker, litParts = [body], ..}

-- | The runs of a literal either side of its string gaps.
runsBetweenGaps :: Text -> [Text]
runsBetweenGaps s = case gapAt 0 s of
  Nothing -> [s]
  Just (before, after) -> T.take before s : runsBetweenGaps after
  where
    gapAt n t = case T.uncons t of
      Nothing -> Nothing
      Just ('\\', rest) -> case afterGap rest of
        Just resumes -> Just (n, resumes)
        Nothing ->
          let taken = 1 + escapedWidth rest
           in gapAt (n + taken) (T.drop taken t)
      Just (_, rest) -> gapAt (n + 1) rest
    afterGap t = case T.span is_space t of
      (blank, rest)
        | not (T.null blank),
          Just ('\\', resumes) <- T.uncons rest ->
            Just resumes
      _ -> Nothing
    escapedWidth t = case T.uncons t of
      Just ('^', _) -> 2
      Just _ -> 1
      Nothing -> 0

-- | Split a multi-line literal the way GHC's lexer reads one, so that what
-- comes back out means what went in.
splitMultiline ::
  -- | The text between the quotes.
  Text ->
  [Text]
splitMultiline =
  dropCommonIndent
    . fmap (joinParts . expandTabs . runsBetweenGaps)
    . splitLines
    . joinParts
    . runsBetweenGaps

-- | The line terminators the Report recognises, not merely @\\n@.
splitLines :: Text -> [Text]
splitLines = T.splitOn "\r\n" >=> T.split newlineish
  where
    newlineish c = c == '\n' || c == '\r' || c == '\f'

-- | Tabs in the runs of a line advance to the next multiple of eight, with
-- the gap between two runs as wide as the @\\&@ GHC reads it as.
expandTabs ::
  -- | The runs.
  [Text] ->
  [Text]
expandTabs = snd . mapAccumL run 0
  where
    run column s = case T.breakOn "\t" s of
      (before, T.uncons -> Just (_, after)) ->
        let reached = column + T.length before
            fill = 8 - (reached `mod` 8)
            (end, rest) = run (reached + fill) after
         in (end, before <> T.replicate fill " " <> rest)
      _ -> (column + T.length s + 2, s)

-- | Take the common indentation off every line but the first, and blank the
-- lines that were nothing but whitespace.
dropCommonIndent :: [Text] -> [Text]
dropCommonIndent = \case
  [] -> []
  firstLine : rest -> firstLine : trimmed
    where
      (indents, trimmed) = unzip (fmap measure rest)
      common = maybe 0 getMin (mconcat indents)
      measure l
        | T.all is_space l = (Nothing, "")
        | otherwise =
            (Just (Min (T.length (T.takeWhile is_space l))), T.drop common l)

-- | Rejoin runs with the smallest gap that keeps them apart.
--
-- The gap cannot simply be dropped: it is what stops the end of one run and
-- the start of the next from lexing as a single escape sequence, so
-- @\"\\65\\ \\0\"@ and @\"\\650\"@ are different strings.
joinParts :: [Text] -> Text
joinParts = T.intercalate "\\ \\"
