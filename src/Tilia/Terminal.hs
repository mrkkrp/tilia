{-# LANGUAGE OverloadedStrings #-}

-- | The lines Tilia prints on a terminal: how wide they are, the marks they
-- open with, and how they are indented and wrapped.
module Tilia.Terminal
  ( outputWidth,
    indent,
    wrapTo,
    hangingIndent,
    visibleLength,
    marker,
  )
where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Terminal.Palette (Color, Coloration, paint)

-- | The width the program's terminal output is wrapped to.
outputWidth :: Int
outputWidth = 80

-- | Indentation for the terminal output.
indent :: Int -> Text
indent level = T.replicate (2 * level) " "

-- | Text wrapped with a hanging indent: an opening begins the first line,
-- and the rest are indented as far as the opening is wide.
hangingIndent ::
  -- | The level of indentation, as wide as the opening.
  Int ->
  -- | The opening.
  Text ->
  -- | The text.
  Text ->
  [Text]
hangingIndent level opening text =
  case wrapTo (outputWidth - 2 * level) text of
    [] -> []
    first : rest -> (opening <> first) : fmap (indent level <>) rest

-- | Break text at spaces into lines that fit the given column limit. Each
-- line of the text is wrapped on its own, and keeps its indentation.
wrapTo ::
  -- | The room.
  Int ->
  -- | The text.
  Text ->
  [Text]
wrapTo room = concatMap wrapped . T.lines
  where
    wrapped l =
      let (leading, rest) = T.span isSpace l
       in (leading <>) <$> go (room - T.length leading) (T.words rest)
    go _ [] = []
    go width (w : ws) =
      let (line, rest) = fill width w ws in line : go width rest
    fill width line (w : ws)
      | visibleLength line + 1 + visibleLength w <= width =
          fill width (line <> " " <> w) ws
    fill _ line ws = (line, ws)

-- | How wide a piece of text is once printed.
visibleLength :: Text -> Int
visibleLength = go 0
  where
    go !n t = case T.uncons t of
      Nothing -> n
      Just ('\ESC', rest)
        | Just after <- T.stripPrefix "[" rest ->
            go n (T.drop 1 (T.dropWhile (/= 'm') after))
      Just (_, rest) -> go (n + 1) rest

-- | A marker in brackets, as the summary lines wear one.
marker :: Coloration -> Color -> Text -> Text
marker coloration color mark = "[" <> paint coloration color mark <> "]"
