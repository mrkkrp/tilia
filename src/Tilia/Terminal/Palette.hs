{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The color palette abstraction for printing to color-capable terminals.
module Tilia.Terminal.Palette
  ( Coloration (..),
    Palette (..),
    getPalette,
    Color (..),
    paint,
  )
where

import Data.Text (Text)
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice, stderr, stdout)

-- | Whether to color what goes to a stream.
data Coloration = Colors | Plain
  deriving (Eq, Show)

-- | How to color what goes to standard output and to standard error.
data Palette = Palette
  { -- | How to color standard output.
    paletteStdout :: Coloration,
    -- | How to color standard error.
    paletteStderr :: Coloration
  }
  deriving (Eq, Show)

-- | Color standard output and standard error where there is somebody there
-- to see them, unless a @NO_COLOR@ that is not empty says otherwise.
getPalette :: IO Palette
getPalette = do
  refused <- lookupEnv "NO_COLOR"
  let colorationOf h = do
        terminal <- hIsTerminalDevice h
        pure $
          if terminal && maybe True null refused
            then Colors
            else Plain
  Palette <$> colorationOf stdout <*> colorationOf stderr

-- | Different kinds of colors, classified semantically.
data Color
  = -- | A diff's hunk headings and its asides.
    Meta
  | -- | A line a change removes.
    Gone
  | -- | A line a change adds.
    New
  | -- | A line a change leaves alone.
    Kept
  | -- | Something that went well.
    Good
  | -- | Something that did not, without being wrong.
    Middling
  | -- | Something wrong.
    Bad
  | -- | An operator.
    Operator
  | -- | Somewhere a message points at—a file, a module, the heading over a
    -- file's diff.
    Place
  | -- | Something in the background, such as what is yet to be done.
    Faint
  | -- | A heading over what follows it.
    Header Color
  deriving (Eq, Show)

-- | Color one piece of text, and only that piece.
paint :: Coloration -> Color -> Text -> Text
paint Plain _ t = t
paint Colors color t = code color <> t <> "\ESC[0m"
  where
    code = \case
      Meta -> "\ESC[36m"
      Gone -> "\ESC[31m"
      New -> "\ESC[32m"
      Kept -> "\ESC[39m"
      Good -> "\ESC[32m"
      Middling -> "\ESC[33m"
      Bad -> "\ESC[31m"
      Operator -> "\ESC[36m"
      Place -> "\ESC[1m"
      Faint -> "\ESC[90m"
      Header i -> "\ESC[1m" <> code i
