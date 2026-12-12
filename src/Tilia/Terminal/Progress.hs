{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | A progress bar redrawn in place on a terminal.
module Tilia.Terminal.Progress
  ( ProgressCallbacks (..),
    WorkUnit (..),
    noProgressReporting,
    withProgress,
    Progress (..),
    progressLine,
  )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import System.IO (hFlush, hIsTerminalDevice, stderr)

import Tilia.Terminal (indent, marker, outputWidth)
import Tilia.Terminal.Palette
  ( Color (..),
    Coloration,
    Palette (..),
    paint,
  )
import Tilia.Utils (tshow)

-- | A collection of callbacks that allow us to report progress of some
-- work.
data ProgressCallbacks = ProgressCallbacks
  { -- | Indicate that work has started, its 'WorkUnit', and the total
    -- number of units of work that we expect to perform, where it is known.
    progressInit :: WorkUnit -> Maybe Int -> IO (),
    -- | Indicate that a given number of 'WorkUnit's of work has been done
    -- since the last update, naming what was done last.
    progressUpdate :: Int -> Text -> IO ()
  }

-- | What work is counted in.
data WorkUnit
  = -- | Packages downloaded, one by one.
    Packages
  | -- | Bytes of the package index downloaded.
    IndexBytesDownloaded
  | -- | Bytes of the package index unpacked.
    IndexBytesUnpacked
  | -- | Bytes of the package index read through to build the table of its
    -- entries.
    IndexBytesTabulated
  deriving (Eq, Show)

-- | The nature of work as it is announced to the user.
workUnitActivity :: WorkUnit -> Text
workUnitActivity = \case
  Packages -> "Downloading"
  IndexBytesDownloaded -> "Downloading"
  IndexBytesUnpacked -> "Unpacking"
  IndexBytesTabulated -> "Tabulating"

-- | The object of work together with its count where that is known.
workUnitObject :: WorkUnit -> Maybe Int -> Text
workUnitObject unit total = case unit of
  Packages -> case total of
    Just 1 -> "1 package"
    Just n -> tshow n <> " packages"
    Nothing -> "packages"
  IndexBytesDownloaded -> index
  IndexBytesUnpacked -> index
  IndexBytesTabulated -> index
  where
    index =
      "the package index"
        <> foldMap
          (\n -> ", " <> workUnitAmount unit n <> workUnitSuffix unit)
          total

-- | An amount of work counted in a unit, in the measure it is shown in.
workUnitAmount :: WorkUnit -> Int -> Text
workUnitAmount = \case
  Packages -> tshow
  IndexBytesDownloaded -> megabytes
  IndexBytesUnpacked -> megabytes
  IndexBytesTabulated -> megabytes
  where
    megabytes = tshow . (`div` (1024 * 1024))

-- | What follows amounts of work counted in a unit, naming the measure they
-- are shown in.
workUnitSuffix :: WorkUnit -> Text
workUnitSuffix = \case
  Packages -> ""
  IndexBytesDownloaded -> " MB"
  IndexBytesUnpacked -> " MB"
  IndexBytesTabulated -> " MB"

-- | No progress reporting.
noProgressReporting :: ProgressCallbacks
noProgressReporting =
  ProgressCallbacks (\_ _ -> pure ()) (\_ _ -> pure ())

-- | Perform work while providing callbacks that enable the inner
-- computation to indicate its progress.
--
-- On a terminal that is one line, drawn once the work has gone on long
-- enough to notice, redrawn in place, and cleared once of it is done.
-- Elsewhere the work is announced on a line of its own.
withProgress :: Palette -> (ProgressCallbacks -> IO a) -> IO a
withProgress palette act =
  hIsTerminalDevice stderr >>= \case
    False -> act announcing
    True -> do
      state <- newIORef Nothing
      drawn <- newIORef False
      drawing <- newMVar ()
      let put line = do
            T.hPutStr stderr ("\r" <> line <> "\ESC[K")
            hFlush stderr
          erase = do
            wasDrawn <- readIORef drawn
            when wasDrawn $ put "" >> writeIORef drawn False
          draw frame = withMVar drawing $ \() ->
            readIORef state
              >>= traverse_
                ( \progress -> do
                    put (progressLine coloration frame progress)
                    writeIORef drawn True
                )
          ticking = do
            threadDelay 150000
            traverse_ (\frame -> draw frame >> threadDelay 80000) [0 ..]
          updated n what = do
            finished <- atomicModifyIORef' state (advanced n what)
            when finished $ withMVar drawing (const erase)
          clear ticker = withMVar drawing $ \() -> killThread ticker >> erase
      bracket (forkIO ticking) clear . const . act $
        ProgressCallbacks
          { progressInit = \unit total ->
              writeIORef state (Just (Progress unit total 0 "")),
            progressUpdate = updated
          }
  where
    coloration = paletteStderr palette
    announcing =
      noProgressReporting
        { progressInit = \unit total ->
            when (total /= Just 0) . T.hPutStrLn stderr $
              indent 1
                <> marker coloration Meta "↓"
                <> " "
                <> workUnitActivity unit
                <> " "
                <> workUnitObject unit total
        }
    advanced n what = \case
      Nothing -> (Nothing, False)
      Just p
        | Just total <- progressTotal p,
          progressDone p + n >= total ->
            (Nothing, True)
        | otherwise ->
            ( Just p{progressDone = progressDone p + n, progressLast = what},
              False
            )

-- | How far some work has got.
data Progress = Progress
  { -- | What it is counted in.
    progressUnit :: WorkUnit,
    -- | How much there is to do, where that is known.
    progressTotal :: Maybe Int,
    -- | How much is done.
    progressDone :: Int,
    -- | What was done last.
    progressLast :: Text
  }
  deriving (Eq, Show)

-- | The line saying how far some work has got, at the given frame of the
-- spinner, no wider than the summary lines.
progressLine ::
  -- | How to color it.
  Coloration ->
  -- | The frame.
  Int ->
  -- | How far the work has got.
  Progress ->
  Text
progressLine coloration frame Progress{..} =
  foldMap (\(color, t) -> maybe t (\c -> paint coloration c t) color) pieces
    <> fitted (outputWidth - sum (fmap (T.length . snd) pieces)) progressLast
  where
    pieces =
      [ (Nothing, indent 1 <> "["),
        (Just Meta, T.singleton (T.index spinner (frame `mod` T.length spinner))),
        (Nothing, "] " <> workUnitActivity progressUnit <> " "),
        (Just Good, T.replicate filled "━"),
        (Just Faint, T.replicate (barWidth - filled) "─"),
        (Nothing, "  " <> counts <> workUnitSuffix progressUnit <> " ")
      ]
    counts = case progressTotal of
      Just total ->
        T.justifyRight
          (T.length (counted total))
          ' '
          (counted (min total progressDone))
          <> "/"
          <> counted total
      Nothing -> counted progressDone
    counted = workUnitAmount progressUnit
    filled = case progressTotal of
      Just total
        | total > 0 -> barWidth * min total progressDone `div` total
        | otherwise -> barWidth
      Nothing -> 0
    barWidth = 20
    spinner = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" :: Text
    fitted width text
      | T.length text <= width = text
      | width <= 1 = ""
      | otherwise = "…" <> T.takeEnd (width - 1) text
