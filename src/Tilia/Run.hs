{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Running the formatter over a set of files.
module Tilia.Run
  ( -- * Outcomes
    Outcome (..),
    differs,
    failIfDeclined,
    exitCodeOf,

    -- * Execution
    runOver,
    outcomeOf,
    readAsUtf8,
    formattingOutcome,
    writeBack,

    -- * Report
    Report (..),
    inplaceReport,
    checkReport,
    stdinReport,
    noted,
  )
where

import Control.Exception (evaluate)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (takeExtension)

import Tilia.Diff (diffInFull)
import Tilia.Format
  ( FormatError (Threw, Unreadable, Unwritable),
    Session,
    describeFormatError,
    formatErrorExitCode,
    formatSource,
    formattingFailed,
    refused,
  )
import Tilia.Newline (NewlineStyle (Lf), getNewlineStyle, setNewlineStyle)
import Tilia.Terminal (indent, marker, wrappedUnder)
import Tilia.Terminal.Palette
  ( Color (Bad, Good, Middling, Place),
    Coloration,
    Palette (..),
    paint,
  )
import Tilia.Utils
  ( asUtf8,
    attempted,
    byteOrderMark,
    inParallel,
    readBytes,
    tshow,
    writeUtf8File,
  )

----------------------------------------------------------------------------
-- Outcomes

-- | What became of one file.
data Outcome
  = -- | The file did not need to change.
    Unchanged
  | -- | The file got formatted, the arguments are texts before and after.
    Changed Text Text
  | -- | Declined.
    Declined FormatError
  | -- | Failed to format.
    Failed FormatError

-- | Was the file declined?
declined :: Outcome -> Bool
declined = \case
  Declined{} -> True
  _ -> False

-- | Did the file fail to format?
failed :: Outcome -> Bool
failed = \case
  Failed{} -> True
  _ -> False

-- | Would formatting change the file?
differs :: Outcome -> Bool
differs = \case
  Changed{} -> True
  _ -> False

-- | Count a declined file as failed.
failIfDeclined :: Outcome -> Outcome
failIfDeclined = \case
  Declined e -> Failed e
  outcome -> outcome

-- | Determine the exit code based on the set of outcomes: the lowest code
-- among the failures of formatting itself, else among all. 'Nothing' means
-- success.
exitCodeOf :: [(FilePath, Outcome)] -> Maybe Int
exitCodeOf outcomes =
  case ranked of
    [] -> Nothing
    _ -> Just (snd (minimum ranked))
  where
    ranked =
      [ (not (formattingFailed e), formatErrorExitCode e)
      | (_, Failed e) <- outcomes
      ]

----------------------------------------------------------------------------
-- Execution

-- | Format every file, as many at a time as the machine allows.
runOver :: Session -> [FilePath] -> IO [(FilePath, Outcome)]
runOver session = inParallel one
  where
    one path = do
      outcome <-
        readAsUtf8 path >>= \case
          Left why -> pure (Failed (Unreadable path why))
          Right before -> outcomeOf session path before
      pure (path, outcome)

-- | What formatting source that has already been read comes to.
outcomeOf ::
  -- | The session.
  Session ->
  -- | The file the source came from.
  FilePath ->
  -- | The source.
  Text ->
  IO Outcome
outcomeOf session path before =
  either (Failed . Threw path) id
    <$> attempted (evaluate . outcome =<< formatted)
  where
    formatted = formatSource session path (setNewlineStyle Lf source)
    outcome = \case
      Left e -> if refused e then Declined e else Failed e
      Right it -> formattingOutcome before (mark <> it)
    (mark, source) = byteOrderMark before

-- | Read a source file as UTF-8.
readAsUtf8 :: FilePath -> IO (Either Text Text)
readAsUtf8 path =
  readBytes path >>= \case
    Left why -> pure (Left why)
    Right bytes -> pure (asUtf8 bytes)

-- | Formatting outcome for a file.
formattingOutcome ::
  -- | The file, as it is.
  Text ->
  -- | Its formatted text, in newlines.
  Text ->
  Outcome
formattingOutcome before formatted
  | after == before = Unchanged
  | otherwise = Changed before after
  where
    after = setNewlineStyle (getNewlineStyle before) formatted

-- | Put a formatted file back, and only if it changed, counting it as failed
-- where it cannot be written.
writeBack :: (FilePath, Outcome) -> IO (FilePath, Outcome)
writeBack (path, outcome) = case outcome of
  Changed _ after ->
    (path,) . either (Failed . Unwritable path) (const outcome)
      <$> attempted (writeUtf8File path after)
  _ -> pure (path, outcome)

----------------------------------------------------------------------------
-- Report

-- | What to print when a run is over, and on which stream.
data Report = Report
  { -- | For standard output, exactly as it is to be written.
    reportOut :: Text,
    -- | For standard error, line by line.
    reportErr :: [Text]
  }
  deriving (Eq, Show)

-- | The summary an @inplace@ run prints.
inplaceReport ::
  -- | How to color standard output and standard error.
  Palette ->
  -- | Every file of the run, and what became of it.
  [(FilePath, Outcome)] ->
  Report
inplaceReport Palette{..} outcomes =
  Report
    { reportOut =
        T.unlines
          ( tally
              paletteStdout
              ("✓", Good)
              "Formatted"
              (not . skipped)
              outcomes
          ),
      reportErr = asides paletteStderr outcomes
    }
  where
    skipped o = declined o || failed o

-- | The diffs a @check@ run prints, and what it could not or would not do.
checkReport ::
  -- | How to color standard output and standard error.
  Palette ->
  -- | Every file of the run, and what became of it.
  [(FilePath, Outcome)] ->
  Report
checkReport Palette{..} outcomes =
  Report
    { reportOut =
        T.unlines
          [ diffInFull paletteStdout path before after
          | (path, Changed before after) <- outcomes
          ],
      reportErr = asides paletteStderr outcomes
    }

-- | The module a @for-editor@ run prints, formatted or as it was read where
-- it was declined, and why it was not formatted.
stdinReport ::
  -- | How to color standard output and standard error.
  Palette ->
  -- | The module as it was read.
  Text ->
  -- | Every file of the run, and what became of it.
  [(FilePath, Outcome)] ->
  Report
stdinReport Palette{..} input outcomes =
  Report
    { reportOut = foldMap (printed . snd) outcomes,
      reportErr = concatMap (said . snd) outcomes
    }
  where
    printed = \case
      Changed _ after -> after
      Failed _ -> ""
      _ -> input
    said = \case
      Declined e ->
        noted
          paletteStderr
          ("=", Middling)
          (describeFormatError paletteStderr e)
      Failed e ->
        noted paletteStderr ("✗", Bad) (describeFormatError paletteStderr e)
      _ -> []

-- | Everything said about the files that were not formatted.
asides :: Coloration -> [(FilePath, Outcome)] -> [Text]
asides coloration outcomes =
  concat
    [ tally coloration ("=", Middling) "Declined" declined outcomes,
      reasons declined,
      tally coloration ("✗", Bad) "Failed" failed outcomes,
      reasons failed
    ]
  where
    reasons wanted =
      [ line
      | (_, outcome) <- sortOn fst outcomes,
        wanted outcome,
        e <- why outcome,
        line <- bulleted coloration e
      ]
    why = \case
      Declined e -> [e]
      Failed e -> [e]
      _ -> []

-- | One line per extension, for the files a test picks out.
tally ::
  -- | How to color the line.
  Coloration ->
  -- | The mark to set the line under, and the color to set it in.
  (Text, Color) ->
  -- | What became of the files being counted.
  Text ->
  -- | Which outcomes to count.
  (Outcome -> Bool) ->
  -- | Every file of the run, and what became of it.
  [(FilePath, Outcome)] ->
  [Text]
tally coloration (mark, color) what wanted outcomes =
  [ indent 1
      <> marker coloration color mark
      <> " "
      <> what
      <> " "
      <> count coloration n extension
  | (extension, n) <- countedBy (wanted . snd) outcomes
  ]

-- | How many files of each extension, among the ones a test picks out.
countedBy ::
  -- | Which files to count.
  ((FilePath, Outcome) -> Bool) ->
  -- | Every file of the run, and what became of it.
  [(FilePath, Outcome)] ->
  [(Text, Int)]
countedBy wanted =
  Map.toList
    . Map.fromListWith (+)
    . fmap (\(path, _) -> (T.pack (takeExtension path), 1 :: Int))
    . filter wanted

-- | Render the number of files.
count :: Coloration -> Int -> Text -> Text
count coloration n extension =
  tshow n
    <> " "
    <> paint coloration Place extension
    <> (if n == 1 then " file" else " files")

-- | One case among several, opened by a bullet and wrapped underneath it.
bulleted :: Coloration -> FormatError -> [Text]
bulleted coloration e =
  wrappedUnder 3 (indent 2 <> "· ") (describeFormatError coloration e)

-- | Something to say under a mark of its own, wrapped to fit beneath it.
noted ::
  -- | How to color it.
  Coloration ->
  -- | The mark to set it under, and the color to set that in.
  (Text, Color) ->
  -- | What to say.
  Text ->
  [Text]
noted coloration (mark, color) =
  wrappedUnder 3 (indent 1 <> marker coloration color mark <> " ")
