{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | What a run prints once it is over.
module Tilia.Report
  ( Report (..),
    inplaceReport,
    checkReport,
    stdinReport,
    noted,
  )
where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (takeExtension)

import Tilia.Diff (diffInFull)
import Tilia.Format (Outcome (..))
import Tilia.Format.Error (FormatError, describeFormatError)
import Tilia.Terminal (hangingIndent, indent, marker)
import Tilia.Terminal.Palette
  ( Color (Bad, Good, Middling, Place),
    Coloration,
    Palette (..),
    paint,
  )
import Tilia.Utils (tshow)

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
asides ::
  -- | How to color it.
  Coloration ->
  -- | Every file of the run, and what became of it.
  [(FilePath, Outcome)] ->
  [Text]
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

-- | How many files of an extension, as the summary says it.
count ::
  -- | How to color it.
  Coloration ->
  -- | How many files.
  Int ->
  -- | Their extension.
  Text ->
  Text
count coloration n extension =
  tshow n
    <> " "
    <> paint coloration Place extension
    <> (if n == 1 then " file" else " files")

-- | One case among several, opened by a bullet and wrapped underneath it.
bulleted ::
  -- | How to color it.
  Coloration ->
  -- | The case.
  FormatError ->
  [Text]
bulleted coloration e =
  hangingIndent 3 (indent 2 <> "· ") (describeFormatError coloration e)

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
  hangingIndent 3 (indent 1 <> marker coloration color mark <> " ")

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
