{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The settings a project writes in its @tilia.toml@.
module Tilia.Settings
  ( Settings (..),
    Indentation (..),
    indentationColumns,
    CommaStyle (..),
    ArrowStyle (..),
    defaultSettings,
    alternativeSettings,
    settingsFile,
    readSettings,
    parseSettings,
    SettingsProblem (..),
    describeSettingsProblem,
  )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Toml.Semantics
  ( SemanticError (..),
    SemanticErrorKind (..),
    Table' (..),
    Value' (..),
    semantics,
  )
import Toml.Syntax (Located (..), Position (..), parseRawToml)

import Tilia.Utils (byteOrderMark, readBytes, tshow)

-- | What a project can set.
data Settings = Settings
  { -- | The settings' name. This is used for presentation purposes in the
    -- test suite. Conceptually, the name is tied to provenance. The default
    -- settings are only those that are defined as such, not any settings
    -- that come from elsewhere and merely happen to match the default
    -- settings in values.
    settingsName :: !Text,
    -- | The column limit for line wrapping.
    settingsColumnLimit :: !Int,
    -- | The indentation step.
    settingsIndentation :: !Indentation,
    -- | The comma style to use.
    settingsCommaStyle :: !CommaStyle,
    -- | The arrow style to use.
    settingsArrowStyle :: !ArrowStyle
  }
  deriving (Eq, Show)

-- | How far each level of nesting is indented.
data Indentation
  = -- | Two columns.
    TwoColumns
  | -- | Four columns.
    FourColumns
  deriving (Eq, Show, Bounded, Enum)

-- | The columns a level of nesting is indented by.
indentationColumns :: Indentation -> Int
indentationColumns = \case
  TwoColumns -> 2
  FourColumns -> 4

-- | Where a list laid out on several lines puts its commas.
data CommaStyle
  = -- | At the end of each line but the last.
    TrailingCommas
  | -- | At the start of each line but the first.
    LeadingCommas
  deriving (Eq, Show, Bounded, Enum)

-- | Where a type laid out on several lines puts its @::@, @=>@ and @->@,
-- and the @.@ of a @forall@.
data ArrowStyle
  = -- | At the end of each line but the last.
    TrailingArrows
  | -- | At the start of each line but the first.
    LeadingArrows
  deriving (Eq, Show, Bounded, Enum)

-- | What a project that sets nothing gets.
defaultSettings :: Settings
defaultSettings =
  Settings
    { settingsName = "default",
      settingsColumnLimit = 80,
      settingsIndentation = TwoColumns,
      settingsCommaStyle = TrailingCommas,
      settingsArrowStyle = TrailingArrows
    }

-- | Settings that differ from 'defaultSettings' in every one but the column
-- limit.
alternativeSettings :: Settings
alternativeSettings =
  defaultSettings
    { settingsName = "alternative",
      settingsIndentation = FourColumns,
      settingsCommaStyle = LeadingCommas,
      settingsArrowStyle = LeadingArrows
    }

-- | The file a project's settings are in, relative to its root.
settingsFile :: FilePath
settingsFile = "tilia.toml"

-- | Why a project's settings cannot be used.
data SettingsProblem
  = -- | The file cannot be read, and why.
    SettingsUnreadable Text
  | -- | A line of it, by its number, says something it cannot, and why.
    SettingsMalformed Int Text
  deriving (Eq, Show)

-- | Say what is wrong with a project's settings.
describeSettingsProblem :: SettingsProblem -> Text
describeSettingsProblem = \case
  SettingsUnreadable why -> why
  SettingsMalformed n why -> "line " <> tshow n <> ": " <> why

-- | Read the settings of a project, or the defaults where it has no
-- 'settingsFile'.
readSettings :: FilePath -> IO (Either SettingsProblem Settings)
readSettings root = do
  let path = root </> settingsFile
  settingsFileExists <- doesFileExist path
  if settingsFileExists
    then
      either (Left . SettingsUnreadable) (parseSettings . decoded)
        <$> readBytes path
    else pure (Right defaultSettings)
  where
    decoded = snd . byteOrderMark . T.decodeUtf8Lenient

-- | Read the settings a file of TOML holds.
parseSettings :: Text -> Either SettingsProblem Settings
parseSettings written = do
  exprs <- first syntaxError (parseRawToml written)
  MkTable table <- first semanticError (semantics exprs)
  foldM
    set
    defaultSettings{settingsName = "read"}
    (sortOn (posIndex . fst . snd) (Map.toList table))
  where
    syntaxError (Located p why) = SettingsMalformed (posLine p) (T.pack why)
    semanticError (SemanticError p key kind) =
      SettingsMalformed (posLine p) $
        key <> case kind of
          AlreadyAssigned -> " is already set"
          ClosedTable -> " is already a table"
          ImplicitlyTable -> " is already a table"
    set settings (key, (p, v)) = case (key, v) of
      ("column-limit", Integer' _ i)
        | 0 < i && i <= toInteger (maxBound :: Int) ->
            Right settings{settingsColumnLimit = fromInteger i}
      ("column-limit", _) ->
        malformed p "column-limit is a whole number greater than 0"
      ("indentation", Integer' _ 2) ->
        Right settings{settingsIndentation = TwoColumns}
      ("indentation", Integer' _ 4) ->
        Right settings{settingsIndentation = FourColumns}
      ("indentation", _) -> malformed p "indentation is 2 or 4"
      ("leading-commas", Bool' _ b) ->
        Right
          settings
            { settingsCommaStyle = if b then LeadingCommas else TrailingCommas
            }
      ("leading-commas", _) -> malformed p "leading-commas is true or false"
      ("leading-arrows", Bool' _ b) ->
        Right
          settings
            { settingsArrowStyle = if b then LeadingArrows else TrailingArrows
            }
      ("leading-arrows", _) -> malformed p "leading-arrows is true or false"
      _ -> malformed p ("there is no setting " <> key)
    malformed p = Left . SettingsMalformed (posLine p)
