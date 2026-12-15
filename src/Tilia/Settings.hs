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
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Read qualified as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))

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

-- | Read the settings a file holds: TOML, but only lines of @key = value@
-- where a value is @true@, @false@ or a whole number.
parseSettings :: Text -> Either SettingsProblem Settings
parseSettings written =
  fst <$> foldM line (blank, Map.empty) (zip [1 ..] (T.lines written))
  where
    blank = defaultSettings{settingsName = "read"}
    line known (n, l) = entry (n, l) >>= maybe (Right known) (set known)
    entry (n, l) = case T.strip (T.takeWhile (/= '#') l) of
      "" -> Right Nothing
      t
        | (key, rest) <- T.breakOn "=" t,
          Just v <- T.stripPrefix "=" rest,
          bare (T.strip key) ->
            Just . (n,T.strip key,) <$> value n (T.strip v)
        | otherwise -> malformed n "expected a line of key = value"
    bare key = not (T.null key) && T.all keyChar key
    keyChar c =
      isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'
    value n = \case
      "true" -> Right (Flag True)
      "false" -> Right (Flag False)
      v
        | Right (i, "") <- T.signed T.decimal v,
          not (leadingZero v) ->
            Right (Number i)
        | otherwise -> malformed n "a value is true, false or a whole number"
    leadingZero v = case T.unpack (T.dropWhile (`elem` ['+', '-']) v) of
      '0' : _ : _ -> True
      _ -> False
    set (settings, seen) (n, key, v) = case Map.lookup key seen of
      Just earlier ->
        malformed n (key <> " is already set on line " <> tshow earlier)
      Nothing -> (,Map.insert key n seen) <$> setting settings n key v
    setting settings n key v = case (key, v) of
      ("column-limit", Number i)
        | 0 < i && i <= toInteger (maxBound :: Int) ->
            Right settings{settingsColumnLimit = fromInteger i}
      ("column-limit", _) ->
        malformed n "column-limit is a whole number greater than 0"
      ("indentation", Number 2) ->
        Right settings{settingsIndentation = TwoColumns}
      ("indentation", Number 4) ->
        Right settings{settingsIndentation = FourColumns}
      ("indentation", _) -> malformed n "indentation is 2 or 4"
      ("leading-commas", Flag b) ->
        Right
          settings
            { settingsCommaStyle = if b then LeadingCommas else TrailingCommas
            }
      ("leading-commas", _) -> malformed n "leading-commas is true or false"
      ("leading-arrows", Flag b) ->
        Right
          settings
            { settingsArrowStyle = if b then LeadingArrows else TrailingArrows
            }
      ("leading-arrows", _) -> malformed n "leading-arrows is true or false"
      _ -> malformed n ("there is no setting " <> key)
    malformed n = Left . SettingsMalformed n

-- | A value a setting can take.
data Value
  = -- | @true@ or @false@.
    Flag Bool
  | -- | A whole number.
    Number Integer
