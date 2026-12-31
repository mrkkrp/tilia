{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A project's @tilia.toml@, read as TOML.
module Tilia.Toml
  ( tiliaTomlFile,
    TiliaTomlProblem (..),
    describeTiliaTomlProblem,
    readTiliaToml,
    parseTiliaToml,
  )
where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Toml.Semantics
  ( SemanticError (..),
    SemanticErrorKind (..),
    Table',
    semantics,
  )
import Toml.Syntax (Located (..), Position (..), parseRawToml)

import Tilia.Utils (byteOrderMark, readBytes, tshow)

-- | The file in a project's root that configures Tilia.
tiliaTomlFile :: FilePath
tiliaTomlFile = "tilia.toml"

-- | Why a project's 'tiliaTomlFile' cannot be used.
data TiliaTomlProblem
  = -- | The file cannot be read, and why.
    TiliaTomlUnreadable Text
  | -- | A line of it, by its number, says something it cannot, and why.
    TiliaTomlMalformed Int Text
  deriving (Eq, Show)

-- | Say what is wrong with a project's 'tiliaTomlFile'.
describeTiliaTomlProblem :: TiliaTomlProblem -> Text
describeTiliaTomlProblem = \case
  TiliaTomlUnreadable why -> why
  TiliaTomlMalformed n why -> "line " <> tshow n <> ": " <> why

-- | Read what a project's 'tiliaTomlFile' holds, where it has one.
readTiliaToml ::
  FilePath -> IO (Either TiliaTomlProblem (Maybe (Table' Position)))
readTiliaToml root = do
  let path = root </> tiliaTomlFile
  exists <- doesFileExist path
  if exists
    then
      either (Left . TiliaTomlUnreadable) (fmap Just . parseTiliaToml . decoded)
        <$> readBytes path
    else pure (Right Nothing)
  where
    decoded = snd . byteOrderMark . T.decodeUtf8Lenient

-- | Read what a 'tiliaTomlFile' holds, or say which line of it is wrong and
-- why.
parseTiliaToml :: Text -> Either TiliaTomlProblem (Table' Position)
parseTiliaToml written = do
  exprs <- first syntaxError (parseRawToml written)
  first semanticError (semantics exprs)
  where
    syntaxError (Located p why) = TiliaTomlMalformed (posLine p) (T.pack why)
    semanticError (SemanticError p key kind) =
      TiliaTomlMalformed (posLine p) $
        key <> case kind of
          AlreadyAssigned -> " is already set"
          ClosedTable -> " is already a table"
          ImplicitlyTable -> " is already a table"
