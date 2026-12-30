{-# LANGUAGE RecordWildCards #-}

-- | What a run reads about the project it formats, once and before it
-- formats anything.
module Tilia.Syntagma
  ( Syntagma (..),
    readSyntagma,
  )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import System.FilePath ((</>))

import Tilia.Cabal.Project (Project (..), findProject)
import Tilia.Cabal.Target (Component, projectComponents, projectModules)
import Tilia.Format.Error (FormatError (..), projectOrFormatError)
import Tilia.Ignore (Ignored, newIgnored)
import Tilia.Settings (Settings, readSettings, settingsFile)

-- | What a run reads about the project it formats.
data Syntagma = Syntagma
  { -- | The project.
    syntagmaProject :: Project,
    -- | The components of its packages.
    syntagmaComponents :: [Component],
    -- | The modules its packages declare, each with the names of those that
    -- declare it.
    syntagmaOwnModules :: Map Text (Set Text),
    -- | Formatting settings from @tilia.toml@.
    syntagmaSettings :: Settings,
    -- | Files that should be ignored.
    syntagmaIgnored :: Ignored
  }

-- | Read what the project around a path holds, or say why it cannot be
-- read.
readSyntagma :: FilePath -> IO (Either FormatError Syntagma)
readSyntagma path = runExceptT $ do
  syntagmaProject <-
    ExceptT (projectOrFormatError path <$> findProject path)
  let root = projectPath syntagmaProject
      unreadable = first (NoOwnModules root . Right)
  syntagmaSettings <-
    ExceptT
      (first (InvalidSettings (root </> settingsFile)) <$> readSettings root)
  syntagmaComponents <-
    ExceptT (unreadable <$> projectComponents syntagmaProject)
  syntagmaOwnModules <- ExceptT (unreadable <$> projectModules syntagmaProject)
  syntagmaIgnored <- liftIO (newIgnored root)
  pure Syntagma{..}
