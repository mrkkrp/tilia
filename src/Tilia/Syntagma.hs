{-# LANGUAGE RecordWildCards #-}

-- | What a run reads about the project it formats, once and before it
-- formats anything.
module Tilia.Syntagma
  ( Syntagma (..),
    readSyntagma,
    filesSelectedBy,
  )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Distribution.PackageDescription (BuildInfo)
import System.FilePath ((</>))

import Tilia.Cabal.Package (Adopter (..))
import Tilia.Cabal.Project (Project (..), findProject)
import Tilia.Cabal.Target
  ( Component (..),
    Target (Everything),
    TargetProblem,
    filesOfTargets,
    projectComponents,
    projectModules,
    targetSelectsComponent,
  )
import Tilia.ExtraFiles (extraFilesIn, listedExtraFiles)
import Tilia.Format.Error (FormatError (..), projectOrFormatError)
import Tilia.Ignore (Ignored, newIgnored)
import Tilia.Settings (Settings, settingsIn)
import Tilia.Toml (readTiliaToml, tiliaTomlFile)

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
    syntagmaIgnored :: Ignored,
    -- | Every file its @tilia.toml@ lists, less those it ignores, with what
    -- adopts it.
    syntagmaExtraFiles :: Map FilePath (Adopter BuildInfo)
  }

-- | Read what the project around a path holds, or say why it cannot be
-- read.
readSyntagma :: FilePath -> IO (Either FormatError Syntagma)
readSyntagma path = runExceptT $ do
  syntagmaProject <-
    ExceptT (projectOrFormatError path <$> findProject path)
  let root = projectPath syntagmaProject
      unreadable = first (NoOwnModules root . Right)
      invalid = first (InvalidTiliaToml (root </> tiliaTomlFile))
  toml <- ExceptT (invalid <$> readTiliaToml root)
  syntagmaSettings <- except (invalid (settingsIn toml))
  syntagmaComponents <-
    ExceptT (unreadable <$> projectComponents syntagmaProject)
  syntagmaOwnModules <- ExceptT (unreadable <$> projectModules syntagmaProject)
  entries <- except (invalid (extraFilesIn syntagmaComponents toml))
  syntagmaIgnored <- liftIO (newIgnored root)
  syntagmaExtraFiles <- ExceptT (listedExtraFiles root syntagmaIgnored entries)
  pure Syntagma{..}

-- | Every file the targets select in the project, sorted and each once: the
-- files of the components they name, the files the project lists for them,
-- and the files they name, less those the project ignores.
filesSelectedBy :: Syntagma -> [Target] -> IO (Either TargetProblem [FilePath])
filesSelectedBy Syntagma{..} targets = runExceptT $ do
  declared <-
    ExceptT
      ( filesOfTargets
          syntagmaProject
          syntagmaComponents
          syntagmaIgnored
          targets
      )
  pure (Set.toAscList (Set.fromList (declared <> listed)))
  where
    listed =
      [ file
      | (file, adopter) <- Map.toList syntagmaExtraFiles,
        Everything `elem` targets || case adopter of
          AdoptingComponent cabalFile kind name ->
            (cabalFile, kind, name) `elem` selected
          CustomBuildInfo _ -> False
          CompilerDefaults -> False
      ]
    selected =
      [ (componentCabalFile c, componentKind c, componentName c)
      | c <- syntagmaComponents,
        any (`targetSelectsComponent` c) targets
      ]
