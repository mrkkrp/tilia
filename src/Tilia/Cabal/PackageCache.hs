{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The package cache, where @cabal@ keeps a directory per repository with
-- the repository's index and the tarballs of the releases it downloads.
module Tilia.Cabal.PackageCache
  ( hackageRepository,
    guessedHackageRepository,
    repositoryIn,
    indexArchiveFile,
    indexTableFile,
    tarballFile,
  )
where

import Control.Monad (filterM)
import Data.ByteString qualified as BS
import Data.Either (fromRight, rights)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.Fields (Field (..), FieldLine (..), Name (..), readFields)
import Distribution.Parsec (Position)
import System.Directory
  ( XdgDirectory (XdgCache, XdgConfig),
    doesFileExist,
    getAppUserDataDirectory,
    getXdgDirectory,
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Info qualified

import Tilia.Cabal.Project (projectConfigFiles)
import Tilia.Utils (withFallback)

-- | Where @cabal@ keeps Hackage's index and the tarballs it downloads from
-- it for the project in the directory given: in the package cache the
-- project's configuration or the user's names, or else where it keeps it by
-- default.
hackageRepository :: FilePath -> IO FilePath
hackageRepository projectDir = do
  project <- concat . rights . fmap snd <$> projectConfigFiles projectDir
  user <- userConfiguration
  maybe guessedHackageRepository (pure . (</> hackageDir)) . listToMaybe $
    [ T.unpack (T.strip (T.decodeUtf8Lenient value))
    | Field (Name _ "remote-repo-cache") [FieldLine _ value] <- project <> user
    ]

-- | The fields of the user's configuration of @cabal@, none where it has
-- none or it does not parse.
userConfiguration :: IO [Field Position]
userConfiguration = withFallback [] $ do
  given <- lookupEnv "CABAL_CONFIG"
  cabalDir <- lookupEnv "CABAL_DIR"
  xdg <- withFallback Nothing (Just <$> getXdgDirectory XdgConfig "cabal")
  appData <- getAppUserDataDirectory "cabal"
  let places = case (given, cabalDir) of
        (Just file, _) -> [file]
        (_, Just dir) -> [dir </> "config"]
        _ -> [d </> "config" | d <- toList xdg <> [appData]]
  filterM doesFileExist places >>= \case
    [] -> pure []
    file : _ -> fromRight [] . readFields <$> BS.readFile file

-- | Where @cabal@ probably keeps Hackage's repository.
guessedHackageRepository :: IO FilePath
guessedHackageRepository =
  lookupEnv "CABAL_DIR" >>= \case
    Just dir -> pure (repositoryIn dir)
    Nothing -> do
      places <- possibleRepositories
      found <- filterM holdsAnIndex (toList places)
      pure (fromMaybe (NE.head places) (listToMaybe found))
  where
    holdsAnIndex repo =
      withFallback False (doesFileExist (repo </> indexArchiveFile))

-- | Every directory @cabal@ could be keeping Hackage's repository in, the
-- platform's own default first.
possibleRepositories :: IO (NonEmpty FilePath)
possibleRepositories = do
  appData <- getAppUserDataDirectory "cabal"
  xdg <- withFallback Nothing (Just <$> getXdgDirectory XdgCache "cabal")
  pure . fmap repositoryIn $ case xdg of
    Just dir | not onWindows -> dir :| [appData]
    Just dir -> appData :| [dir]
    Nothing -> appData :| []

-- | Whether this is a Windows build, for the places that differ there.
onWindows :: Bool
onWindows = System.Info.os == "mingw32"

-- | Hackage's repository in a directory of @cabal@'s, such as @CABAL_DIR@.
repositoryIn :: FilePath -> FilePath
repositoryIn dir = dir </> packageCacheDir </> hackageDir

-- | The directory of the package cache in a directory of @cabal@'s, such as
-- @CABAL_DIR@.
packageCacheDir :: FilePath
packageCacheDir = "packages"

-- | The directory of Hackage's repository in the package cache, under the
-- name @cabal@ gives it by default.
hackageDir :: FilePath
hackageDir = "hackage.haskell.org"

-- | The archive of the index in a repository's directory.
indexArchiveFile :: FilePath
indexArchiveFile = "01-index.tar"

-- | The table of the entries of the index's archive, which hackage-security
-- keeps beside it.
indexTableFile :: FilePath
indexTableFile = indexArchiveFile <> ".idx"

-- | Where a release's tarball is in a repository's directory.
tarballFile ::
  -- | The repository's directory.
  FilePath ->
  -- | The package's name.
  Text ->
  -- | Its version.
  Text ->
  FilePath
tarballFile repo name version =
  repo
    </> T.unpack name
    </> T.unpack version
    </> T.unpack (name <> "-" <> version <> ".tar.gz")
