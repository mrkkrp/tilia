{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The index of a package repository that @cabal update@ keeps.
module Tilia.Cabal.Index
  ( PackageIndex,
    readPackageIndex,
    unpackIndex,
    indexTable,
    indexedVersions,
    preferredVersions,
    indexedCabalFile,
    indexedTarballHash,
  )
where

import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Archive.Tar.Index (TarIndex, TarIndexEntry (..))
import Codec.Archive.Tar.Index qualified as Index
import Codec.Compression.Zlib.Internal qualified as Zlib
import Control.DeepSeq (force)
import Control.Exception (evaluate, throwIO)
import Control.Monad (unless, when)
import Data.Aeson (Value, decodeStrict, withObject, (.:))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import Distribution.Types.Dependency (depVerRange)
import Distribution.Version (Version, VersionRange)
import System.FilePath (takeFileName, (</>))
import System.IO (Handle, IOMode (ReadMode), hFileSize, withBinaryFile)

import Tilia.Cabal.PackageCache (indexArchiveFile)
import Tilia.Terminal.Progress (ProgressCallbacks (..), WorkUnit (..))
import Tilia.Utils (withFallback)

-- | A repository's index: the archive @cabal@ keeps it in, and where each
-- file is in the archive.
data PackageIndex = PackageIndex
  { -- | The archive.
    piArchive :: FilePath,
    -- | Where each file is in it.
    piEntries :: TarIndex
  }

-- | The index in a repository's directory of the package cache, or
-- 'Nothing' where @cabal update@ has written none there.
--
-- The table of entries hackage-security keeps beside the archive saves
-- reading the archive through; whatever was appended after it is read.
readPackageIndex :: FilePath -> IO (Maybe PackageIndex)
readPackageIndex repo = withFallback Nothing $ do
  table <-
    withFallback Nothing $
      fmap fst . Index.deserialise <$> BS.readFile (archive <> ".idx")
  entries <-
    withBinaryFile archive ReadMode $ \h -> extended (const (pure ())) h table
  pure (Just (PackageIndex archive entries))
  where
    archive = repo </> indexArchiveFile

-- | Unpack the gzipped archive of an index into a handle, saying how far it
-- has got in the archive.
unpackIndex ::
  -- | The gzipped archive.
  FilePath ->
  -- | Where the archive goes unpacked.
  Handle ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO ()
unpackIndex compressed h progress =
  withBinaryFile compressed ReadMode $ \from -> do
    size <- hFileSize from
    progressInit progress IndexBytesUnpacked (Just (fromIntegral size))
    let go = \case
          Zlib.DecompressInputRequired supply -> do
            chunk <- BS.hGetSome from 65536
            unless (BS.null chunk) $
              progressUpdate
                progress
                (BS.length chunk)
                (T.pack (takeFileName compressed))
            go =<< supply chunk
          Zlib.DecompressOutputAvailable out next ->
            BS.hPut h out >> (go =<< next)
          Zlib.DecompressStreamEnd _ -> pure ()
          Zlib.DecompressStreamError e -> throwIO e
    go (Zlib.decompressIO Zlib.gzipFormat Zlib.defaultDecompressParams)

-- | The table of the entries of an index's archive, as hackage-security
-- keeps it beside the archive, saying how far reading the archive has got.
indexTable ::
  -- | The archive.
  FilePath ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO BS.ByteString
indexTable archive progress =
  withBinaryFile archive ReadMode $ \h -> do
    size <- fromIntegral <$> hFileSize h
    progressInit progress IndexBytesTabulated (Just size)
    reported <- newIORef 0
    let reach covered = do
          before <- readIORef reported
          when (covered - before >= 1024 * 1024 || covered >= size) $ do
            writeIORef reported covered
            progressUpdate
              progress
              (covered - before)
              (T.pack (takeFileName archive))
    table <- extended reach h Nothing
    reach size
    pure (Index.serialise table)

-- | A table of an archive's entries, read on from where the table given
-- ends.
extended ::
  -- | Say how many bytes of the archive have been read through.
  (Int -> IO ()) ->
  -- | The archive.
  Handle ->
  -- | The table to read on from.
  Maybe TarIndex ->
  IO TarIndex
extended reach h table =
  Index.hReadEntryHeaderOrEof h (maybe 0 Index.indexEndEntryOffset table)
    >>= \case
      Nothing -> pure (maybe (Index.finalise Index.empty) id table)
      Just found -> go (maybe Index.empty Index.unfinalise table) found
  where
    go builder (entry, next) = do
      let added = Index.addNextEntry entry builder
      reach (fromIntegral next * 512)
      Index.hReadEntryHeaderOrEof h next >>= \case
        Nothing -> pure (Index.finalise added)
        Just found -> added `seq` go added found

-- | The versions of a package the index holds.
indexedVersions :: PackageIndex -> Text -> [Version]
indexedVersions index name =
  case Index.lookup (piEntries index) (T.unpack name) of
    Just (TarDir entries) ->
      mapMaybe (\(v, entry) -> isDir entry *> simpleParsec v) entries
    _ -> []
  where
    isDir = \case
      TarDir _ -> Just ()
      TarFileEntry _ -> Nothing

-- | The versions of a package its maintainers prefer, where they said.
preferredVersions :: PackageIndex -> Text -> IO (Maybe VersionRange)
preferredVersions index name =
  fmap depVerRange . (simpleParsec . firstLine =<<)
    <$> fileIn index (T.unpack name <> "/preferred-versions")
  where
    firstLine = takeWhile (/= '\n') . T.unpack . T.decodeUtf8Lenient

-- | The latest revision of a release's @.cabal@ file.
indexedCabalFile ::
  -- | The index.
  PackageIndex ->
  -- | The package.
  Text ->
  -- | The version.
  Version ->
  IO (Maybe BS.ByteString)
indexedCabalFile index name version =
  fileIn index (releasePath name version <> "/" <> T.unpack name <> ".cabal")

-- | The SHA-256 of a release's tarball, as the repository signed it.
indexedTarballHash ::
  -- | The index.
  PackageIndex ->
  -- | The package.
  Text ->
  -- | The version.
  Version ->
  IO (Maybe Text)
indexedTarballHash index name version =
  (hashIn =<<) <$> fileIn index (releasePath name version <> "/package.json")
  where
    target =
      Key.fromString
        ( "<repo>/package/"
            <> T.unpack name
            <> "-"
            <> prettyShow version
            <> ".tar.gz"
        )
    hashIn bytes = do
      value <- decodeStrict bytes :: Maybe Value
      parseMaybe
        ( withObject "package.json" $ \o -> do
            signed <- o .: "signed"
            targets <- signed .: "targets"
            tarball <- targets .: target
            hashes <- tarball .: "hashes"
            hashes .: "sha256"
        )
        value

-- | Where the files of a release are in the index.
releasePath :: Text -> Version -> FilePath
releasePath name version = T.unpack name <> "/" <> prettyShow version

-- | What a file of the index holds, where it holds one.
fileIn :: PackageIndex -> FilePath -> IO (Maybe BS.ByteString)
fileIn index path = case Index.lookup (piEntries index) path of
  Just (TarFileEntry offset) ->
    withFallback Nothing . withBinaryFile (piArchive index) ReadMode $ \h -> do
      entry <- Index.hReadEntry h offset
      evaluate . force $ case Tar.entryContent entry of
        Tar.NormalFile bytes _ -> Just (BL.toStrict bytes)
        _ -> Nothing
  _ -> pure Nothing
