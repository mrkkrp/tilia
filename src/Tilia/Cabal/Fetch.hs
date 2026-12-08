{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Downloading the index of Hackage and the sources of a plan's packages
-- into the package cache, where @cabal@ finds them as well.
module Tilia.Cabal.Fetch
  ( fetchIndex,
    unpackIndex,
    fetchUninstalled,
    fetchUninstalledWith,
    fetchTarball,
    tarballUrl,
  )
where

import Codec.Compression.Zlib.Internal qualified as Zlib
import Control.Exception (bracket_, throwIO, try)
import Control.Monad (unless, void)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Choice (Choice)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Req
  ( GET (..),
    HttpException,
    NoReqBody (..),
    Scheme (Https),
    Url,
    defaultHttpConfig,
    https,
    lbsResponse,
    req,
    reqBr,
    responseBody,
    runReq,
    (/:),
  )
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
  )
import System.FilePath (takeFileName, (</>))
import System.IO
  ( Handle,
    IOMode (ReadMode, ReadWriteMode),
    hFileSize,
    withBinaryFile,
  )
import Text.Read (readMaybe)

import Tilia.Cabal.Index (indexTable)
import Tilia.Cabal.PackageCache (indexArchiveFile, indexTableFile)
import Tilia.Cabal.Plan
import Tilia.Cache (openCache)
import Tilia.Terminal.Progress (ProgressCallbacks (..), WorkUnit (..))
import Tilia.Utils (inParallel, sha256OfFile, withFallback, writeByRename)

-- | Download the index of Hackage into a repository's directory of the
-- package cache where it holds none, as @cabal update@ does, unpacked and
-- with the table of its entries beside it.
--
-- The lock hackage-security takes on the directory is held throughout, so
-- that a @cabal update@ never writes there at the same time, and the table
-- is in place before the archive it is of.
fetchIndex ::
  -- | The repository's directory in the package cache.
  FilePath ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO ()
fetchIndex repo progress =
  whereAbsent . withFallback () $ do
    createDirectoryIfMissing True repo
    withBinaryFile (repo </> "hackage-security-lock") ReadWriteMode $ \lock ->
      bracket_
        (hLock lock ExclusiveLock)
        (hUnlock lock)
        (whereAbsent fetch)
  where
    whereAbsent act = doesFileExist archive >>= (`unless` act)
    fetch =
      (try download :: IO (Either HttpException Bool)) >>= \case
        Right True ->
          void $
            writeByRename
              archive
              (\h -> unpackIndex compressed h progress)
              ( \unpacked -> do
                  table <- indexTable unpacked progress
                  writeByRename
                    (repo </> indexTableFile)
                    (`BS.hPut` table)
                    (const (pure True))
              )
        _ -> pure ()
    archive = repo </> indexArchiveFile
    compressed = repo </> gzipped
    gzipped = indexArchiveFile <> ".gz"
    download =
      runReq defaultHttpConfig $
        reqBr
          GET
          (hackage /: T.pack gzipped)
          NoReqBody
          mempty
          ( \response -> do
              progressInit progress IndexBytesDownloaded (sizeOf response)
              writeByRename
                compressed
                (`copied` HTTP.responseBody response)
                (const (pure True))
          )
    sizeOf response =
      readMaybe . BS8.unpack
        =<< lookup "Content-Length" (HTTP.responseHeaders response)
    copied h body = do
      chunk <- HTTP.brRead body
      unless (BS.null chunk) $ do
        BS.hPut h chunk
        progressUpdate progress (BS.length chunk) (T.pack gzipped)
        copied h body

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

-- | Fetch the sources of a plan's packages that are neither installed nor
-- already present.
fetchUninstalled ::
  -- | Whether to use the cache.
  Choice "useCache" ->
  -- | The project the plan is for.
  FilePath ->
  -- | The plan.
  BuildPlan ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO ()
fetchUninstalled = fetchUninstalledWith fetchTarball

-- | 'fetchUninstalled', given how to fetch a package's tarball to where it
-- goes.
fetchUninstalledWith ::
  -- | Fetch a package's tarball to the path given.
  (PlanPackage -> FilePath -> IO ()) ->
  -- | Whether to use the cache.
  Choice "useCache" ->
  -- | The project the plan is for.
  FilePath ->
  -- | The plan.
  BuildPlan ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO ()
fetchUninstalledWith fetch caching projectDir plan progress = do
  cache <- openCache caching
  short <- sourcesShortOf cache projectDir plan
  unless (null short) $ do
    progressInit progress Packages (Just (length short))
    void $
      inParallel
        ( \(p, tarball) ->
            fetch p tarball
              <* progressUpdate progress 1 (ppName p <> "-" <> ppVersion p)
        )
        short

-- | Download a release's tarball from Hackage to where the package cache
-- keeps it, where it hashes to what the plan expects.
fetchTarball :: PlanPackage -> FilePath -> IO ()
fetchTarball p tarball =
  try get >>= \case
    Left (_ :: HttpException) -> pure ()
    Right bytes ->
      withFallback () . void $
        writeByRename tarball (`BL.hPut` bytes) $ \written -> do
          actual <- sha256OfFile written
          pure (all ((== actual) . T.toLower) (sourceHashOf p))
  where
    release = ppName p <> "-" <> ppVersion p
    get =
      runReq defaultHttpConfig . fmap responseBody $
        req GET (tarballUrl release) NoReqBody lbsResponse mempty

-- | Where Hackage serves the tarball of a release, such as @foo-1.0@.
tarballUrl :: Text -> Url 'Https
tarballUrl release = hackage /: "package" /: release /: (release <> ".tar.gz")

-- | Where Hackage is.
hackage :: Url 'Https
hackage = https "hackage.haskell.org"
