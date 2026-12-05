{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Downloading the index of Hackage and the sources of a plan's packages
-- into the package cache, where @cabal@ finds them as well.
module Tilia.Cabal.Fetch
  ( fetchIndex,
    fetchUninstalled,
    fetchUninstalledWith,
    fetchTarball,
  )
where

import Control.Exception (bracketOnError, bracket_, try)
import Control.Monad (unless, void)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Choice (Choice)
import Data.Text qualified as T
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Req
  ( GET (..),
    HttpException,
    NoReqBody (..),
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
    removeFile,
    renameFile,
  )
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO
  ( Handle,
    IOMode (ReadWriteMode),
    hClose,
    openBinaryTempFileWithDefaultPermissions,
    withBinaryFile,
  )
import Text.Read (readMaybe)

import Tilia.Cabal.Index (indexTable, unpackIndex)
import Tilia.Cabal.Plan
import Tilia.Fixity.Cache
import Tilia.Terminal.Progress (ProgressCallbacks (..), WorkUnit (..))
import Tilia.Utils (inParallel, quietly, sha256OfFile)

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
  whereAbsent . quietly () $ do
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
            replacing
              archive
              (\h -> unpackIndex compressed h progress)
              ( \unpacked -> do
                  table <- indexTable unpacked progress
                  replacing
                    (archive <> ".idx")
                    (`BS.hPut` table)
                    (const (pure True))
              )
        _ -> pure ()
    archive = repo </> "01-index.tar"
    compressed = archive <> ".gz"
    download =
      runReq defaultHttpConfig $
        reqBr
          GET
          (https "hackage.haskell.org" /: "01-index.tar.gz")
          NoReqBody
          mempty
          ( \response -> do
              progressInit progress IndexBytesDownloaded (sizeOf response)
              replacing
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
        progressUpdate progress (BS.length chunk) "01-index.tar.gz"
        copied h body

-- | Fetch the sources of a plan's packages that are neither installed nor
-- here already, unless an earlier fetch failed to bring them in.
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
  -- | Fetch a package's tarball to the path given, saying whether it did.
  (PlanPackage -> FilePath -> IO Bool) ->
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
  cache <- openCache caching =<< tokenForBuildPlan plan
  refused <- cachedFutileFetch cache
  short <- sourcesShortOf cache projectDir plan
  case [s | s@(p, _) <- short, ppName p `notElem` refused] of
    [] -> pure ()
    wanted -> do
      progressInit progress Packages (Just (length wanted))
      fetched <-
        inParallel
          ( \(p, tarball) ->
              fetch p tarball
                <* progressUpdate
                  progress
                  1
                  (ppName p <> "-" <> ppVersion p)
          )
          wanted
      let failed = [ppName p | ((p, _), False) <- zip wanted fetched]
      unless (null failed) $
        storeFutileFetch cache (refused <> failed)

-- | Download a release's tarball from Hackage to where the package cache
-- keeps it, where it hashes to what the plan expects.
fetchTarball :: PlanPackage -> FilePath -> IO Bool
fetchTarball p tarball =
  try get >>= \case
    Left (_ :: HttpException) -> pure False
    Right bytes ->
      quietly False $
        replacing tarball (`BL.hPut` bytes) $ \written -> do
          actual <- sha256OfFile written
          pure (all ((== actual) . T.toLower) (sourceHashOf p))
  where
    release = ppName p <> "-" <> ppVersion p
    get =
      runReq defaultHttpConfig . fmap responseBody $
        req
          GET
          ( https "hackage.haskell.org"
              /: "package"
              /: release
              /: (release <> ".tar.gz")
          )
          NoReqBody
          lbsResponse
          mempty

-- | Write a file by way of a temporary one beside it, moved into place
-- where it passes the check given, saying whether it was.
replacing ::
  -- | The file.
  FilePath ->
  -- | Write it.
  (Handle -> IO ()) ->
  -- | Whether what was written is good, given the path it is at.
  (FilePath -> IO Bool) ->
  IO Bool
replacing path write check = do
  createDirectoryIfMissing True directory
  bracketOnError
    ( openBinaryTempFileWithDefaultPermissions
        directory
        (takeFileName path <> ".part")
    )
    (\(temporary, h) -> hClose h >> removeFile temporary)
    ( \(temporary, h) -> do
        write h
        hClose h
        good <- check temporary
        if good
          then True <$ renameFile temporary path
          else False <$ removeFile temporary
    )
  where
    directory = takeDirectory path
