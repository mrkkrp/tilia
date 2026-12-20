{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Miscellaneous utilities.
module Tilia.Utils
  ( -- * Exceptions
    withFallback,
    attempted,

    -- * Files
    readBytes,
    readUtf8File,
    readUtf8File',
    writeUtf8File,
    writeByRename,
    pathSegmentsUnder,

    -- * Text
    tshow,
    asUtf8,
    byteOrderMark,
    blocksOf,
    spellList,

    -- * Hashing
    sha256Of,
    sha256OfFile,

    -- * Concurrency
    inParallel,
  )
where

import Control.Concurrent
  ( forkFinally,
    getNumCapabilities,
    newEmptyMVar,
    putMVar,
    takeMVar,
  )
import Control.Exception
  ( SomeAsyncException,
    bracketOnError,
    catch,
    displayException,
    fromException,
    throwIO,
    try,
  )
import Control.Monad (replicateM, unless, when, (>=>))
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Lazy qualified as BL
import Data.Char (isSpace)
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.Directory
  ( canonicalizePath,
    copyPermissions,
    doesFileExist,
    getPermissions,
    removeFile,
    renameFile,
    writable,
  )
import System.FilePath
  ( equalFilePath,
    normalise,
    splitDirectories,
    takeDirectory,
    takeFileName,
  )
import System.IO
  ( Handle,
    hClose,
    openBinaryTempFileWithDefaultPermissions,
  )
import System.IO.Error (ioeGetErrorString, mkIOError, permissionErrorType)

----------------------------------------------------------------------------
-- Exceptions

-- | Run an action, falling back on the given value if it throws, but for an
-- asynchronous exception, which is rethrown.
withFallback :: a -> IO a -> IO a
withFallback fallback action =
  action `catch` \e -> case fromException e of
    Just (_ :: SomeAsyncException) -> throwIO e
    Nothing -> pure fallback

-- | Run an action and return its result or the exception it threw rendered
-- as 'Text', but for an asynchronous exception, which is rethrown.
attempted :: IO a -> IO (Either Text a)
attempted action =
  (Right <$> action) `catch` \e -> case fromException e of
    Just (_ :: SomeAsyncException) -> throwIO e
    Nothing -> pure (Left (T.pack (displayException e)))

----------------------------------------------------------------------------
-- Files

-- | Read a file's bytes, or say why they could not be read without naming
-- the file, which whoever reports it names already.
readBytes :: FilePath -> IO (Either Text BS.ByteString)
readBytes path =
  either (Left . T.pack . ioeGetErrorString) Right <$> try (BS.readFile path)

-- | Read a file as UTF-8, leniently, if it is there and can be read.
readUtf8File :: FilePath -> IO (Maybe Text)
readUtf8File path = withFallback Nothing $ do
  there <- doesFileExist path
  if there
    then Just . T.decodeUtf8Lenient <$> BS.readFile path
    else pure Nothing

-- | Read a file as 'readUtf8File' does, but refuse invalid UTF-8 rather
-- than decode it leniently, and say why a file could not be read rather
-- than give 'Nothing'.
readUtf8File' :: FilePath -> IO (Either Text Text)
readUtf8File' = fmap (>>= asUtf8) . readBytes

-- | Write a file as UTF-8.
writeUtf8File :: FilePath -> Text -> IO ()
writeUtf8File path = BS.writeFile path . T.encodeUtf8

-- | Write a file by way of a temporary one beside it, moved into place
-- where it passes the check given, saying whether it was, following a
-- symbolic link and keeping the permissions of a file already there, which
-- must allow writing.
writeByRename ::
  -- | The file.
  FilePath ->
  -- | Write it.
  (Handle -> IO ()) ->
  -- | Whether what was written is good, given the path it is at.
  (FilePath -> IO Bool) ->
  IO Bool
writeByRename path write check = do
  target <- canonicalizePath path
  existing <- doesFileExist target
  when existing $ do
    permissions <- getPermissions target
    unless (writable permissions) . ioError $
      mkIOError permissionErrorType "" Nothing (Just target)
  bracketOnError
    ( openBinaryTempFileWithDefaultPermissions
        (takeDirectory target)
        (takeFileName target <> ".part")
    )
    (\(temporary, h) -> hClose h >> removeFile temporary)
    ( \(temporary, h) -> do
        write h
        hClose h
        when existing (copyPermissions target temporary)
        good <- check temporary
        if good
          then True <$ renameFile temporary target
          else False <$ removeFile temporary
    )

-- | A path's segments under a directory, if it is at or under it.
pathSegmentsUnder ::
  -- | The directory.
  FilePath ->
  -- | The path.
  FilePath ->
  Maybe [FilePath]
pathSegmentsUnder directory path =
  go (splitDirectories directory) (splitDirectories (normalise path))
  where
    go [] fs = Just fs
    go (d : ds) (f : fs) | equalFilePath d f = go ds fs
    go _ _ = Nothing

----------------------------------------------------------------------------
-- Text

-- | 'show' a value and take the result as 'Text'.
tshow :: Show a => a -> Text
tshow = T.pack . show

-- | Decode source as UTF-8.
asUtf8 :: BS.ByteString -> Either Text Text
asUtf8 bytes = case T.decodeUtf8' bytes of
  Right text -> Right text
  Left _ -> Left "it is not valid UTF-8"

-- | The byte order mark a text begins with, which GHC skips, if it has one,
-- and the rest of it.
byteOrderMark :: Text -> (Text, Text)
byteOrderMark t = T.splitAt (if "\xFEFF" `T.isPrefixOf` t then 1 else 0) t

-- | Group lines into blocks, each a line at the margin with the indented
-- lines under it, dropping indented lines before the first.
blocksOf :: [Text] -> [(Text, [Text])]
blocksOf = \case
  [] -> []
  l : ls
    | indented l -> blocksOf ls
    | otherwise ->
        let (under, rest) = span indented ls
         in (l, under) : blocksOf rest
  where
    indented = maybe False (isSpace . fst) . T.uncons

-- | Join items the way a sentence lists them: @a and b@, @a, b, and c@.
spellList :: [Text] -> Text
spellList items = case reverse items of
  [] -> ""
  [one] -> one
  [second, first'] -> first' <> " and " <> second
  (final : rest) -> T.intercalate ", " (reverse rest) <> ", and " <> final

----------------------------------------------------------------------------
-- Hashing

-- | The SHA-256 of a text's UTF-8 encoding, in hexadecimal.
sha256Of :: Text -> Text
sha256Of = hex . SHA256.hash . T.encodeUtf8

-- | The SHA-256 of a file, in hexadecimal.
sha256OfFile :: FilePath -> IO Text
sha256OfFile = fmap (hex . SHA256.hashlazy) . BL.readFile

-- | Bytes as lower-case hexadecimal.
hex :: BS.ByteString -> Text
hex = T.decodeUtf8Lenient . B16.encode

----------------------------------------------------------------------------
-- Concurrency

-- | Run an action over every element at once, as far as the machine allows,
-- passing on an exception it throws.
--
-- With one capability it runs in the calling thread, as one worker would
-- run it in turn anyway, so that what it costs is counted where what the
-- calling thread costs is: the benchmarks count no other thread.
inParallel :: (a -> IO b) -> [a] -> IO [b]
inParallel act xs = do
  capabilities <- getNumCapabilities
  if capabilities <= 1 then traverse act xs else spread capabilities
  where
    spread capabilities = do
      queue <- newIORef (zip [0 :: Int ..] xs)
      answers <- newIORef Map.empty
      let worker =
            atomicModifyIORef'
              queue
              (\case [] -> ([], Nothing); (y : ys) -> (ys, Just y))
              >>= \case
                Nothing -> pure ()
                Just (i, x) -> do
                  y <- act x
                  atomicModifyIORef' answers (\m -> (Map.insert i y m, ()))
                  worker
      done <- replicateM (min capabilities (length xs)) newEmptyMVar
      for_ done $ \signal -> forkFinally worker (putMVar signal)
      traverse_ (takeMVar >=> either throwIO pure) done
      Map.elems <$> readIORef answers
