{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | On-disk caching.
module Tilia.Cache
  ( WithPlanToken (..),
    Cache,
    PlanToken (..),
    openCache,
    openCacheWithPlanToken,
    cachePlanToken,
    withCache,
    readCacheFile,
    writeCacheFile,
  )
where

import Control.Exception (bracketOnError)
import Data.ByteString qualified as BS
import Data.Choice (Choice, isFalse)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.Directory
  ( XdgDirectory (XdgCache),
    createDirectoryIfMissing,
    getXdgDirectory,
    removeFile,
    renameFile,
  )
import System.FilePath (joinPath, takeDirectory, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)

import Tilia.Utils (readUtf8File, withFallback)

-- | Whether a cache is kept together with a 'PlanToken'.
data WithPlanToken = WithPlanToken | WithoutPlanToken

-- | The cache abstraction.
data Cache (t :: WithPlanToken) where
  Cache :: Maybe FilePath -> Cache 'WithoutPlanToken
  CacheWithPlanToken :: Maybe FilePath -> PlanToken -> Cache 'WithPlanToken

-- | A token that is unique to this plan and environment. It is needed in
-- order to be able to cache the expensive class of lookup failures that are
-- related to chasing module re-export chains. Rather than track what each
-- failure leaned on, all of them are tied to the plan and the environment
-- as a whole.
newtype PlanToken = PlanToken Text
  deriving (Eq, Show)

-- | The versions of Tilia and of the parser, which name the directory of
-- the cache, since every answer kept in it depends on both.
cacheVersion :: FilePath
cacheVersion = VERSION_tilia <> "-" <> VERSION_ghc_lib_parser

-- | Open a cache.
openCache ::
  -- | Whether to use the cache.
  Choice "useCache" ->
  IO (Cache 'WithoutPlanToken)
openCache use = Cache <$> cacheRoot use

-- | Open a cache indexed by a 'PlanToken'.
openCacheWithPlanToken ::
  -- | Whether to use the cache.
  Choice "useCache" ->
  -- | The token.
  PlanToken ->
  IO (Cache 'WithPlanToken)
openCacheWithPlanToken use token =
  (`CacheWithPlanToken` token) <$> cacheRoot use

-- | The directory of the cache, created if needed, or 'Nothing' if the
-- cache is not to be used or there is nowhere to write.
cacheRoot :: Choice "useCache" -> IO (Maybe FilePath)
cacheRoot use
  | isFalse use = pure Nothing
  | otherwise = withFallback Nothing $ do
      root <- (</> cacheVersion) <$> getXdgDirectory XdgCache "tilia"
      createDirectoryIfMissing True root
      pure (Just root)

-- | The token a cache is kept together with.
cachePlanToken :: Cache 'WithPlanToken -> Text
cachePlanToken (CacheWithPlanToken _ (PlanToken token)) = token

-- | Perform a cacheable operation.
withCache ::
  -- | Recall the answer.
  IO (Maybe a) ->
  -- | Remember one.
  (a -> IO ()) ->
  -- | Work the answer out.
  IO a ->
  IO a
withCache recall remember work =
  recall >>= \case
    Just answer -> pure answer
    Nothing -> do
      answer <- work
      remember answer
      pure answer

-- | Read and parse a file of the cache, or 'Nothing' where there is none to
-- read.
readCacheFile ::
  -- | The cache.
  Cache t ->
  -- | The path segments of the file under the cache's directory.
  [Text] ->
  -- | Parse what the file holds.
  (Text -> a) ->
  IO (Maybe a)
readCacheFile cache segments parse = case at cache segments of
  Nothing -> pure Nothing
  Just file -> fmap parse <$> readUtf8File file

-- | Write a file of the cache via a temporary file of this write's own and
-- a rename, making the directory if need be.
writeCacheFile ::
  -- | The cache.
  Cache t ->
  -- | The path segments of the file under the cache's directory.
  [Text] ->
  -- | What the file is to hold.
  Text ->
  IO ()
writeCacheFile cache segments contents = case at cache segments of
  Nothing -> pure ()
  Just file -> withFallback () $ do
    let directory = takeDirectory file
    createDirectoryIfMissing True directory
    bracketOnError
      (openBinaryTempFile directory (takeFileName file <> ".tmp"))
      (\(temporary, h) -> hClose h >> removeFile temporary)
      ( \(temporary, h) -> do
          BS.hPut h (T.encodeUtf8 contents)
          hClose h
          renameFile temporary file
      )

-- | Where the cache keeps the file the path segments name, or 'Nothing' if
-- it is kept nowhere.
at :: Cache t -> [Text] -> Maybe FilePath
at cache segments =
  under <$> case cache of
    Cache root -> root
    CacheWithPlanToken root _ -> root
  where
    under root = root </> joinPath (fmap T.unpack segments)
