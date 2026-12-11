{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Helper functions for working with caches Tilia maintains.
module Tilia.Fixity.Cache
  ( withCachedModules,
    withCachedExports,
    withCachedSummaries,
    withCachedDatabases,
    withCachedPlan,
  )
where

import Control.Monad (join)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (getModificationTime)

import Tilia.Cache
import Tilia.Fixity (Exports)
import Tilia.Fixity.Cache.Format.Databases
import Tilia.Fixity.Cache.Format.Exports
import Tilia.Fixity.Cache.Format.Summaries
import Tilia.Fixity.Source (ModuleSummary)
import Tilia.PackageDb (Installed (..))
import Tilia.Utils (sha256Of, withFallback)

-- | Work out the modules a package holds, with caching.
withCachedModules ::
  -- | The cache.
  Cache t ->
  -- | The package. Opaque here.
  Text ->
  -- | Work the modules out, if they can be.
  IO (Maybe [Text]) ->
  IO (Maybe [Text])
withCachedModules cache package =
  withCache (fmap Just <$> recall) (traverse_ store)
  where
    recall = readCacheFile cache file (filter (not . T.null) . T.lines)
    store = writeCacheFile cache file . T.unlines
    file = ["modules", package]

-- | Read a module's exports with caching.
withCachedExports ::
  -- | The cache.
  Cache 'WithPlanToken ->
  -- | The package the module belongs to. Opaque here.
  Text ->
  -- | The module, by its full dotted name.
  Text ->
  -- | Read the module, if it can be read.
  IO (Maybe Exports) ->
  IO (Maybe Exports)
withCachedExports cache package modName =
  withCache (fmap Just <$> recall) (traverse_ store)
  where
    recall = join <$> readCacheFile cache file (parseExports token)
    store = writeCacheFile cache file . renderExports token
    token = cachePlanToken cache
    file = ["exports", package, modName]

-- | Summarize one of the project's own modules, with caching.
withCachedSummaries ::
  -- | The cache.
  Cache t ->
  -- | Which module, by a name for its file.
  Text ->
  -- | What it is read from: its text and the settings it is read with.
  Text ->
  -- | Work out what it says, 'Nothing' where none of its configurations
  -- parses.
  IO (Maybe (NonEmpty ModuleSummary)) ->
  IO (Maybe (NonEmpty ModuleSummary))
withCachedSummaries cache key stamp = withCache recall store
  where
    recall =
      fmap join . readCacheFile cache file $ \contents ->
        case T.lines contents of
          (header : rest) | header == stamp -> parseSummaries rest
          _ -> Nothing
    store summaries =
      writeCacheFile cache file . T.unlines $
        stamp : renderSummaries summaries
    file = ["summaries", key]

-- | Find out what the compiler can see, with caching.
withCachedDatabases ::
  -- | The cache.
  Cache t ->
  -- | The compiler, by its identity.
  Text ->
  -- | Find out what it can see.
  IO Installed ->
  IO Installed
withCachedDatabases cache compiler = withCache recall store
  where
    recall =
      withFallback Nothing $
        (join <$> readCacheFile cache file parseDatabases) >>= \case
          Just (stamps, found) | not (null stamps) -> do
            still <- traverse unchanged (zip (installedDatabases found) stamps)
            pure (if and still then Just found else Nothing)
          _ -> pure Nothing
    unchanged (path, stamp) = withFallback False ((== stamp) <$> stampOf path)
    store found
      | null databases = pure ()
      | otherwise = withFallback () $ do
          stamps <- traverse stampOf databases
          writeCacheFile cache file (renderDatabases stamps found)
      where
        databases = installedDatabases found
    stampOf path =
      T.pack . formatTime defaultTimeLocale "%s%Q" <$> getModificationTime path
    file = ["databases", T.take 16 (sha256Of compiler)]

-- | Solve a plan for a project, with caching.
withCachedPlan ::
  -- | The cache.
  Cache t ->
  -- | The project, by its directory.
  FilePath ->
  -- | What the plan is solved from.
  Text ->
  -- | Parse a plan's lines.
  ([Text] -> Maybe a) ->
  -- | Render a plan as lines.
  (a -> [Text]) ->
  -- | Solve the plan.
  IO a ->
  IO a
withCachedPlan cache project stamp parse render =
  withCache ((>>= parse) <$> recall) (store . render)
  where
    recall =
      fmap join . readCacheFile cache file $ \contents ->
        case T.lines contents of
          header : rest | header == stamp -> Just rest
          _ -> Nothing
    store = writeCacheFile cache file . T.unlines . (stamp :)
    file = ["plans", T.take 16 (sha256Of (T.pack project))]
