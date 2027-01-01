{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a project ignores, as its @.tiliaignore@ files say.
module Tilia.Ignore
  ( Ignored,
    newIgnored,
    nothingIgnored,
    ignores,
    withoutIgnored,
  )
where

import Control.Monad (filterM)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (inits, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (canonicalizePath)
import System.FilePath (joinPath, (</>))

import Tilia.Pattern (Pattern, matches, readPattern)
import Tilia.Utils
  ( byteOrderMark,
    pathSegmentsUnder,
    readUtf8File,
    withFallback,
  )

-- | The patterns of one ignore file, in the order they are written, each
-- with whether it excludes what it matches rather than re-including it.
newtype IgnoreFile = IgnoreFile [(Bool, Pattern)]

-- | Read an ignore file, past the byte order mark it may begin with, as Git
-- does.
parseIgnoreFile :: Text -> IgnoreFile
parseIgnoreFile =
  IgnoreFile
    . mapMaybe (ruleOf . withoutReturn)
    . T.lines
    . snd
    . byteOrderMark
  where
    withoutReturn = T.dropWhileEnd (== '\r')
    ruleOf line = case T.stripPrefix "!" line of
      Just rest -> (False,) <$> readPattern rest
      Nothing -> (True,) <$> readPattern line

-- | Whether a file is ignored.
isIgnoredByFilesAbove ::
  -- | The ignore files found in the directories above it, each by its
  -- directory's segments relative to the project root.
  Map [FilePath] IgnoreFile ->
  -- | The file, as segments relative to the project root.
  [FilePath] ->
  Bool
isIgnoredByFilesAbove files path =
  any (\n -> excluded (take n path) True) [1 .. length path - 1]
    || excluded path False
  where
    excluded entry isDirectory =
      last
        ( False
            : [ excludes
              | (directory, rest@(_ : _)) <- zip (inits entry) (tails entry),
                Just (IgnoreFile ps) <- [Map.lookup directory files],
                (excludes, p) <- ps,
                matches p rest isDirectory
              ]
        )

-- | What a project ignores, its @.tiliaignore@ files each read the first
-- time a file under it is asked about, and kept for the rest of the run.
newtype Ignored = Ignored (FilePath -> IO Bool)

-- | What the @.tiliaignore@ files of a project ignore.
newIgnored ::
  -- | The project root, canonical.
  FilePath ->
  IO Ignored
newIgnored root = do
  known <- newIORef Map.empty
  let ignoreFileIn directory =
        Map.lookup directory <$> readIORef known >>= \case
          Just found -> pure found
          Nothing -> do
            found <-
              fmap parseIgnoreFile
                <$> readUtf8File
                  (joinPath (root : directory) </> ".tiliaignore")
            atomicModifyIORef' known ((,()) . Map.insert directory found)
            pure found
  pure . Ignored $ \file -> case pathSegmentsUnder root file of
    Nothing -> pure False
    Just path -> do
      found <-
        traverse
          (\directory -> fmap (directory,) <$> ignoreFileIn directory)
          [take n path | n <- [0 .. length path - 1]]
      pure (isIgnoredByFilesAbove (Map.fromList (catMaybes found)) path)

-- | What ignores nothing.
nothingIgnored :: Ignored
nothingIgnored = Ignored (const (pure False))

-- | Whether a project ignores a file, which need not exist.
ignores ::
  -- | What the project ignores.
  Ignored ->
  -- | The file.
  FilePath ->
  IO Bool
ignores (Ignored ignored) path =
  withFallback False (ignored =<< canonicalizePath path)

-- | The files a project does not ignore, in the order given.
withoutIgnored ::
  -- | What the project ignores.
  Ignored ->
  -- | The files, canonical.
  [FilePath] ->
  IO [FilePath]
withoutIgnored (Ignored ignored) = filterM (fmap not . ignored)
