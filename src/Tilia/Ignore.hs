{-# LANGUAGE OverloadedStrings #-}

-- | @.tiliaignore@ files.
module Tilia.Ignore
  ( IgnoreFile,
    parseIgnoreFile,
    isIgnored,
    isIgnoredInProject,
    withoutIgnored,
  )
where

import Data.List (inits, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (canonicalizePath)
import System.FilePath (joinPath, (</>))

import Tilia.Pattern (Pattern, matches, parsePattern, patNegated)
import Tilia.Utils
  ( byteOrderMark,
    pathSegmentsUnder,
    readUtf8File,
    withFallback,
  )

-- | The patterns of one ignore file, in the order they are written.
newtype IgnoreFile = IgnoreFile [Pattern]

-- | Read an ignore file, past the byte order mark it may begin with, as Git
-- does.
parseIgnoreFile :: Text -> IgnoreFile
parseIgnoreFile =
  IgnoreFile
    . mapMaybe (parsePattern . T.unpack . withoutReturn)
    . T.lines
    . snd
    . byteOrderMark
  where
    withoutReturn = T.dropWhileEnd (== '\r')

-- | Whether a file is ignored.
isIgnored ::
  -- | The ignore files found in the directories above it, each by its
  -- directory's segments relative to the project root.
  Map [FilePath] IgnoreFile ->
  -- | The file, as segments relative to the project root.
  [FilePath] ->
  Bool
isIgnored files path =
  any (\n -> excluded (take n path) True) [1 .. length path - 1]
    || excluded path False
  where
    excluded entry isDirectory =
      last
        ( False
            : [ not (patNegated p)
              | (directory, rest@(_ : _)) <- zip (inits entry) (tails entry),
                Just (IgnoreFile ps) <- [Map.lookup directory files],
                p <- ps,
                matches p rest isDirectory
              ]
        )

-- | Whether the @.tiliaignore@ files of a project ignore a file, which need
-- not exist.
isIgnoredInProject ::
  -- | The project root, canonical.
  FilePath ->
  -- | The file.
  FilePath ->
  IO Bool
isIgnoredInProject root path = withFallback False $ do
  file <- canonicalizePath path
  null <$> withoutIgnored root [file]

-- | The files the @.tiliaignore@ files of a project do not ignore, in the
-- order given.
withoutIgnored ::
  -- | The project root, canonical.
  FilePath ->
  -- | The files, canonical.
  [FilePath] ->
  IO [FilePath]
withoutIgnored root files = do
  ignoreFiles <- ignoreFilesAbove root (Map.elems below)
  pure
    [ file
    | file <- files,
      maybe True (not . isIgnored ignoreFiles) (Map.lookup file below)
    ]
  where
    below =
      Map.fromList
        [(file, b) | file <- files, Just b <- [pathSegmentsUnder root file]]

-- | The @.tiliaignore@ files in the project root and in every directory
-- between it and the given files, each by its directory's segments relative
-- to the root.
ignoreFilesAbove ::
  -- | The project root.
  FilePath ->
  -- | The files, as segments relative to the project root.
  [[FilePath]] ->
  IO (Map [FilePath] IgnoreFile)
ignoreFilesAbove root paths =
  Map.fromList . catMaybes <$> traverse read' (Set.toList directories)
  where
    directories =
      Set.fromList [take n path | path <- paths, n <- [0 .. length path - 1]]
    read' directory =
      fmap ((directory,) . parseIgnoreFile)
        <$> readUtf8File (joinPath (root : directory) </> ".tiliaignore")
