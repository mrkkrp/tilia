{-# LANGUAGE OverloadedStrings #-}

-- | Finding the project a file belongs to.
module Tilia.Cabal.Project
  ( Project (..),
    ProjectMarker (..),
    MalformedProject (..),
    findProject,
    cabalFilesIn,
  )
where

import Control.Monad (filterM)
import Data.Bifunctor (bimap, first)
import Data.ByteString qualified as BS
import Data.Either (fromRight)
import Data.List (isSuffixOf, sort)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Traversable (for)
import Distribution.Fields.Field
  ( Field (..),
    FieldLine (..),
    Name (..),
    fieldUniverse,
  )
import Distribution.Fields.Parser (readFields)
import Distribution.Parsec.Position (Position)
import System.Directory
  ( canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
  )
import System.FilePath (takeDirectory, takeFileName, (</>))

import Tilia.Utils (tshow, withFallback)

-- | A project, what marked it out, and its configuration.
data Project = Project
  { -- | The directory.
    projectPath :: FilePath,
    -- | What identified it.
    projectMarker :: ProjectMarker,
    -- | The configuration files @cabal@ reads in its directory and the
    -- files they import, each with its fields.
    projectConfigFiles :: [(FilePath, [Field Position])]
  }
  deriving (Eq, Show)

-- | What a project was recognised by.
data ProjectMarker
  = -- | A @cabal.project@, which names the packages.
    ProjectFile
  | -- | A @.cabal@ file, by its name: a package with no project around it.
    PackageFile FilePath
  deriving (Eq, Show)

-- | A project one of whose configuration files does not parse: its
-- directory, the file, and why.
data MalformedProject = MalformedProject FilePath FilePath Text
  deriving (Eq, Show)

-- | Walk upwards from a file or directory looking for a project, and read
-- its configuration.
findProject :: FilePath -> IO (Maybe (Either MalformedProject Project))
findProject start = do
  found <- withFallback Nothing $ do
    from <- startingDirectory =<< canonicalizePath start
    marked <- traverse markersIn (from : ancestorsOf from)
    pure (listToMaybe (concatMap fst marked <> concatMap snd marked))
  for found $ \(path, marker) -> do
    configs <- readConfigFiles path
    pure $ case traverse parsed configs of
      Left (file, why) -> Left (MalformedProject path file why)
      Right fields -> Right (Project path marker fields)
  where
    parsed (file, fields) = bimap (file,) (file,) fields
    ancestorsOf directory =
      let parent = takeDirectory directory
       in if parent == directory then [] else parent : ancestorsOf parent

    markersIn directory = withFallback ([], []) $ do
      entries <- listDirectory directory
      packages <- cabalFilesAmong directory entries
      pure
        ( [(directory, ProjectFile) | "cabal.project" `elem` entries],
          [(directory, PackageFile (takeFileName p)) | p <- take 1 packages]
        )

-- | Where a walk upwards from a path starts: the path itself if it names a
-- directory, else the directory holding it.
startingDirectory :: FilePath -> IO FilePath
startingDirectory path = do
  isDirectory <- withFallback False (doesDirectoryExist path)
  pure (if isDirectory then path else takeDirectory path)

-- | The @.cabal@ files sitting directly in a directory, in order.
cabalFilesIn :: FilePath -> IO [FilePath]
cabalFilesIn directory =
  withFallback [] (cabalFilesAmong directory =<< listDirectory directory)

-- | The @.cabal@ files among a directory's entries, in order.
cabalFilesAmong :: FilePath -> [FilePath] -> IO [FilePath]
cabalFilesAmong directory entries =
  filterM
    doesFileExist
    (fmap (directory </>) (sort (filter (".cabal" `isSuffixOf`) entries)))

-- | The configuration files @cabal@ reads in a project's directory and the
-- files they import, directly or through one another, each once, with its
-- fields or why they do not parse.
--
-- A file that cannot be read, such as an absent one or an import from a
-- URL, is passed over.
readConfigFiles :: FilePath -> IO [(FilePath, Either Text [Field Position])]
readConfigFiles directory =
  go
    Set.empty
    [ directory </> name
    | name <- ["cabal.project", "cabal.project.freeze", "cabal.project.local"]
    ]
  where
    go _ [] = pure []
    go seen (given : rest) = do
      file <- withFallback given (canonicalizePath given)
      contents <- withFallback Nothing (Just <$> BS.readFile file)
      case contents of
        Just bytes | Set.notMember file seen -> do
          let fields = first tshow (readFields bytes)
          ((file, fields) :)
            <$> go
              (Set.insert file seen)
              (importsOf file (fromRight [] fields) <> rest)
        _ -> go seen rest
    importsOf file fields =
      [ takeDirectory file </> T.unpack (T.decodeUtf8Lenient value)
      | Field (Name _ "import") [FieldLine _ value] <-
          concatMap fieldUniverse fields
      ]
