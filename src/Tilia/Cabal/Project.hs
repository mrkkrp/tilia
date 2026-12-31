{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Locating and reading Cabal project files.
module Tilia.Cabal.Project
  ( Project (..),
    ProjectMarker (..),
    MalformedProject (..),
    ProjectProblem (..),
    describeProjectProblem,
    findProject,
    cabalFilesIn,
  )
where

import Control.Monad (filterM)
import Data.Bifunctor (bimap, first)
import Data.ByteString qualified as BS
import Data.Either (fromRight)
import Data.List (isPrefixOf, isSuffixOf, sort, tails)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Traversable (for)
import Distribution.CabalSpecVersion (cabalSpecLatest)
import Distribution.FieldGrammar.Parsec (runFieldParser)
import Distribution.Fields.Field
  ( Field (..),
    FieldLine (..),
    Name (..),
    fieldUniverse,
  )
import Distribution.Fields.ParseResult (runParseResult)
import Distribution.Fields.Parser (readFields)
import Distribution.Parsec (parsecLeadingOptCommaList, parsecToken)
import Distribution.Parsec.Position (Position)
import System.Directory
  ( canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
  )
import System.FilePath
  ( splitDirectories,
    takeDirectory,
    takeFileName,
    (</>),
  )

import Tilia.Toml (tiliaTomlFile)
import Tilia.Utils (tshow, withFallback)

-- | A project, what marked it out, its configuration and its packages.
data Project = Project
  { -- | The directory.
    projectPath :: FilePath,
    -- | What identified it.
    projectMarker :: ProjectMarker,
    -- | The configuration files @cabal@ reads in its directory and the
    -- files they import, each with its fields.
    projectConfigFiles :: [(FilePath, [Field Position])],
    -- | The @.cabal@ files of its packages.
    projectPackages :: [FilePath]
  }
  deriving (Eq, Show)

-- | What a project was recognised by.
data ProjectMarker
  = -- | A @cabal.project@, which names the packages.
    ProjectFile
  | -- | A @.cabal@ file, by its name: a package with no project around it
    -- or with a @tilia.toml@ beside it.
    PackageFile FilePath
  | -- | A @tilia.toml@ with no Cabal file beside it: a project of no packages.
    TiliaTomlFile
  deriving (Eq, Show)

-- | A project that could not be read correctly: its directory, and why.
data MalformedProject = MalformedProject FilePath ProjectProblem
  deriving (Eq, Show)

-- | Why a project could not be read.
data ProjectProblem
  = -- | A @cabal.project@ naming packages, none of which could be found.
    NoPackages FilePath
  | -- | A project configuration file that does not parse, and why.
    ProjectDoesNotParse FilePath Text
  deriving (Eq, Show)

-- | Say what went wrong.
describeProjectProblem :: ProjectProblem -> Text
describeProjectProblem = \case
  NoPackages file ->
    T.pack file <> " names no packages that exist"
  ProjectDoesNotParse file why ->
    T.pack file <> " does not parse:" <> foldMap ("\n  " <>) (T.lines why)

-- | Walk upwards from a file or directory to the nearest directory holding
-- a @tilia.toml@ or a @cabal.project@, or else a @.cabal@ file, and read
-- the project there: its configuration and its packages.
findProject :: FilePath -> IO (Maybe (Either MalformedProject Project))
findProject start = do
  found <- withFallback Nothing $ do
    from <- startingDirectory =<< canonicalizePath start
    marked <- traverse markersIn (from : ancestorsOf from)
    pure (listToMaybe (concatMap fst marked <> concatMap snd marked))
  for found $ \(path, marker) -> do
    configs <- readConfigFiles path
    case traverse parsed configs of
      Left (file, why) ->
        pure (Left (MalformedProject path (ProjectDoesNotParse file why)))
      Right fields ->
        bimap (MalformedProject path) (Project path marker fields)
          <$> packageFilesOf path marker fields
  where
    parsed (file, fields) = bimap (file,) (file,) fields
    ancestorsOf directory =
      let parent = takeDirectory directory
       in if parent == directory then [] else parent : ancestorsOf parent

    markersIn directory = withFallback ([], []) $ do
      entries <- listDirectory directory
      packages <- cabalFilesAmong directory entries
      let package = [PackageFile (takeFileName p) | p <- take 1 packages]
          settled
            | "cabal.project" `elem` entries = [ProjectFile]
            | tiliaTomlFile `elem` entries = take 1 (package <> [TiliaTomlFile])
            | otherwise = []
      pure ((directory,) <$> settled, (directory,) <$> package)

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

-- | The @.cabal@ files the project is made of, or that its configuration
-- files name none.
--
-- Its configuration files name them, possibly through globs, and where the
-- walk upwards found a @.cabal@ file rather than a @cabal.project@, that
-- file is one of them too. A project a lone @tilia.toml@ marks out has none.
packageFilesOf ::
  -- | The project's directory.
  FilePath ->
  -- | What identified it.
  ProjectMarker ->
  -- | Its configuration files, each with its fields.
  [(FilePath, [Field Position])] ->
  IO (Either ProjectProblem [FilePath])
packageFilesOf root marker configs = do
  found <-
    traverse
      (packageToCabalFile root)
      (concatMap (packagesInProjectConfig . snd) configs)
  pure $ case Set.toList (Set.fromList (marked <> concat found)) of
    [] | Just markerFile <- packagesWanted -> Left (NoPackages markerFile)
    files -> Right files
  where
    (marked, packagesWanted) = case marker of
      PackageFile named -> ([root </> named], Just (root </> named))
      ProjectFile -> ([], Just (root </> "cabal.project"))
      TiliaTomlFile -> ([], Nothing)

-- | The entries of a project configuration file's @packages@ and
-- @optional-packages@ fields, read with the parser @cabal@ reads them with,
-- and none from a field it cannot read.
packagesInProjectConfig :: [Field Position] -> [Text]
packagesInProjectConfig = concatMap $ \case
  Field (Name position name) ls
    | name `elem` ["packages", "optional-packages"] ->
        either (const []) (fmap T.pack) . snd . runParseResult $
          runFieldParser
            position
            (parsecLeadingOptCommaList parsecToken)
            cabalSpecLatest
            ls
    | otherwise -> []
  Section _ _ inner -> packagesInProjectConfig inner

-- | Turn one entry of a @packages@ field into the @.cabal@ files it names.
packageToCabalFile :: FilePath -> Text -> IO [FilePath]
packageToCabalFile root entry = do
  paths <- packageGlobToCabalFiles root (splitDirectories (T.unpack entry))
  concat <$> traverse asPackage paths
  where
    asPackage path
      | ".cabal" `isSuffixOf` path = do
          there <- withFallback False (doesFileExist path)
          pure [path | there]
      | otherwise = cabalFilesIn path

-- | Resolve a path whose components may contain @*@, or be @**@, which
-- stands for any number of directories.
packageGlobToCabalFiles :: FilePath -> [String] -> IO [FilePath]
packageGlobToCabalFiles here = \case
  [] -> pure [here]
  ("." : rest) -> packageGlobToCabalFiles here rest
  components@("**" : rest) ->
    (<>)
      <$> packageGlobToCabalFiles here rest
      <*> entriesMatching (const True) components
  (component : rest)
    | '*' `elem` component -> entriesMatching (globMatching component) rest
    | otherwise -> packageGlobToCabalFiles (here </> component) rest
  where
    entriesMatching matching rest = do
      entries <- withFallback [] (listDirectory here)
      concat
        <$> traverse
          (\e -> packageGlobToCabalFiles (here </> e) rest)
          (sort (filter matching entries))

-- | Does a name match a pattern with @*@ in it?
globMatching :: String -> String -> Bool
globMatching pattern name = case break (== '*') pattern of
  (before, []) -> before == name
  (before, _ : after) ->
    before `isPrefixOf` name
      && any (globMatching after) (tails (drop (length before) name))
