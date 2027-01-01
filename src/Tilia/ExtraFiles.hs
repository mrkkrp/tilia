{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The files a project formats besides the modules its components declare,
-- which the @[extra-formattable-files]@ table of its @tilia.toml@ lists.
module Tilia.ExtraFiles
  ( ScriptType (..),
    extraFilesIn,
    listedExtraFiles,
  )
where

import Control.Monad (filterM)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Distribution.PackageDescription (BuildInfo)
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    listDirectory,
    pathIsSymbolicLink,
  )
import System.FilePath (joinPath, takeExtension, (</>))
import Toml.Semantics (Table' (..), Value' (..))
import Toml.Syntax (Position (..))

import Tilia.Cabal.Package
  ( Adopter (..),
    Kind (Setup),
    sourceExtensions,
  )
import Tilia.Cabal.Script (readCabalScriptBuildInfo)
import Tilia.Cabal.Target
  ( Component (..),
    parseTarget,
    spellComponent,
    targetSelectsComponent,
  )
import Tilia.Format.Error (FormatError (..))
import Tilia.Ignore (Ignored, withoutIgnored)
import Tilia.Literate (markdownExtensions)
import Tilia.Pattern
  ( Pattern,
    patternBase,
    patternExtension,
    readPattern,
    selects,
  )
import Tilia.Stack.Script (readStackScriptBuildInfo)
import Tilia.Toml (TiliaTomlProblem (..))
import Tilia.Utils (pathSegmentsUnder, tshow, withFallback)

-- | A type of script, by the header it names what it is built with in.
data ScriptType
  = -- | A cabal script, with a @{- cabal: … -}@ block.
    CabalScript
  | -- | A stack script, with a @stack@ comment after its shebang.
    StackScript

-- | The table of a @tilia.toml@ the files are listed in.
extraFilesTable :: Text
extraFilesTable = "extra-formattable-files"

-- | The entries of the table in what a project's @tilia.toml@ holds, in the
-- order written: each pattern with what adopts the files it selects.
extraFilesIn ::
  -- | The project's components.
  [Component] ->
  -- | What the project's @tilia.toml@ holds, where it has one.
  Maybe (Table' Position) ->
  Either TiliaTomlProblem [(Pattern, Adopter ScriptType)]
extraFilesIn components toml =
  case [(p, key) | (key, (p, Table'{})) <- top, key /= extraFilesTable] of
    (p, key) : _ ->
      Left (TiliaTomlMalformed (posLine p) ("there is no table " <> key))
    [] ->
      traverse
        (entryOf components)
        [ entry
        | (key, (_, Table' _ (MkTable entries))) <- top,
          key == extraFilesTable,
          entry <- inOrder entries
        ]
  where
    top = maybe [] (\(MkTable table) -> inOrder table) toml
    inOrder = sortOn (posIndex . fst . snd) . Map.toList

-- | An entry's pattern with what its value names: @cabal-script@,
-- @stack-script@, @runghc-script@, or one component of the project, written
-- as a target, which adopts the files.
entryOf ::
  -- | The project's components.
  [Component] ->
  -- | The entry.
  (Text, (Position, Value' Position)) ->
  Either TiliaTomlProblem (Pattern, Adopter ScriptType)
entryOf components (key, (position, value)) = do
  p <-
    maybe
      (malformed (key <> " is not a pattern of files"))
      Right
      (readPattern key)
  written <- case value of
    Text' _ t -> Right t
    _ ->
      malformed $
        key
          <> " takes cabal-script, stack-script, runghc-script or a\
             \ component, written as a target"
  case written of
    "cabal-script" -> Right (p, CustomBuildInfo CabalScript)
    "stack-script" -> Right (p, CustomBuildInfo StackScript)
    "runghc-script" -> Right (p, CompilerDefaults)
    _ -> do
      target <- first malformedAt (parseTarget (T.unpack written))
      case filter (selected target) components of
        [c] ->
          Right
            ( p,
              AdoptingComponent
                (componentCabalFile c)
                (componentKind c)
                (componentName c)
            )
        [] -> malformed (written <> " names no component of the project")
        cs ->
          malformed $
            written
              <> " names "
              <> tshow (length cs)
              <> " components rather than one: "
              <> T.intercalate ", " (fmap spellComponent cs)
  where
    malformed = Left . malformedAt
    malformedAt = TiliaTomlMalformed (posLine position)
    selected target c =
      componentKind c /= Setup && targetSelectsComponent target c

-- | Every Haskell source file the entries select under a project's
-- directory, and every Markdown file a pattern that names Markdown files
-- selects, less those the project ignores, with what the last entry that
-- selects it names, a script's header read.
listedExtraFiles ::
  -- | The project's directory.
  FilePath ->
  -- | What the project ignores.
  Ignored ->
  -- | The entries.
  [(Pattern, Adopter ScriptType)] ->
  IO (Either FormatError (Map FilePath (Adopter BuildInfo)))
listedExtraFiles root ignored entries = do
  found <-
    concat
      <$> traverse
        (formattableFilesUnder . joinPath . (root :))
        (nubOrd (fmap (patternBase . fst) entries))
  files <- withoutIgnored ignored (nubOrd found)
  runExceptT . fmap Map.fromList $
    sequence
      [ (file,) <$> traverse (ownHeader file) adopter
      | file <- files,
        Just adopter <- [entryFor file]
      ]
  where
    entryFor file = do
      segments <- pathSegmentsUnder root file
      listToMaybe
        [ a
        | (p, a) <- reverse entries,
          selects p segments,
          takeExtension file `elem` sourceExtensions
            || patternExtension p == Just (takeExtension file)
        ]
    ownHeader file script =
      ExceptT $
        first (NoPackage file) <$> case script of
          CabalScript -> readCabalScriptBuildInfo file
          StackScript -> readStackScriptBuildInfo file

-- | Every Haskell source and Markdown file at or under a path, past
-- directories whose names begin with a dot, @dist-newstyle@, and links to
-- directories.
formattableFilesUnder :: FilePath -> IO [FilePath]
formattableFilesUnder path =
  withFallback False (doesDirectoryExist path) >>= \case
    False -> do
      isFile <- withFallback False (doesFileExist path)
      pure
        [ path
        | isFile,
          takeExtension path `elem` (sourceExtensions <> markdownExtensions)
        ]
    True -> do
      entries <- withFallback [] (listDirectory path)
      below <- filterM descended (fmap (path </>) (filter visited entries))
      concat <$> traverse formattableFilesUnder below
  where
    visited = \case
      '.' : _ -> False
      name -> name /= "dist-newstyle"
    descended entry = do
      link <- withFallback True (pathIsSymbolicLink entry)
      directory <- withFallback False (doesDirectoryExist entry)
      pure (not (link && directory))
