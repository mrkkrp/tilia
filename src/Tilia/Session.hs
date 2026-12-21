{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RecordWildCards #-}

-- | What a run works out once, before it formats any file.
module Tilia.Session
  ( Session (..),
    AstCheck (..),
    newSession,
    Compiled (..),
    compiledSession,
    fixityNotesOf,
  )
where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Bifunctor (first)
import Data.Choice (Choice, isTrue)
import Data.IORef (IORef, newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Version (Version, versionBranch)
import Distribution.Fields (Field)
import Distribution.Parsec (Position)
import GHC.Driver.Session (OnOff (..))
import GHC.LanguageExtensions.Type (Extension)
import System.FilePath ((</>))

import Tilia.Cabal.Fetch (fetchUninstalled)
import Tilia.Cabal.Package (PackageReader, newPackageReader)
import Tilia.Cabal.PackageCache (hackageRepository)
import Tilia.Cabal.Plan
  ( getInstalledPackages,
    macrosOf,
    plannedCompiler,
    plannedFlags,
  )
import Tilia.Cabal.Project
  ( ProjectRoot (..),
    findProjectRoot,
    projectConfigFiles,
  )
import Tilia.Cabal.Solve (solvePlan)
import Tilia.Cabal.Target (packageFilesOf, projectModules)
import Tilia.Cache (openCache)
import Tilia.Cpp.Macros (Macros, versionMacros)
import Tilia.Fixity.Debug (FixityNotes)
import Tilia.Fixity.Interface (Interface)
import Tilia.Fixity.Resolver
  ( Resolver (..),
    Route (FromInterface, FromSource),
    newResolverFrom,
    newResolverVia,
  )
import Tilia.Format.Error (FormatError (..))
import Tilia.Pragma (defaultsOf)
import Tilia.Settings (Settings (..), readSettings, settingsFile)
import Tilia.Terminal.Progress (ProgressCallbacks)

-- | What a run works out once and then uses for every file.
data Session = Session
  { -- | The project.
    sessionRoot :: ProjectRoot,
    -- | The modules the project's own packages declare, each with the names
    -- of those that declare it.
    sessionOwnModules :: Map Text (Set Text),
    -- | What the project sets in its @tilia.toml@.
    sessionSettings :: Settings,
    -- | What can be asked about the modules a file imports.
    sessionResolver :: Resolver,
    -- | What the plan settles about the questions a file's conditionals
    -- ask, so that a branch it rules out is not read as part of the file.
    sessionMacros :: Macros,
    -- | What each file's package puts in force.
    sessionPackage :: PackageReader,
    -- | Whether to check AST equivalence, and in which configurations.
    sessionCheckAst :: AstCheck,
    -- | Whether to check idempotence.
    sessionCheckIdempotence :: Choice "checkIdempotence",
    -- | An account of how each file's fixities were determined, or 'Nothing'
    -- where none was asked for.
    sessionFixityNotes :: Maybe (IORef (Map FilePath FixityNotes))
  }

-- | Whether to check AST equivalence, and in which configurations of a
-- module that uses the preprocessor.
data AstCheck
  = -- | Not at all.
    NoAstCheck
  | -- | In one configuration for each branch of each conditional, as a run
    -- does.
    EachCppBranch
  | -- | In every configuration, up to as many as given, and past that in
    -- the ones varying a single conditional, once both sides have as many.
    EachCppConfiguration Int
  deriving (Eq, Show)

-- | The AST check a run makes where it is asked for one.
astCheckFor :: Choice "checkAst" -> AstCheck
astCheckFor checkAst =
  if isTrue checkAst then EachCppBranch else NoAstCheck

-- | Settle everything that does not depend on the file being formatted.
newSession ::
  -- | The project.
  ProjectRoot ->
  -- | Whether to read from and write to the cache.
  Choice "useCache" ->
  -- | Whether to download sources that are missing.
  Choice "download" ->
  -- | Check AST equivalence.
  Choice "checkAst" ->
  -- | Check idempotence.
  Choice "checkIdempotence" ->
  -- | Record how every file's fixities were settled, to be read afterwards
  -- with 'fixityNotesOf'.
  Choice "debugFixity" ->
  -- | Callbacks to report progress.
  ProgressCallbacks ->
  IO (Either FormatError Session)
newSession
  project
  caching
  downloading
  checkAst
  checkIdempotence
  debugFixity
  progress = runExceptT $ do
    let root = prPath project
    configs <- liftIO (projectConfigFiles root)
    (settings, packages, ownModules) <- fromProject project configs
    installed <- liftIO (getInstalledPackages =<< openCache caching)
    repo <- liftIO (hackageRepository configs)
    plan <-
      liftIO
        ( solvePlan
            caching
            downloading
            installed
            repo
            root
            configs
            packages
            progress
        )
    when (isTrue downloading) $
      liftIO (fetchUninstalled caching root plan progress)
    packageReader <-
      liftIO
        (newPackageReader (plannedCompiler plan) (plannedFlags plan) packages)
    resolver <-
      liftIO
        ( newResolverVia
            caching
            [FromInterface, FromSource]
            packageReader
            installed
            repo
            plan
        )
    notes <-
      if isTrue debugFixity
        then Just <$> liftIO (newIORef Map.empty)
        else pure Nothing
    pure
      Session
        { sessionRoot = project,
          sessionOwnModules = ownModules,
          sessionSettings = settings,
          sessionResolver = resolver,
          sessionMacros = macrosOf plan,
          sessionPackage = packageReader,
          sessionCheckAst = astCheckFor checkAst,
          sessionCheckIdempotence = checkIdempotence,
          sessionFixityNotes = notes
        }

-- | What compiling a file's component establishes, which a session
-- otherwise works out with a plan, the package database, and the sources
-- of dependencies.
data Compiled = Compiled
  { -- | The extensions the component puts in force, which an edition a
    -- module names adds to, as which of them its own edition brought is not
    -- known.
    compiledExtensions :: [Extension],
    -- | The version of the compiler.
    compiledWith :: Version,
    -- | The version of each package the component depends on, by name.
    compiledPackages :: Map Text Version,
    -- | The interface of a module the component can import, by name.
    compiledInterface :: Text -> IO (Maybe Interface)
  }

-- | Settle everything that does not depend on the file being formatted from
-- what compiling its component establishes, and from the project's @.cabal@
-- files which of its modules are its own.
compiledSession ::
  -- | The file.
  FilePath ->
  -- | What compiling its component establishes.
  Compiled ->
  -- | Check AST equivalence.
  Choice "checkAst" ->
  -- | Check idempotence.
  Choice "checkIdempotence" ->
  IO (Either FormatError Session)
compiledSession file Compiled{..} checkAst checkIdempotence = runExceptT $ do
  project <-
    maybe (throwE (NoProject file)) pure =<< liftIO (findProjectRoot file)
  configs <- liftIO (projectConfigFiles (prPath project))
  (settings, _, ownModules) <- fromProject project configs
  resolver <- liftIO (newResolverFrom compiledInterface)
  pure
    Session
      { sessionRoot = project,
        sessionOwnModules = ownModules,
        sessionSettings = settings,
        sessionResolver = resolver,
        sessionMacros =
          versionMacros
            (Just (numbers compiledWith))
            (fmap numbers compiledPackages),
        sessionPackage =
          \_ ->
            pure
              (Right (defaultsOf False Set.empty (On <$> compiledExtensions))),
        sessionCheckAst = astCheckFor checkAst,
        sessionCheckIdempotence = checkIdempotence,
        sessionFixityNotes = Nothing
      }
  where
    numbers = fmap toInteger . versionBranch

-- | What the run made of every file's operators, by file, empty unless the
-- session keeps an account of it.
fixityNotesOf :: Session -> IO (Map FilePath FixityNotes)
fixityNotesOf session = case sessionFixityNotes session of
  Nothing -> pure Map.empty
  Just ref -> readIORef ref

-- | What a session takes from the project itself: its settings, the
-- @.cabal@ files of its packages and the modules they declare.
fromProject ::
  -- | The project.
  ProjectRoot ->
  -- | Its configuration files, as 'projectConfigFiles' reads them.
  [(FilePath, Either Text [Field Position])] ->
  ExceptT FormatError IO (Settings, [FilePath], Map Text (Set Text))
fromProject project configs = do
  settings <-
    ExceptT
      (first (InvalidSettings (root </> settingsFile)) <$> readSettings root)
  packages <-
    ExceptT (first (NoOwnModules root) <$> packageFilesOf project configs)
  ownModules <- ExceptT (first (NoOwnModules root) <$> projectModules packages)
  pure (settings, packages, ownModules)
  where
    root = prPath project
