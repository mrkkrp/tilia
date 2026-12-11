{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Helpers several specs share.
module Tilia.TestUtils
  ( withEnvironment,
    withStreams,
    withFiles,
    withBytes,
    withIndex,
    described,
    cabalHeader,
    recording,
    indexArchive,
    withOpsProject,
    installedPlanned,
    switchedOn,
    underAsciiLocale,
    settingsToTest,
    withEachSettings,
    indentedBy,
    ghc2021Defaults,
    decline,
    failure,
    parsed,
    parses,
    commentsIn,
    haskellFilesIn,
    unreadOnly,
    inBothNamespaces,
    shownHeader,
    inM,
    fingerprint,
    routedResolver,

    -- * Configurations, enumerated
    leaves,
    linearLeaves,
  )
where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Control.Exception (bracket)
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (ord)
import Data.Choice (pattern Do)
import Data.Either (isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Word (Word64)
import Distribution.PackageDescription (GenericPackageDescription)
import GHC.Driver.Session qualified as GHC
import GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory
  ( canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    listDirectory,
  )
import System.Environment (lookupEnv)
import System.Environment.Blank (setEnv, unsetEnv)
import System.FilePath (takeBaseName, takeDirectory, takeExtension, (</>))
import System.IO (Handle, hClose, mkTextEncoding, stderr, stdout)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, runIO)

import Tilia.Cabal.Package
  ( describePackageProblem,
    newPackageReader,
    parsePackageDescription,
    sourceExtensions,
  )
import Tilia.Cabal.PackageCache (indexArchiveFile)
import Tilia.Cabal.Plan
  ( BuildPlan,
    PackageSource (PreExisting),
    PlanPackage (..),
    plannedCompiler,
    plannedFlags,
  )
import Tilia.Comments (Comment)
import Tilia.Cpp.Directives (CppError, answeredLeaves, answeredLinearLeaves)
import Tilia.Fixity
  ( Fixities,
    Fixity,
    ModuleChain (..),
    Namespace (..),
    OpName (..),
  )
import Tilia.Fixity.Plan (Resolver, Route, newResolverVia)
import Tilia.Format (Outcome (..))
import Tilia.Format.Error (FormatError (..))
import Tilia.Interface (InterfaceName (..))
import Tilia.PackageDb
  ( Installed (..),
    InstalledPackage (..),
    readInstalledPackages,
  )
import Tilia.Parser
  ( ParsedModule (..),
    describeParseError,
    parseModule,
  )
import Tilia.Pragma (Defaults, defaultsOf, editionExtensions)
import Tilia.Settings
  ( Settings (..),
    alternativeSettings,
    defaultSettings,
    indentationColumns,
  )
import Tilia.Source (Source (..))
import Tilia.Terminal.Progress (ProgressCallbacks (..), WorkUnit)
import Tilia.Utils (withFallback, writeUtf8File)

-- | Run something with the given variables set, to empty values too, and the
-- environment as it was afterwards however it turns out.
withEnvironment :: [(String, String)] -> IO a -> IO a
withEnvironment vars act = bracket set restore (const act)
  where
    set = traverse remember vars
    remember (key, value) = do
      was <- lookupEnv key
      setEnv key value True
      pure (key, was)
    restore = traverse_ $ \(key, was) ->
      maybe (unsetEnv key) (\value -> setEnv key value True) was

-- | Run something with standard output and standard error going to the
-- handles given, and put them back where they were afterwards.
withStreams ::
  -- | Where standard output goes.
  Handle ->
  -- | Where standard error goes.
  Handle ->
  -- | What to run.
  IO a ->
  IO a
withStreams out err act =
  bracket
    ((,) <$> hDuplicate stdout <*> hDuplicate stderr)
    ( \(wasOut, wasErr) -> do
        hDuplicateTo wasOut stdout
        hDuplicateTo wasErr stderr
        hClose wasOut
        hClose wasErr
    )
    (const (hDuplicateTo out stdout >> hDuplicateTo err stderr >> act))

-- | Run something on a new temporary directory, by its canonical path,
-- holding these files at their paths in it.
withFiles :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
withFiles files act =
  withSystemTempDirectory "tilia" $ \dir -> do
    root <- canonicalizePath dir
    for_ files $ \(path, text) -> do
      createDirectoryIfMissing True (takeDirectory (root </> path))
      writeUtf8File (root </> path) text
    act root

-- | Run something on a file holding exactly these bytes, in a new temporary
-- directory of its own.
withBytes :: BS.ByteString -> (FilePath -> IO a) -> IO a
withBytes contents act =
  withSystemTempDirectory "tilia" $ \directory -> do
    let path = directory </> "A.hs"
    BS.writeFile path contents
    act path

-- | What a @.cabal@ file holding the fields given describes, for a package
-- @t@ at version 0.
described :: Text -> GenericPackageDescription
described fields =
  either (error . T.unpack . describePackageProblem) id $
    parsePackageDescription "t.cabal" (T.encodeUtf8 (cabalHeader <> fields))

-- | The fields a @.cabal@ file needs before its components, for a package
-- @t@ at version 0.
cabalHeader :: Text
cabalHeader = "cabal-version: 2.4\nname: t\nversion: 0\n"

-- | Run something on a repository's directory holding an index of the files
-- given, in the order given, with no table of its entries beside it.
withIndex :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
withIndex files act =
  withSystemTempDirectory "tilia-index" $ \repo -> do
    BL.writeFile (repo </> indexArchiveFile) (indexArchive files)
    act repo

-- | Callbacks that remember what they are told, and what they have been told
-- so far.
recording ::
  IO (ProgressCallbacks, IO [Either (WorkUnit, Maybe Int) (Int, Text)])
recording = do
  said <- newIORef []
  pure
    ( ProgressCallbacks
        { progressInit = \unit total -> modifyIORef said (Left (unit, total) :),
          progressUpdate = \n what -> modifyIORef said (Right (n, what) :)
        },
      reverse <$> readIORef said
    )

-- | An uncompressed archive of the files given, in the order given, as an
-- index is kept.
indexArchive :: [(FilePath, Text)] -> BL.ByteString
indexArchive files =
  Tar.write
    [ Tar.fileEntry path (BL.fromStrict (T.encodeUtf8 text))
    | (written, text) <- files,
      Right path <- [Tar.toTarPath False written]
    ]

-- | Run something on a project of one package, @fake@, depending on
-- @base@, whose module @Ops@ declares @infixl 6 <+>@.
withOpsProject ::
  -- | Further files of the project, by their paths in it, each @.hs@ file
  -- one more module of the package.
  [(FilePath, Text)] ->
  -- | Given the project's directory.
  (FilePath -> IO a) ->
  IO a
withOpsProject files act =
  withFiles
    ( [ ("fake.cabal", cabal),
        ("src" </> "Ops.hs", ops)
      ]
        <> files
    )
    act
  where
    cabal =
      T.unlines
        [ "cabal-version: 2.4",
          "name: fake",
          "version: 0.1.0.0",
          "library",
          "  exposed-modules: " <> T.intercalate ", " ("Ops" : modules),
          "  hs-source-dirs: src",
          "  build-depends: base",
          "  default-language: Haskell2010"
        ]
    modules =
      [ T.pack (takeBaseName path)
      | (path, _) <- files,
        takeExtension path == ".hs"
      ]
    ops =
      T.unlines
        [ "module Ops ((<+>)) where",
          "infixl 6 <+>",
          "(<+>) :: a -> a -> a",
          "(<+>) = const"
        ]

-- | Every package the compiler can see as a package of a plan, but for
-- those named.
installedPlanned :: [Text] -> IO [PlanPackage]
installedPlanned others = do
  installed <- installedPackages <$> readInstalledPackages
  pure
    [ PlanPackage (ipName i) (ipVersion i) PreExisting mempty
    | i <- installed,
      ipName i `notElem` others
    ]

-- | Is an environment variable set to anything but empty, @0@, @no@ or
-- @false@?
switchedOn :: String -> IO Bool
switchedOn name =
  maybe False (`notElem` ["", "0", "no", "false"]) <$> lookupEnv name

-- | Run something with files opened in ASCII, as under @LANG=C@, and the
-- locale's encoding as it was afterwards however it turns out.
underAsciiLocale :: IO a -> IO a
underAsciiLocale act = do
  ascii <- mkTextEncoding "ASCII"
  bracket getLocaleEncoding setLocaleEncoding $ \_ ->
    setLocaleEncoding ascii >> act

-- | Is the suite to try every combination of the settings, as
-- @TILIA_ORTHOGONALITY@ asks?
orthogonalityMode :: IO Bool
orthogonalityMode = switchedOn "TILIA_ORTHOGONALITY"

-- | The settings the suite formats with, each with its name:
-- 'defaultSettings' and 'alternativeSettings', or every combination of the
-- settings but the column limit in the 'orthogonalityMode'.
settingsToTest :: IO [(String, Settings)]
settingsToTest = do
  orthogonality <- orthogonalityMode
  pure $
    if orthogonality
      then
        [ ( show indentation <> ", " <> show commas <> ", " <> show arrows,
            defaultSettings
              { settingsIndentation = indentation,
                settingsCommaStyle = commas,
                settingsArrowStyle = arrows
              }
          )
        | indentation <- [minBound .. maxBound],
          commas <- [minBound .. maxBound],
          arrows <- [minBound .. maxBound]
        ]
      else
        [ ("the default settings", defaultSettings),
          ("the alternative settings", alternativeSettings)
        ]

-- | Run specs once with each of the 'settingsToTest'.
withEachSettings :: (Settings -> Spec) -> Spec
withEachSettings specs = do
  tested <- runIO settingsToTest
  for_ tested $ \(name, settings) -> describe ("with " <> name) (specs settings)

-- | The indentation so many steps make under some settings.
indentedBy ::
  -- | The settings.
  Settings ->
  -- | How many steps.
  Int ->
  Text
indentedBy settings n =
  T.replicate (n * indentationColumns (settingsIndentation settings)) " "

-- | What to parse a module of no package with: GHC2021.
ghc2021Defaults :: Defaults
ghc2021Defaults = defaultsOf False (editionExtensions (Just GHC.GHC2021)) []

-- | A file we would not touch.
decline :: Outcome
decline = Declined (PositionPragmas "A.hs")

-- | A file we could not format.
failure :: Outcome
failure = Failed (Unreadable "A.hs" "gone")

-- | Parse a module, or stop the test saying why it does not parse.
parsed :: Text -> ParsedModule
parsed source = case parseModule ghc2021Defaults "M.hs" source of
  Left problem -> error (T.unpack (describeParseError problem))
  Right m -> m

-- | Does a module parse, with what its own pragmas turn on?
parses :: Text -> Bool
parses = isRight . parseModule ghc2021Defaults "M.hs"

-- | Every file of Haskell source at or under a path, in order.
haskellFilesIn :: FilePath -> IO [FilePath]
haskellFilesIn path = do
  isDir <- doesDirectoryExist path
  if not isDir
    then pure [path | any (`isSuffixOf` path) sourceExtensions]
    else do
      entries <- sort <$> withFallback [] (listDirectory path)
      concat <$> traverse (haskellFilesIn . (path </>)) entries

-- | Every comment in a module.
commentsIn :: Text -> [Comment]
commentsIn = sourceComments . pmSource . parsed

-- | The one import blamed for an operator, unread on its own account and so
-- with nothing below it.
unreadOnly :: Text -> NonEmpty ModuleChain
unreadOnly m = ModuleChain (m :| []) :| []

-- | Take fixities that say nothing about namespaces to govern both.
inBothNamespaces :: Map OpName Fixity -> Fixities
inBothNamespaces declared =
  Map.fromList
    [ ((namespace, op), fixity)
    | (op, fixity) <- Map.toList declared,
      namespace <- [InTypes, InTerms]
    ]

-- | The line @ghc --show-iface@ begins its account of a module's interface
-- with.
shownHeader :: Text -> Text
shownHeader modName = "interface " <> modName <> " 9067\n"

-- | A name the module @M@ declares.
inM :: Namespace -> Text -> InterfaceName
inM namespace = InterfaceName "M" namespace . OpName

-- | FNV-1a, a hash of a string that is the same on every machine and every
-- run.
fingerprint :: String -> Word64
fingerprint = foldl' step 14695981039346656037
  where
    step h c = (h `xor` fromIntegral (ord c)) * 1099511628211

-- | A 'Resolver' that reads modules by the routes given and remembers what
-- it reads.
routedResolver :: [Route] -> BuildPlan -> IO Resolver
routedResolver routes plan = do
  packageReader <-
    newPackageReader (plannedCompiler plan) (plannedFlags plan) []
  newResolverVia (Do #useCache) routes packageReader "." plan

-- | Every configuration of a module, with every conditional resolved.
leaves :: Text -> Either CppError [Text]
leaves = fmap (fmap snd) . answeredLeaves

-- | The configurations reached by varying one conditional at a time.
linearLeaves :: Text -> Either CppError [Text]
linearLeaves = fmap (fmap snd) . answeredLinearLeaves
