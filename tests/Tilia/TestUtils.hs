{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Helpers several specs share.
module Tilia.TestUtils
  ( -- * The environment
    withEnvironment,
    withStreams,
    underAsciiLocale,
    switchedOn,

    -- * Files
    withFiles,
    withProject,
    withBytes,
    haskellFilesIn,
    filesEndingIn,

    -- * Projects and packages
    withOpsProject,
    listingProject,
    listingTable,
    cabalHeader,
    withIndex,
    indexArchive,
    signed,
    recording,

    -- * Settings
    otherSettingsToTest,
    settingsLabel,
    withEachSettings,
    indentedBy,

    -- * Parsing
    ghc2021Defaults,
    parsed,
    parses,
    commentsIn,

    -- * Fixities and interfaces
    unreadOnly,
    otherModule,
    inBothNamespaces,
    routedResolver,
    shownHeader,
    inM,

    -- * Outcomes
    decline,
    failure,

    -- * Sampling
    fingerprint,

    -- * Expectations
    butNot,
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
import Test.Hspec (Expectation, Spec, describe, runIO)

import Tilia.Cabal.Package (newPackageReader, sourceExtensions)
import Tilia.Cabal.PackageCache (hackageRepository, indexArchiveFile)
import Tilia.Cabal.Plan
  ( BuildPlan,
    getInstalledPackages,
    plannedCompiler,
    plannedFlags,
  )
import Tilia.Cabal.Project (Project (..), findProject)
import Tilia.Cache (openCache)
import Tilia.Comments (Comment)
import Tilia.Fixity
  ( Fixities,
    Fixity,
    ModuleChain (..),
    Namespace (..),
    NonEmptyModuleChain (..),
    OpName (..),
  )
import Tilia.Fixity.Interface (InterfaceName (..))
import Tilia.Fixity.Resolver (Resolver, Route, newResolverVia)
import Tilia.Format (Outcome (..))
import Tilia.Format.Error (FormatError (..))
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
import Tilia.Toml (tiliaTomlFile)
import Tilia.Utils (tshow, withFallback, writeUtf8File)

----------------------------------------------------------------------------
-- The environment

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

-- | Run something with files opened in ASCII, as under @LANG=C@, and the
-- locale's encoding as it was afterwards however it turns out.
underAsciiLocale :: IO a -> IO a
underAsciiLocale act = do
  ascii <- mkTextEncoding "ASCII"
  bracket getLocaleEncoding setLocaleEncoding $ \_ ->
    setLocaleEncoding ascii >> act

-- | Is an environment variable set to anything but empty, @0@, @no@ or
-- @false@?
switchedOn :: String -> IO Bool
switchedOn name =
  maybe False (`notElem` ["", "0", "no", "false"]) <$> lookupEnv name

----------------------------------------------------------------------------
-- Files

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

-- | Lay out a project in a temporary directory and hand it over.
withProject :: [(FilePath, Text)] -> (Project -> IO a) -> IO a
withProject files act =
  withFiles files $ \directory -> do
    found <- findProject directory
    case found of
      Just (Right project) -> act project
      _ -> fail ("The files hold no project to use: " <> show found)

-- | Run something on a file holding exactly these bytes, in a new temporary
-- directory of its own.
withBytes :: BS.ByteString -> (FilePath -> IO a) -> IO a
withBytes contents act =
  withSystemTempDirectory "tilia" $ \directory -> do
    let path = directory </> "A.hs"
    BS.writeFile path contents
    act path

-- | Every file of Haskell source at or under a path, in order.
haskellFilesIn :: FilePath -> IO [FilePath]
haskellFilesIn = filesEndingIn sourceExtensions

-- | Every file at or under a path whose name ends in one of the extensions,
-- in order.
filesEndingIn ::
  -- | The extensions.
  [String] ->
  -- | The path.
  FilePath ->
  IO [FilePath]
filesEndingIn extensions path = do
  isDir <- doesDirectoryExist path
  if not isDir
    then pure [path | any (`isSuffixOf` path) extensions]
    else do
      entries <- sort <$> withFallback [] (listDirectory path)
      concat <$> traverse (filesEndingIn extensions . (path </>)) entries

----------------------------------------------------------------------------
-- Projects and packages

-- | These files beside a package with a library and a test suite, a few
-- files that no component declares, and some that are no one's to format.
listingProject :: [(FilePath, Text)] -> [(FilePath, Text)]
listingProject files =
  files
    <> [ ( "demo.cabal",
           T.unlines
             [ "cabal-version: 2.4",
               "name: demo",
               "version: 0",
               "library",
               "  exposed-modules: Demo",
               "  hs-source-dirs: src",
               "  default-language: Haskell2010",
               "test-suite spec",
               "  type: exitcode-stdio-1.0",
               "  main-is: Main.hs",
               "  hs-source-dirs: test",
               "  default-language: GHC2021"
             ]
         ),
         ("src/Demo.hs", "module Demo where\n"),
         ("test/Main.hs", "main = pure ()\n"),
         ("test/Shared/Deep/T.hs", "t = 1\n"),
         ("examples/A.hs", "{- cabal:\nbuild-depends: base\n-}\na = 1\n"),
         ("examples/B.lhs", "{- cabal:\nbuild-depends: base\n-}\n> b = 1\n"),
         ("examples/notes.txt", "Not Haskell.\n"),
         ("dist-newstyle/build/Paths_demo.hs", "p = 1\n"),
         (".hidden/H.hs", "h = 1\n")
       ]

-- | A @tilia.toml@ whose table of files holds these entries.
listingTable :: [Text] -> (FilePath, Text)
listingTable entries =
  ( tiliaTomlFile,
    T.unlines ("column-limit = 80" : "" : "[extra-formattable-files]" : entries)
  )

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

-- | An uncompressed archive of the files given, in the order given, as an
-- index is kept.
indexArchive :: [(FilePath, Text)] -> BL.ByteString
indexArchive files =
  Tar.write
    [ Tar.fileEntry path (BL.fromStrict (T.encodeUtf8 text))
    | (written, text) <- files,
      Right path <- [Tar.toTarPath False written]
    ]

-- | What the repository signs for a release's tarball.
signed ::
  -- | The release, as @foo-1.0@.
  Text ->
  -- | The SHA-256 of its tarball.
  Text ->
  Text
signed release hash =
  "{\"signed\":{\"targets\":{\"<repo>/package/"
    <> release
    <> ".tar.gz\":{\"hashes\":{\"sha256\":\""
    <> hash
    <> "\"}}}}}"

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

----------------------------------------------------------------------------
-- Settings

-- | Is the suite to try every combination of the settings, as
-- @TILIA_ORTHOGONALITY@ asks?
orthogonalityMode :: IO Bool
orthogonalityMode = switchedOn "TILIA_ORTHOGONALITY"

-- | The settings the suite formats with besides 'defaultSettings' and
-- 'alternativeSettings': in the 'orthogonalityMode' every other combination
-- of the settings but the column limit, named after its choices, and none
-- otherwise.
otherSettingsToTest :: IO [Settings]
otherSettingsToTest = do
  orthogonality <- orthogonalityMode
  pure $ if orthogonality then others else []
  where
    named = [defaultSettings, alternativeSettings]
    others =
      [ settings
      | indentation <- [minBound .. maxBound],
        commas <- [minBound .. maxBound],
        arrows <- [minBound .. maxBound],
        let choices = [tshow indentation, tshow commas, tshow arrows]
            settings =
              defaultSettings
                { settingsName = T.intercalate "," choices,
                  settingsIndentation = indentation,
                  settingsCommaStyle = commas,
                  settingsArrowStyle = arrows
                },
        settings
          `notElem` fmap (\s -> s{settingsName = settingsName settings}) named
      ]

-- | What the suite calls some settings.
settingsLabel :: Settings -> String
settingsLabel settings =
  "the " <> T.unpack (settingsName settings) <> " settings"

-- | Run specs once with 'defaultSettings', 'alternativeSettings' and each
-- of the 'otherSettingsToTest'.
withEachSettings :: (Settings -> Spec) -> Spec
withEachSettings specs = do
  others <- runIO otherSettingsToTest
  for_ (defaultSettings : alternativeSettings : others) $ \settings ->
    describe ("with " <> settingsLabel settings) (specs settings)

-- | The indentation so many steps make under some settings.
indentedBy ::
  -- | The settings.
  Settings ->
  -- | How many steps.
  Int ->
  Text
indentedBy settings n =
  T.replicate (n * indentationColumns (settingsIndentation settings)) " "

----------------------------------------------------------------------------
-- Parsing

-- | What to parse a module of no package with: GHC2021.
ghc2021Defaults :: Defaults
ghc2021Defaults = defaultsOf False (editionExtensions (Just GHC.GHC2021)) []

-- | Parse a module, or stop the test saying why it does not parse.
parsed :: Text -> ParsedModule
parsed source = case parseModule ghc2021Defaults "M.hs" source of
  Left problem -> error (T.unpack (describeParseError problem))
  Right m -> m

-- | Does a module parse under GHC2021 and what its own pragmas turn on?
parses :: Text -> Bool
parses = isRight . parseModule ghc2021Defaults "M.hs"

-- | Every comment in a module.
commentsIn :: Text -> [Comment]
commentsIn = sourceComments . pmSource . parsed

----------------------------------------------------------------------------
-- Fixities and interfaces

-- | The one import blamed for an operator, unread on its own account and so
-- with nothing below it.
unreadOnly :: Text -> NonEmpty NonEmptyModuleChain
unreadOnly m = NonEmptyModuleChain (m :| []) :| []

-- | The way down from a module through one it imports, to where reading
-- gave up.
otherModule ::
  -- | The module it imports.
  Text ->
  -- | The modules below that one.
  [Text] ->
  ModuleChain
otherModule m ms = OtherModule (NonEmptyModuleChain (m :| ms))

-- | Take fixities that say nothing about namespaces to govern both.
inBothNamespaces :: Map OpName Fixity -> Fixities
inBothNamespaces declared =
  Map.fromList
    [ ((namespace, op), fixity)
    | (op, fixity) <- Map.toList declared,
      namespace <- [InTypes, InTerms]
    ]

-- | A 'Resolver' that reads modules by the routes given and remembers what
-- it reads.
routedResolver :: [Route] -> BuildPlan -> IO Resolver
routedResolver routes plan = do
  packageReader <-
    newPackageReader
      (plannedCompiler plan)
      (plannedFlags plan)
      []
      (const Nothing)
  installed <- getInstalledPackages =<< openCache (Do #useCache)
  repo <-
    hackageRepository . foldMap (foldMap projectConfigFiles) =<< findProject "."
  newResolverVia (Do #useCache) routes packageReader installed repo plan

-- | The line @ghc --show-iface@ begins its account of a module's interface
-- with.
shownHeader :: Text -> Text
shownHeader modName = "interface " <> modName <> " 9067\n"

-- | A name the module @M@ declares.
inM :: Namespace -> Text -> InterfaceName
inM namespace = InterfaceName "M" namespace . OpName

----------------------------------------------------------------------------
-- Outcomes

-- | A file we would not touch.
decline :: Outcome
decline = Declined (PositionPragmas "A.hs")

-- | A file we could not format.
failure :: Outcome
failure = Failed (Unreadable "A.hs" "gone")

----------------------------------------------------------------------------
-- Sampling

-- | FNV-1a, a hash of a string that is the same on every machine and every
-- run.
fingerprint :: String -> Word64
fingerprint = foldl' step 14695981039346656037
  where
    step h c = (h `xor` fromIntegral (ord c)) * 1099511628211

----------------------------------------------------------------------------
-- Expectations

-- | Read the paths that follow as the ones a check should find otherwise.
butNot :: ([FilePath] -> Expectation) -> [FilePath] -> Expectation
butNot = ($)
