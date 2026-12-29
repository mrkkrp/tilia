{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.Choice (Choice, fromBool, isTrue)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import Data.Text.IO qualified as T
import Data.Version (showVersion)
import GHC.IO.Encoding (TextEncoding (textEncodingName))
import Options.Applicative
import System.Directory
  ( getCurrentDirectory,
    makeRelativeToCurrentDirectory,
    setCurrentDirectory,
  )
import System.Exit (ExitCode (..))
import System.Exit qualified
import System.IO
  ( Handle,
    hFlush,
    hGetEncoding,
    hSetEncoding,
    mkTextEncoding,
    stderr,
    stdin,
    stdout,
  )

import Paths_tilia (version)
import Tilia.Cabal.Project (Project (..), findProject)
import Tilia.Cabal.Target
  ( TargetProblem (UnreadableProject),
    describeTargetProblem,
    filesOfTargets,
    parseTargets,
  )
import Tilia.Fixity.Debug (renderFixityNotes)
import Tilia.Format
  ( Outcome (..),
    differs,
    exitCodeOf,
    failIfDeclined,
    formatFile,
    formatFiles,
    writeBack,
  )
import Tilia.Format.Error
  ( FormatError (NoOwnModules, Unreadable),
    describeFormatError,
    formatErrorExitCode,
    projectOrFormatError,
  )
import Tilia.Ignore (isIgnoredInProject)
import Tilia.Parser (ghcLibParserVersion)
import Tilia.Report
  ( Report (..),
    checkReport,
    inplaceReport,
    noted,
    stdinReport,
  )
import Tilia.Session (Session, fixityNotesOf, newSession)
import Tilia.Terminal (outputWidth)
import Tilia.Terminal.Palette (Color (Bad), Palette (..), getPalette)
import Tilia.Terminal.Progress (noProgressReporting, withProgress)
import Tilia.Utils (asUtf8, withFallback)

-- | The program's entry point.
main :: IO ()
main = do
  traverse_ transliterateUnprintable [stdout, stderr]
  opts <- customExecParser (prefs (columns outputWidth)) optsParserInfo
  palette <- getPalette
  let cmd = optCommand opts
  outcomes <- case cmd of
    Inplace targets -> do
      outcomes <- traverse writeBack =<< formatTargets palette opts targets
      outcomes <$ printReport T.putStr (inplaceReport palette outcomes)
    Check targets -> do
      outcomes <- formatTargets palette opts targets
      outcomes <$ printReport putUtf8 (checkReport palette outcomes)
    ForEditor file -> do
      (input, outcomes) <- formatStdin palette opts file
      outcomes <$ printReport putUtf8 (stdinReport palette input outcomes)
  exitWith cmd outcomes

-- | Format the requested targets.
formatTargets ::
  -- | How to color standard output and standard error.
  Palette ->
  -- | The command line options.
  Opts ->
  -- | The targets, as written on the command line.
  [String] ->
  IO [(FilePath, Outcome)]
formatTargets palette opts@Opts{..} written = do
  targets <- either (die usageExitCode palette) pure (parseTargets written)
  project <- currentProject palette
  files <-
    filesOfTargets project targets >>= \case
      Left (UnreadableProject problem) ->
        dieFormatting palette (NoOwnModules (projectPath project) problem)
      Left problem -> die usageExitCode palette (describeTargetProblem problem)
      Right files -> pure files
  session <-
    withProgress
      palette
      ( newSession
          project
          optUseCache
          optDownload
          optCheckAst
          optCheckIdempotence
          optDebugFixity
      )
      >>= either (dieFormatting palette) pure
  setCurrentDirectory (projectPath project)
  formatWith palette opts session $ \s ->
    traverse makeRelativeToCurrentDirectory files >>= formatFiles s

-- | Format the module read from standard input as the given file, unless
-- the project's @.tiliaignore@ files exclude it, and say what became of it,
-- together with the module as it was read.
formatStdin ::
  -- | How to color standard output and standard error.
  Palette ->
  -- | The command line options.
  Opts ->
  -- | The file.
  FilePath ->
  IO (Text, [(FilePath, Outcome)])
formatStdin palette opts@Opts{..} file = do
  input <- readStandardInput
  case asUtf8 input of
    Left why -> pure ("", [(file, Failed (Unreadable file why))])
    Right before -> do
      outcomes <-
        projectOrFormatError file <$> findProject file >>= \case
          Left e -> pure [(file, Failed e)]
          Right project -> do
            excluded <- isIgnoredInProject (projectPath project) file
            if excluded
              then pure [(file, Unchanged)]
              else
                newSession
                  project
                  optUseCache
                  optDownload
                  optCheckAst
                  optCheckIdempotence
                  optDebugFixity
                  noProgressReporting
                  >>= \case
                    Left e -> pure [(file, Failed e)]
                    Right session ->
                      formatWith palette opts session $ \s ->
                        pure . (file,) <$> formatFile s file before
      pure (before, outcomes)

-- | Format with a session and print how it settled fixities, counting a
-- declined file as failed where the options say so.
formatWith ::
  -- | How to color standard output and standard error.
  Palette ->
  -- | The command line options.
  Opts ->
  -- | The session.
  Session ->
  -- | Format the files, with the session given.
  (Session -> IO [(FilePath, Outcome)]) ->
  IO [(FilePath, Outcome)]
formatWith palette Opts{..} session formatting = do
  outcomes <- formatting session
  printFixityNotes palette session
  pure $
    if isTrue optMustNotDecline
      then fmap (fmap failIfDeclined) outcomes
      else outcomes

-- | Read standard input to its end without closing it, which would hand its
-- descriptor to whatever is opened next.
readStandardInput :: IO BS.ByteString
readStandardInput = BS.concat <$> chunks
  where
    chunks = do
      chunk <- BS.hGetSome stdin 32768
      if BS.null chunk then pure [] else (chunk :) <$> chunks

-- | Print how the session settled every file's fixities, if it was asked to
-- keep an account of that.
printFixityNotes :: Palette -> Session -> IO ()
printFixityNotes palette session =
  fixityNotesOf session
    >>= traverse_ (T.hPutStrLn stderr)
      . renderFixityNotes (paletteStderr palette)

-- | Transliterate unprintable characters if the output stream cannot handle
-- them.
transliterateUnprintable :: Handle -> IO ()
transliterateUnprintable h =
  withFallback () $
    hGetEncoding h >>= \case
      Just encoding
        | name <- textEncodingName encoding,
          '/' `notElem` name ->
            hSetEncoding h =<< mkTextEncoding (name <> "//TRANSLIT")
      _ -> pure ()

-- | Exit with a status code determined by the 'Command' and the formatting
-- 'Outcome's.
exitWith :: Command -> [(FilePath, Outcome)] -> IO ()
exitWith cmd outcomes = case exitCodeOf outcomes of
  Just code -> System.Exit.exitWith (ExitFailure code)
  Nothing -> case cmd of
    Inplace _ -> pure ()
    Check _ ->
      when
        (any (differs . snd) outcomes)
        (System.Exit.exitWith (ExitFailure 1))
    ForEditor _ -> pure ()

-- | Print a 'Report', with what writes its part for standard output.
printReport :: (Text -> IO ()) -> Report -> IO ()
printReport putOut report = do
  putOut (reportOut report)
  hFlush stdout
  traverse_ (T.hPutStrLn stderr) (reportErr report)
  hFlush stderr

-- | Write to standard output as UTF-8, whatever the locale, and with the
-- newlines as they are.
putUtf8 :: Text -> IO ()
putUtf8 = BS.putStr . T.encodeUtf8

-- | The project the current directory is in, which is where the run's
-- settings are read from as well.
currentProject :: Palette -> IO Project
currentProject palette = do
  directory <- getCurrentDirectory
  either (dieFormatting palette) pure . projectOrFormatError directory
    =<< findProject directory

-- | What @sysexits.h@ has called a usage error since 4.3BSD, and well clear
-- of the codes 'formatErrorExitCode' returns.
usageExitCode :: Int
usageExitCode = 64

-- | Give up, under the same mark a failed file wears.
die :: Int -> Palette -> Text -> IO a
die code palette why = do
  traverse_ (T.hPutStrLn stderr) (noted (paletteStderr palette) ("✗", Bad) why)
  System.Exit.exitWith (ExitFailure code)

-- | Print out the 'FormatError' and exit.
dieFormatting :: Palette -> FormatError -> IO a
dieFormatting palette e =
  die
    (formatErrorExitCode e)
    palette
    (describeFormatError (paletteStderr palette) e)

----------------------------------------------------------------------------
-- Command line options

-- | Command.
data Command
  = -- | Format the files the targets select, in place.
    Inplace [String]
  | -- | Report what formatting the files the targets select would change.
    Check [String]
  | -- | Format the module read from standard input as the given file.
    ForEditor FilePath

-- | The command line options.
data Opts = Opts
  { -- | What to do.
    optCommand :: Command,
    -- | Whether to check AST equivalence.
    optCheckAst :: Choice "checkAst",
    -- | Whether to check idempotence.
    optCheckIdempotence :: Choice "checkIdempotence",
    -- | Whether to print debugging information about fixities.
    optDebugFixity :: Choice "debugFixity",
    -- | Whether to read from and write to the cache.
    optUseCache :: Choice "useCache",
    -- | Whether to download sources that are missing.
    optDownload :: Choice "download",
    -- | Whether to count declined files as failed.
    optMustNotDecline :: Choice "mustNotDecline"
  }

-- | The command line, which a usage error leaves under 'usageExitCode'.
optsParserInfo :: ParserInfo Opts
optsParserInfo =
  info (helper <*> versionOption <*> optsParser) . mconcat $
    [ fullDesc,
      progDesc "Format Haskell source code",
      header "tilia — a formatter for Haskell source code",
      failureCode usageExitCode
    ]
  where
    versionOption =
      infoOption
        ( "tilia "
            ++ showVersion version
            ++ "\nusing ghc-lib-parser "
            ++ ghcLibParserVersion
        )
        (long "version" <> short 'v' <> help "Print version of the program")

optsParser :: Parser Opts
optsParser =
  hsubparser . mconcat $
    [ command
        "inplace"
        ( info
            (parser (Inplace <$> many targetArgument))
            (progDesc "Format files, in place")
        ),
      command
        "check"
        ( info
            (parser (Check <$> many targetArgument))
            (progDesc "Report what formatting would change, and fail if anything would")
        ),
      command
        "for-editor"
        ( info
            (parser (ForEditor <$> fileArgument))
            (progDesc "Format a module read from standard input as FILE, and print it")
        )
    ]
  where
    parser cmd =
      Opts
        <$> cmd
        <*> checkAstSwitch
        <*> checkIdempotenceSwitch
        <*> debugFixitySwitch
        <*> noCacheSwitch
        <*> noDownloadsSwitch
        <*> mustNotDeclineSwitch
    checkAstSwitch =
      fromBool
        <$> (switch . mconcat)
          [ long "check-ast",
            help "Check AST equivalence"
          ]
    checkIdempotenceSwitch =
      fromBool
        <$> (switch . mconcat)
          [ long "check-idempotence",
            help "Check idempotence"
          ]
    debugFixitySwitch =
      fromBool
        <$> (switch . mconcat)
          [ long "debug-fixity",
            help "Print debugging information about fixities"
          ]
    noCacheSwitch =
      fromBool . not
        <$> (switch . mconcat)
          [ long "no-cache",
            help "Neither read from nor write to the cache"
          ]
    noDownloadsSwitch =
      fromBool . not
        <$> (switch . mconcat)
          [ long "no-downloads",
            help "Do not download sources that are missing"
          ]
    mustNotDeclineSwitch =
      fromBool
        <$> (switch . mconcat)
          [ long "must-not-decline",
            help "Fail on files that would otherwise be declined"
          ]
    targetArgument =
      (strArgument . mconcat)
        [ metavar "TARGET...",
          help
            "What to format: all (the default), a package or component\
            \ name, or a Haskell file"
        ]
    fileArgument =
      (strArgument . mconcat)
        [ metavar "FILE",
          help "File whose contents are read from standard input"
        ]
