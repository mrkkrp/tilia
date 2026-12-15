{-# OPTIONS_GHC -Wno-missing-fields #-}

-- | What GHC's own flag reader makes of a component's flags and a module's
-- header pragmas.
module Oracle.Flags
  ( baseFlags,
    headerFlags,
    FlagView,
    viewFlags,
    parserOpts,
  )
where

import Control.Exception (SomeException, evaluate, try)
import Data.List (sort)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (StringBuffer)
import GHC.Driver.Config.Parser (supportedLanguagePragmas)
import GHC.Driver.DynFlags qualified as DF
import GHC.Driver.Flags (WarningFlag (Opt_WarnInvalidHaddock))
import GHC.Driver.Session
  ( DynFlags,
    defaultDynFlags,
    parseDynamicFilePragma,
    safeImportsOn,
  )
import GHC.Parser.Header (getOptions)
import GHC.Parser.Lexer (ParserOpts, mkParserOpts)
import GHC.Platform
import GHC.Settings
import GHC.Settings.Config (cProjectVersion)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Unit.Module.Warnings (emptyWarningCategorySet)
import GHC.Unit.Types (UnitId (..))
import GHC.Utils.Error (DiagOpts (..))
import GHC.Utils.Fingerprint (fingerprint0)
import GHC.Utils.Logger (initLogger)
import GHC.Utils.Outputable (defaultSDocContext)

-- | The flags a component puts in force, read as GHC reads its command
-- line.
baseFlags :: [String] -> IO (Either String DynFlags)
baseFlags flags = do
  logger <- initLogger
  r <-
    try $ do
      (df, _, _) <-
        parseDynamicFilePragma
          logger
          (defaultDynFlags settings)
          (fmap noLoc flags)
      evaluate df
  pure $ either (\e -> Left (show (e :: SomeException))) Right r

-- | The flags in force after a module's header pragmas, read as GHC reads
-- them, and the flags GHC did not recognise.
headerFlags ::
  DynFlags ->
  FilePath ->
  StringBuffer ->
  IO (Either String (DynFlags, [String]))
headerFlags base path buf = do
  logger <- initLogger
  r <- try $ do
    let (_, opts) =
          getOptions
            (parserOpts base False False)
            (supportedLanguagePragmas base)
            buf
            path
    (df, leftovers, _) <- parseDynamicFilePragma logger base opts
    _ <- evaluate (length (show (viewFlags df)))
    pure (df, fmap unLoc leftovers)
  pure $ either (\e -> Left (show (e :: SomeException))) Right r

-- | The parts of what flags put in force that can change what a module
-- means or how it compiles.
data FlagView = FlagView
  { fvLanguage :: String,
    fvExtensions :: [String],
    fvGeneral :: [String],
    fvWarnings :: [String],
    fvFatal :: [String],
    fvSafety :: String,
    fvPreprocessor :: [String],
    fvHaddock :: String
  }
  deriving (Eq, Show)

-- | View flags for comparison.
viewFlags :: DynFlags -> FlagView
viewFlags df =
  FlagView
    { fvLanguage = show (DF.language df),
      fvExtensions = sort (fmap show (EnumSet.toList (DF.extensionFlags df))),
      fvGeneral = sort (fmap show (EnumSet.toList (DF.generalFlags df))),
      fvWarnings = sort (fmap show (EnumSet.toList (DF.warningFlags df))),
      fvFatal = sort (fmap show (EnumSet.toList (DF.fatalWarningFlags df))),
      fvSafety = show (DF.safeHaskell df),
      fvPreprocessor = toolSettings_opt_P (DF.toolSettings df),
      fvHaddock = show (DF.haddockOptions df)
    }

-- | Options to parse or lex with under these flags, with or without
-- Haddock tokens and comment tokens.
parserOpts :: DynFlags -> Bool -> Bool -> ParserOpts
parserOpts df haddock rawTokens =
  mkParserOpts
    (DF.extensionFlags df)
    quiet
    (safeImportsOn df)
    haddock
    rawTokens
    (not rawTokens)

quiet :: DiagOpts
quiet =
  DiagOpts
    { diag_warning_flags = EnumSet.fromList [Opt_WarnInvalidHaddock],
      diag_fatal_warning_flags = EnumSet.empty,
      diag_custom_warning_categories = emptyWarningCategorySet,
      diag_fatal_custom_warning_categories = emptyWarningCategorySet,
      diag_warn_is_error = False,
      diag_reverse_errors = False,
      diag_max_errors = Nothing,
      diag_ppr_ctx = defaultSDocContext
    }

settings :: Settings
settings =
  Settings
    { sGhcNameVersion = GhcNameVersion "ghc" cProjectVersion,
      sFileSettings = FileSettings{},
      sTargetPlatform = genericPlatform,
      sToolSettings =
        ToolSettings
          { toolSettings_opt_P_fingerprint = fingerprint0,
            toolSettings_opt_P = [],
            toolSettings_pgm_F = ""
          },
      sPlatformMisc = PlatformMisc{},
      sUnitSettings = UnitSettings (UnitId (fsLit "main")),
      sRawSettings = []
    }
