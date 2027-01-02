{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Formatting a file, with everything the project can tell us about it.
module Tilia.Format
  ( -- * Formatting source
    formatSource,

    -- * Formatting files
    formatFiles,
    formatFile,
    writeBack,

    -- * Outcomes
    Outcome (..),
    differs,
    failIfDeclined,
    exitCodeOf,
  )
where

import Control.Exception (evaluate, try)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Choice (fromBool, isTrue)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef')
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import GHC.LanguageExtensions.Type (Extension (Cpp, ImplicitPrelude))
import System.Directory (canonicalizePath)
import System.IO.Error (ioeGetErrorString)

import Tilia.Cpp
  ( contextBeforeHaddock,
    everyBranch,
    formatWithCpp,
    joinedByCpp,
    usesCpp,
    withoutRuledOut,
  )
import Tilia.Doc (printDoc)
import Tilia.Equivalence (programDifference)
import Tilia.Fixity.Debug (fixityNotes)
import Tilia.Fixity.Resolver (Resolver (..), scopeFor)
import Tilia.Fixity.Scope (unknownOperators)
import Tilia.Format.Error
  ( FormatError (..),
    declines,
    formatErrorExitCode,
    formattingFailed,
  )
import Tilia.Literate
  ( literateModule,
    literateStyle,
    readLiterate,
    writeLiterate,
  )
import Tilia.MagicComments (misplacedMagicComment, turnedOffThroughout)
import Tilia.Newline (NewlineStyle (Lf), getNewlineStyle, setNewlineStyle)
import Tilia.Parser (parseModule, pmAstNodes, pmModule)
import Tilia.Pragma
  ( Defaults (..),
    effectiveExtensions,
    movesPositions,
    translator,
    unboxedSumOrTuples,
  )
import Tilia.Render (RenderConfig (..), defaultRenderConfig, renderModule)
import Tilia.Session (Session (..))
import Tilia.Syntagma (Syntagma (..))
import Tilia.Utils
  ( attempted,
    byteOrderMark,
    inParallel,
    readUtf8File',
    tshow,
    writeByRename,
  )

----------------------------------------------------------------------------
-- Formatting source

-- | Format source that has already been read.
formatSource ::
  -- | What the run has worked out already.
  Session ->
  -- | The file the source came from.
  FilePath ->
  -- | The source.
  Text ->
  -- | Result.
  IO (Either FormatError Text)
formatSource session path source = runExceptT $ do
  defaults <- ExceptT (first (NoPackage path) <$> sessionPackage session path)
  let (code, fixup) = case literateStyle (defaultsLiterate defaults) path of
        Just style ->
          let literate = readLiterate style source
           in ( literateModule literate,
                first (ProseMoved path) . writeLiterate literate
              )
        Nothing -> (source, Right)
  if turnedOffThroughout code
    then pure source
    else except . fixup =<< ExceptT (formatTurnedOn session defaults path code)

-- | 'formatSource' for a module no @{- TILIA_OFF -}@ turns off throughout.
formatTurnedOn ::
  -- | What the run has worked out already.
  Session ->
  -- | What its component puts in force.
  Defaults ->
  -- | The file the source came from.
  FilePath ->
  -- | The source.
  Text ->
  IO (Either FormatError Text)
formatTurnedOn session defaults path source = runExceptT $ do
  importer <- liftIO (canonicalizePath path)
  let resolver = sessionResolver session
      syntagma = sessionSyntagma session
      settings = syntagmaSettings syntagma
      misplaced (n, why) = throwE (MisplacedMagicComment path n why)
      notParsed e = maybe (NotParsed e) (Translated path) (translator source)
      extensionsAndCpp text =
        let declared = effectiveExtensions defaults text
         in (declared, usesCpp declared text)
      renderConfig =
        defaultRenderConfig
          { rcOwnModules = syntagmaOwnModules syntagma,
            rcSettings = settings
          }
      renderConfigFor extensions parsed = do
        let implicitPrelude =
              fromBool (Set.member ImplicitPrelude extensions)
        scope <-
          liftIO $
            scopeFor
              resolver
              (Just importer)
              implicitPrelude
              (fmap pmModule parsed)
        liftIO $ case sessionFixityNotes session of
          Nothing -> pure ()
          Just ref -> do
            told <-
              fixityNotes
                implicitPrelude
                (askModule resolver (Just importer))
                scope
                parsed
            atomicModifyIORef'
              ref
              (\m -> (Map.insertWith (\_ old -> old) path told m, ()))
        case unknownOperators scope (fmap pmAstNodes parsed) of
          [] -> pure renderConfig{rcFixityScope = Just scope}
          unknown -> throwE (UnknownFixity path unknown)
      formatting (extensions, cpp) already text
        | isTrue cpp = do
            render <- case everyBranch
              defaults
              path
              (withoutRuledOut (sessionMacros session) text) of
              Nothing -> pure renderConfig
              Just branches -> do
                traverse_ misplaced (misplacedMagicComment text branches)
                traverse_
                  (throwE . uncurry (ContextBeforeHaddock path))
                  (contextBeforeHaddock text branches)
                renderConfigFor extensions branches
            printed <-
              except
                ( first
                    (CppUnsupported path)
                    (formatWithCpp defaults render path text)
                )
            pure (printed, Nothing)
        | otherwise = do
            parsed <-
              maybe
                (except (first notParsed (parseModule defaults path text)))
                pure
                already
            traverse_ misplaced (misplacedMagicComment text (pure parsed))
            render <- renderConfigFor extensions (pure parsed)
            pure
              ( printDoc
                  settings
                  (unboxedSumOrTuples extensions)
                  (renderModule render parsed),
                Just parsed
              )
  let inForce@(extensions, _) = extensionsAndCpp source
  when (movesPositions extensions source) $
    throwE (PositionPragmas path)
  when (Set.member Cpp extensions) $
    traverse_
      (throwE . JoinedByCpp path)
      (joinedByCpp defaults source)
  (formatted, tree) <- formatting inForce Nothing source
  let (changed, printedTree) =
        programDifference
          defaults
          astCheck
          extensions
          path
          source
          tree
          formatted
      astCheck = sessionCheckAst session
  traverse_ (throwE . NotEquivalent path) changed
  when (isTrue (sessionCheckIdempotence session)) $ do
    (settled, _) <-
      formatting (extensionsAndCpp formatted) printedTree formatted
    when (settled /= formatted) $
      throwE (NotIdempotent path (whyNotIdempotent formatted settled))
  pure formatted

-- | Why a second formatting pass did not come out like the first.
whyNotIdempotent ::
  -- | What the first pass printed.
  Text ->
  -- | What the second pass printed.
  Text ->
  Text
whyNotIdempotent before after =
  case [ n
       | (n, one, two) <- zip3 [1 :: Int ..] firstPass secondPass,
         one /= two
       ] of
    (n : _) -> "line " <> tshow n <> " differs"
    [] ->
      "the second pass came out "
        <> tshow (length secondPass)
        <> " lines long where the first came out "
        <> tshow (length firstPass)
  where
    firstPass = T.lines before
    secondPass = T.lines after

----------------------------------------------------------------------------
-- Formatting files

-- | Format every file, as many at a time as the machine allows.
formatFiles :: Session -> [FilePath] -> IO [(FilePath, Outcome)]
formatFiles session = inParallel one
  where
    one path = do
      outcome <-
        readUtf8File' path >>= \case
          Left why -> pure (Failed (Unreadable path why))
          Right before -> formatFile session path before
      pure (path, outcome)

-- | Format a file that has already been read.
formatFile ::
  -- | The session.
  Session ->
  -- | The file the source came from.
  FilePath ->
  -- | The source.
  Text ->
  IO Outcome
formatFile session path before =
  either (Failed . Threw path) id
    <$> attempted (evaluate . outcome =<< formatted)
  where
    formatted = formatSource session path (setNewlineStyle Lf source)
    outcome = \case
      Left e -> if declines e then Declined e else Failed e
      Right it -> formattingOutcome before (mark <> it)
    (mark, source) = byteOrderMark before

-- | What formatting a file comes to, with the file's own line endings put
-- back.
formattingOutcome ::
  -- | The file, as it is.
  Text ->
  -- | Its formatted text, each line ended by @\n@.
  Text ->
  Outcome
formattingOutcome before formatted
  | after == before = Unchanged
  | otherwise = Changed before after
  where
    after = setNewlineStyle (getNewlineStyle before) formatted

-- | Put a formatted file back, and only if it changed, counting it as failed
-- where it cannot be written.
writeBack :: (FilePath, Outcome) -> IO (FilePath, Outcome)
writeBack (path, outcome) = case outcome of
  Changed _ after ->
    (path,) . either (Failed . Unwritable path . reason) (const outcome)
      <$> try (writeByRename path (`BS.hPut` T.encodeUtf8 after) kept)
  _ -> pure (path, outcome)
  where
    reason = T.pack . ioeGetErrorString
    kept = const (pure True)

----------------------------------------------------------------------------
-- Outcomes

-- | What became of one file.
data Outcome
  = -- | The file did not need to change.
    Unchanged
  | -- | The file got formatted, the arguments are texts before and after.
    Changed Text Text
  | -- | Declined.
    Declined FormatError
  | -- | Failed to format.
    Failed FormatError

-- | Would formatting change the file?
differs :: Outcome -> Bool
differs = \case
  Changed{} -> True
  _ -> False

-- | Count a declined file as failed.
failIfDeclined :: Outcome -> Outcome
failIfDeclined = \case
  Declined e -> Failed e
  outcome -> outcome

-- | The exit code a run ends with, if it does not succeed: the lowest code
-- among the failures of formatting itself, else among all.
exitCodeOf :: [(FilePath, Outcome)] -> Maybe Int
exitCodeOf outcomes = fmap (snd . minimum) (nonEmpty ranked)
  where
    ranked =
      [ (not (formattingFailed e), formatErrorExitCode e)
      | (_, Failed e) <- outcomes
      ]
