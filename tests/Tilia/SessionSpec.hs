{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | What a run works out once, before it formats any file.
module Tilia.SessionSpec (spec) where

import Data.Choice (Choice, pattern Do, pattern Don't)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Version (makeVersion)
import GHC.LanguageExtensions.Type (Extension (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Format (formatSource)
import Tilia.Format.Error (FormatError, formatErrorExitCode)
import Tilia.Pragma (Defaults (..))
import Tilia.Session
import Tilia.Settings (Settings (..))
import Tilia.Syntagma (Syntagma (..), readSyntagma)
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.TestUtils (withOpsProject)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = do
  describe "compiledSession" $ do
    it "fails where no project is above the file" $
      withSystemTempDirectory "tilia-session" $ \dir ->
        failedWith <$> compiled (Don't #checkAst) (dir </> "A.hs")
          `shouldReturn` Just 2

    it "fails where a .cabal file of the project does not parse" $
      withOpsProject [] $ \project -> do
        writeUtf8File
          (project </> "fake.cabal")
          "library\n  exposed-modules: {\n"
        failedWith <$> compiled (Don't #checkAst) (project </> opsFile)
          `shouldReturn` Just 4

    it "fails where the project's cabal.project does not parse" $
      withOpsProject [("cabal.project", "packages: {\n")] $ \project ->
        failedWith <$> compiled (Don't #checkAst) (project </> opsFile)
          `shouldReturn` Just 4

    it "fails where the project's tilia.toml cannot be used" $
      withOpsProject [("tilia.toml", "column-limit = 0\n")] $ \project ->
        failedWith <$> compiled (Don't #checkAst) (project </> opsFile)
          `shouldReturn` Just 5

    it "reads the project's tilia.toml" $
      withOpsProject [("tilia.toml", "column-limit = 20\n")] $ \project -> do
        Right session <- compiled (Don't #checkAst) (project </> opsFile)
        settingsColumnLimit (syntagmaSettings (sessionSyntagma session))
          `shouldBe` 20

    it "knows which of the project's packages declares each of its modules" $
      withOpsProject [] $ \project -> do
        Right session <- compiled (Don't #checkAst) (project </> opsFile)
        syntagmaOwnModules (sessionSyntagma session)
          `shouldBe` Map.singleton "Ops" (Set.singleton "fake")

    it "puts the extensions it is given in force in every file" $
      withOpsProject [] $ \project -> do
        Right session <- compiled (Don't #checkAst) (project </> opsFile)
        fmap defaultsInForce <$> sessionPackage session (project </> opsFile)
          `shouldReturn` Right (Set.fromList [ImplicitPrelude, LambdaCase])

    it "checks the AST of each branch where asked to, and not otherwise" $
      withOpsProject [] $ \project -> do
        Right checking <- compiled (Do #checkAst) (project </> opsFile)
        Right trusting <- compiled (Don't #checkAst) (project </> opsFile)
        fmap sessionCheckAst [checking, trusting]
          `shouldBe` [EachCppBranch, NoAstCheck]

  describe "fixityNotesOf" $ do
    it "is empty where no account was asked for" $
      withOpsProject [] $ \project -> do
        session <- planned (Don't #debugFixity) project
        _ <- formatSource session (project </> usesFile) usesOps
        fixityNotesOf session `shouldReturn` Map.empty

    it "holds an account of each file formatted where one was asked for" $
      withOpsProject [] $ \project -> do
        session <- planned (Do #debugFixity) project
        _ <- formatSource session (project </> usesFile) usesOps
        Map.keys <$> fixityNotesOf session
          `shouldReturn` [project </> usesFile]

-- | The module of 'withOpsProject' that declares @<+>@.
opsFile :: FilePath
opsFile = "src" </> "Ops.hs"

-- | A module of the project of 'withOpsProject' that does not exist yet.
usesFile :: FilePath
usesFile = "src" </> "Uses.hs"

-- | A module that uses @<+>@.
usesOps :: Text
usesOps = "module Uses where\nimport Ops\nx=a <+> b\n"

-- | The status a session that could not be settled exits with, if it could
-- not be.
failedWith :: Either FormatError a -> Maybe Int
failedWith = either (Just . formatErrorExitCode) (const Nothing)

-- | The session for a file of a component that compiling says puts
-- @ImplicitPrelude@ and @LambdaCase@ in force.
compiled ::
  -- | Whether to check the AST.
  Choice "checkAst" ->
  -- | The file.
  FilePath ->
  IO (Either FormatError Session)
compiled checkAst file =
  compiledSession
    file
    Compiled
      { compiledExtensions = [ImplicitPrelude, LambdaCase],
        compiledWith = makeVersion [9, 14, 1],
        compiledPackages = Map.empty,
        compiledInterface = const (pure Nothing)
      }
    checkAst
    (Don't #checkIdempotence)

-- | The session a run works out for a project, from its build plan.
planned ::
  -- | Whether to keep an account of how each file's fixities were settled.
  Choice "debugFixity" ->
  -- | The project's directory.
  FilePath ->
  IO Session
planned debugFixity project = do
  Right syntagma <- readSyntagma project
  Right session <-
    newSession
      syntagma
      (Don't #useCache)
      (Don't #download)
      (Don't #checkAst)
      (Don't #checkIdempotence)
      debugFixity
      noProgressReporting
  pure session
