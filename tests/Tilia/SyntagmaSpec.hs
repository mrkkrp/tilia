{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a run reads about the project it formats.
module Tilia.SyntagmaSpec (spec) where

import Data.Text (Text)
import System.FilePath (makeRelative, takeFileName)
import Test.Hspec

import Tilia.Cabal.Package (PackageProblem (..))
import Tilia.Cabal.Project (Project (..))
import Tilia.Cabal.Target (Kind (..), Target (..))
import Tilia.Format.Error (FormatError (..))
import Tilia.Syntagma
import Tilia.TestUtils (listingProject, listingTable, withProject)
import Tilia.Toml (TiliaTomlProblem (..), tiliaTomlFile)

spec :: Spec
spec = do
  describe "the files the targets select" $ do
    it "are the modules of the components they name" $
      selected [] [Everything] `shouldReturn` ["src/Demo.hs", "test/Main.hs"]

    it "take the files the project lists for those components" $ do
      let table =
            listingTable
              [ "\"examples/*.hs\" = \"lib:demo\"",
                "\"test/Shared/\" = \"test:spec\""
              ]
      selected [table] [Everything]
        `shouldReturn` [ "examples/A.hs",
                         "src/Demo.hs",
                         "test/Main.hs",
                         "test/Shared/Deep/T.hs"
                       ]
      selected [table] [Qualified Nothing Test "spec"]
        `shouldReturn` ["test/Main.hs", "test/Shared/Deep/T.hs"]
      selected [table] [Called "demo"]
        `shouldReturn` [ "examples/A.hs",
                         "src/Demo.hs",
                         "test/Main.hs",
                         "test/Shared/Deep/T.hs"
                       ]

    it "take the scripts the project lists under all alone" $ do
      let table =
            listingTable
              [ "\"examples/A.hs\" = \"cabal-script\"",
                "\"examples/B.lhs\" = \"runghc-script\""
              ]
      selected [table] [Everything]
        `shouldReturn` [ "examples/A.hs",
                         "examples/B.lhs",
                         "src/Demo.hs",
                         "test/Main.hs"
                       ]
      selected [table] [Called "demo"]
        `shouldReturn` ["src/Demo.hs", "test/Main.hs"]

  describe "reading a project" $ do
    it "fails where its table of files is refused" $
      failure [(tiliaTomlFile, "[extra-formatable-files]\n")] >>= \case
        Just (InvalidTiliaToml file (TiliaTomlMalformed 1 why)) ->
          (takeFileName file, why)
            `shouldBe` ( tiliaTomlFile,
                         "there is no table extra-formatable-files"
                       )
        _ -> expectationFailure "read otherwise"

    it "fails where a cabal script it lists cannot be read" $
      failure
        [ listingTable ["\"scripts/\" = \"cabal-script\""],
          ("scripts/S.hs", "main = pure ()\n")
        ]
        >>= \case
          Just (NoPackage _ (ScriptBlockMissing file _)) ->
            takeFileName file `shouldBe` "S.hs"
          _ -> expectationFailure "read otherwise"

-- | What the targets select in a project with these files besides a
-- package of its own, under its root.
selected :: [(FilePath, Text)] -> [Target] -> IO [FilePath]
selected files targets =
  withProject (listingProject files) $ \p ->
    readSyntagma (projectPath p) >>= \case
      Left _ -> fail "The project could not be read"
      Right syntagma ->
        filesSelectedBy syntagma targets >>= \case
          Left _ -> fail "The targets select nothing"
          Right found -> pure (makeRelative (projectPath p) <$> found)

-- | Why a project with these files besides a package of its own cannot be
-- read, if it cannot.
failure :: [(FilePath, Text)] -> IO (Maybe FormatError)
failure files =
  withProject (listingProject files) $ \p ->
    either Just (const Nothing) <$> readSyntagma (projectPath p)
