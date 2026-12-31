{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Finding the project a file belongs to: its configuration and its
-- packages.
module Tilia.Cabal.ProjectSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (canonicalizePath)
import System.FilePath ((</>))
import Test.Hspec

import Tilia.Cabal.Project
import Tilia.Format.Error (describeFormatError, projectOrFormatError)
import Tilia.Terminal.Palette (Coloration (Plain))
import Tilia.TestUtils (withFiles)

spec :: Spec
spec = do
  describe "in this repository" $ do
    it "finds the root from the root" $ do
      root <- findWellFormed "."
      (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "finds the root from a nested source directory" $ do
      root <- findWellFormed "src/Tilia/Doc"
      (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "finds the root from a file rather than a directory" $ do
      root <- findWellFormed "src/Tilia/Fixity.hs"
      (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "returns the same directory however it is reached" $ do
      a <- findWellFormed "."
      b <- findWellFormed "tests/Tilia"
      c <- findWellFormed "src/Tilia/Doc/Internal.hs"
      (projectPath <$> a, projectPath <$> b)
        `shouldBe` (projectPath <$> a, projectPath <$> c)
      (projectPath <$> b) `shouldBe` (projectPath <$> c)

  describe "marker precedence" $ do
    it "prefers cabal.project to a bare .cabal file" $
      withFiles [("cabal.project", "packages: .\n"), ("thing.cabal", "")] $
        \dir -> do
          root <- findWellFormed dir
          (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "accepts a bare .cabal file when there is no project" $
      withFiles [("thing.cabal", "")] $ \dir -> do
        root <- findWellFormed dir
        (projectMarker <$> root) `shouldBe` Just (PackageFile "thing.cabal")

    it "settles on a tilia.toml nearer than a cabal.project"
      $ withFiles
        [ ("cabal.project", "packages: inner\n"),
          ("inner/inner.cabal", ""),
          ("inner/tilia.toml", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "inner")
        (projectPath <$> root) `shouldBe` Just (dir </> "inner")
        (projectMarker <$> root) `shouldBe` Just (PackageFile "inner.cabal")

    it "passes over a tilia.toml above a cabal.project"
      $ withFiles
        [ ("tilia.toml", ""),
          ("proj/cabal.project", "packages: .\n"),
          ("proj/p.cabal", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "proj")
        (projectPath <$> root) `shouldBe` Just (dir </> "proj")
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "takes a cabal.project beside a tilia.toml"
      $ withFiles
        [ ("cabal.project", "packages: .\n"),
          ("tilia.toml", ""),
          ("p.cabal", "")
        ]
      $ \dir -> do
        root <- findWellFormed dir
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "takes a lone tilia.toml as a project of no packages" $
      withFiles [("tilia.toml", ""), ("scripts/S.hs", "")] $ \dir -> do
        root <- findWellFormed (dir </> "scripts")
        (projectPath <$> root) `shouldBe` Just dir
        (projectMarker <$> root) `shouldBe` Just TiliaTomlFile
        (projectPackages <$> root) `shouldBe` Just []

    it "passes over a stack.yaml, which cabal does not read" $
      withFiles [("stack.yaml", ""), ("thing.cabal", "")] $ \dir -> do
        root <- findWellFormed dir
        (projectMarker <$> root) `shouldBe` Just (PackageFile "thing.cabal")

    it "climbs out of a stack project to the package it is asked about" $
      withFiles [("stack.yaml", ""), ("packages/inner/inner.cabal", "")] $
        \dir -> do
          root <- findWellFormed (dir </> "packages" </> "inner")
          projectPath <$> root `shouldBe` Just (dir </> "packages" </> "inner")

    it "climbs past a package to the project that contains it"
      $ withFiles
        [ ("cabal.project", "packages: .\n"),
          ("thing.cabal", ""),
          ("packages/inner/placeholder", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "packages" </> "inner")
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "climbs past a package that has its own .cabal"
      $ withFiles
        [ ("cabal.project", "packages: packages/inner\n"),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "packages" </> "inner")
        (projectPath <$> root) `shouldBe` Just dir
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "takes the nearest project of the ones above"
      $ withFiles
        [ ("cabal.project", ""),
          ("packages/inner/cabal.project", "packages: .\n"),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "packages" </> "inner")
        projectPath <$> root `shouldBe` Just (dir </> "packages" </> "inner")

    it "takes the nearest package when no project is above either"
      $ withFiles
        [ ("outer.cabal", ""),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "packages" </> "inner")
        (projectMarker <$> root) `shouldBe` Just (PackageFile "inner.cabal")

    it "climbs to a project past a package that is not the one asked about"
      $ withFiles
        [ ("cabal.project", "packages: .\n"),
          ("outer.cabal", ""),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findWellFormed (dir </> "packages" </> "inner")
        (projectMarker <$> root) `shouldBe` Just ProjectFile

  describe "a file that does not exist yet"
    $ it "belongs to the project of the directory it would be in"
    $ withFiles
      [ ("cabal.project", "packages: .\n"),
        ("a.cabal", ""),
        ("src/A.hs", "module A where\n")
      ]
    $ \dir -> do
      root <- findWellFormed (dir </> "src" </> "New.hs")
      (projectPath <$> root) `shouldBe` Just dir

  describe "the configuration files of a project"
    $ it "pass over an import that cannot be read, absent or a URL"
    $ withFiles
      [ ( "cabal.project",
          "packages: one\n\
          \import: absent.config\n\
          \import: https://example.com/remote.config\n\
          \import: more.config\n"
        ),
        ("more.config", "packages: two\n"),
        ("one/one.cabal", ""),
        ("two/two.cabal", "")
      ]
    $ \dir -> do
      Just project <- findWellFormed dir
      fmap fst (projectConfigFiles project)
        `shouldBe` [dir </> "cabal.project", dir </> "more.config"]

  describe "a configuration file that does not parse" $ do
    it "is reported with the project and the file" $
      withFiles [("cabal.project", "packages: {\n")] $ \dir -> do
        root <- canonicalizePath dir
        findProject dir >>= \case
          Just (Left (MalformedProject path (ProjectDoesNotParse file _))) ->
            (path, file) `shouldBe` (root, root </> "cabal.project")
          found -> expectationFailure ("found " <> show found)

    it "is said to not parse, with what the parser said" $
      withFiles [("cabal.project", "packages: one\nfoo bar: baz\n")] $ \dir ->
        failure dir >>= \said -> do
          said `shouldSatisfy` T.isInfixOf "cabal.project does not parse:"
          said `shouldSatisfy` T.isInfixOf "line 2, column 5"

    it "is said to not parse where it is imported"
      $ withFiles
        [ ("cabal.project", "packages: one\nimport: more.config\n"),
          ("more.config", "foo bar: baz\n")
        ]
      $ \dir ->
        failure dir
          >>= (`shouldSatisfy` T.isInfixOf "more.config does not parse:")

  describe "a cabal.project naming nothing that exists" $
    it "is said to name no packages" $
      withFiles [("cabal.project", "packages: nowhere\n")] $ \dir ->
        failure dir
          >>= (`shouldSatisfy` T.isInfixOf "names no packages that exist")

  describe "no project" $
    it "gives up rather than guessing" $
      withFiles [("lonely/Thing.hs", "module Thing where")] $ \dir -> do
        root <- findWellFormed (dir </> "lonely")
        case root of
          Nothing -> pure ()
          Just found ->
            projectPath found `shouldNotBe` (dir </> "lonely")

-- | The project around a path, failing where its configuration does not
-- parse.
findWellFormed :: FilePath -> IO (Maybe Project)
findWellFormed path = traverse (either (fail . show) pure) =<< findProject path

-- | What a run is told where the project around a path cannot be used.
failure :: FilePath -> IO Text
failure path =
  either (describeFormatError Plain) (const "") . projectOrFormatError path
    <$> findProject path
