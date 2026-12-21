{-# LANGUAGE OverloadedStrings #-}

-- | Finding the project a file belongs to.
module Tilia.Cabal.ProjectSpec (spec) where

import System.FilePath ((</>))
import Test.Hspec

import Tilia.Cabal.Project
import Tilia.TestUtils (withFiles)

spec :: Spec
spec = do
  describe "in this repository" $ do
    it "finds the root from the root" $ do
      root <- findProject "."
      (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "finds the root from a nested source directory" $ do
      root <- findProject "src/Tilia/Doc"
      (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "finds the root from a file rather than a directory" $ do
      root <- findProject "src/Tilia/Fixity.hs"
      (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "returns the same directory however it is reached" $ do
      a <- findProject "."
      b <- findProject "tests/Tilia"
      c <- findProject "src/Tilia/Doc/Internal.hs"
      (projectPath <$> a, projectPath <$> b)
        `shouldBe` (projectPath <$> a, projectPath <$> c)
      (projectPath <$> b) `shouldBe` (projectPath <$> c)

  describe "marker precedence" $ do
    it "prefers cabal.project to a bare .cabal file" $
      withFiles [("cabal.project", ""), ("thing.cabal", "")] $ \dir -> do
        root <- findProject dir
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "accepts a bare .cabal file when there is no project" $
      withFiles [("thing.cabal", "")] $ \dir -> do
        root <- findProject dir
        (projectMarker <$> root) `shouldBe` Just (PackageFile "thing.cabal")

    it "passes over a stack.yaml, which cabal does not read" $
      withFiles [("stack.yaml", ""), ("thing.cabal", "")] $ \dir -> do
        root <- findProject dir
        (projectMarker <$> root) `shouldBe` Just (PackageFile "thing.cabal")

    it "climbs out of a stack project to the package it is asked about" $
      withFiles [("stack.yaml", ""), ("packages/inner/inner.cabal", "")] $
        \dir -> do
          root <- findProject (dir </> "packages" </> "inner")
          projectPath <$> root `shouldBe` Just (dir </> "packages" </> "inner")

    it "climbs past a package to the project that contains it"
      $ withFiles
        [ ("cabal.project", ""),
          ("packages/inner/placeholder", "")
        ]
      $ \dir -> do
        root <- findProject (dir </> "packages" </> "inner")
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "climbs past a package that has its own .cabal"
      $ withFiles
        [ ("cabal.project", ""),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findProject (dir </> "packages" </> "inner")
        (projectPath <$> root) `shouldBe` Just dir
        (projectMarker <$> root) `shouldBe` Just ProjectFile

    it "takes the nearest project of the ones above"
      $ withFiles
        [ ("cabal.project", ""),
          ("packages/inner/cabal.project", ""),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findProject (dir </> "packages" </> "inner")
        projectPath <$> root `shouldBe` Just (dir </> "packages" </> "inner")

    it "takes the nearest package when no project is above either"
      $ withFiles
        [ ("outer.cabal", ""),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findProject (dir </> "packages" </> "inner")
        (projectMarker <$> root) `shouldBe` Just (PackageFile "inner.cabal")

    it "climbs to a project past a package that is not the one asked about"
      $ withFiles
        [ ("cabal.project", ""),
          ("outer.cabal", ""),
          ("packages/inner/inner.cabal", "")
        ]
      $ \dir -> do
        root <- findProject (dir </> "packages" </> "inner")
        (projectMarker <$> root) `shouldBe` Just ProjectFile

  describe "a file that does not exist yet" $
    it "belongs to the project of the directory it would be in" $
      withFiles [("cabal.project", ""), ("src/A.hs", "module A where\n")] $
        \dir -> do
          root <- findProject (dir </> "src" </> "New.hs")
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
        ("more.config", "packages: two\n")
      ]
    $ \dir -> do
      Just project <- findProject dir
      fmap fst (projectConfigFiles project)
        `shouldBe` [dir </> "cabal.project", dir </> "more.config"]

  describe "no project" $
    it "gives up rather than guessing" $
      withFiles [("lonely/Thing.hs", "module Thing where")] $ \dir -> do
        root <- findProject (dir </> "lonely")
        case root of
          Nothing -> pure ()
          Just found ->
            projectPath found `shouldNotBe` (dir </> "lonely")
