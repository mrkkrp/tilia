{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The files a project lists besides the modules its components declare.
module Tilia.ExtraFilesSpec (spec) where

import Data.Functor ((<&>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Distribution.PackageDescription (BuildInfo (..))
import Distribution.Pretty (prettyShow)
import System.Directory (createDirectoryLink)
import System.FilePath (makeRelative, takeFileName, (</>))
import Test.Hspec

import Tilia.Cabal.Package (Adopter (..), PackageProblem (..))
import Tilia.Cabal.Project (Project (..))
import Tilia.Cabal.Target (projectComponents)
import Tilia.ExtraFiles
import Tilia.Format.Error (FormatError (..))
import Tilia.Ignore (newIgnored)
import Tilia.TestUtils (listingProject, listingTable, withProject)
import Tilia.Toml (TiliaTomlProblem (..), readTiliaToml, tiliaTomlFile)

spec :: Spec
spec = do
  describe "the entries of a table of files" $ do
    it "are none where the tilia.toml has no table of them" $
      entries [(tiliaTomlFile, "column-limit = 100\n")] `shouldReturn` Right []

    it "name what adopts their files, in the order written" $
      entries
        [ listingTable
            [ "\"examples/*.hs\" = \"lib:demo\"",
              "\"test/Shared/\" = \"test:spec\"",
              "\"scripts/\" = \"cabal-script\"",
              "\"stack/\" = \"stack-script\"",
              "\"script/\" = \"runghc-script\""
            ]
        ]
        `shouldReturn` Right
          ["demo", "spec", "cabal-script", "stack-script", "runghc-script"]

  describe "a table of files is refused where" $ do
    it "it is not the table of files" $
      entries [(tiliaTomlFile, "[extra-formatable-files]\n")]
        `shouldReturn` Left
          (TiliaTomlMalformed 1 "there is no table extra-formatable-files")

    it "a value names no component" $
      entries [listingTable ["\"a.hs\" = \"test:nope\""]]
        `shouldReturn` Left
          (TiliaTomlMalformed 4 "test:nope names no component of the project")

    it "a value names several components" $
      entries [listingTable ["\"a.hs\" = \"demo\""]]
        `shouldReturn` Left
          ( TiliaTomlMalformed
              4
              "demo names 2 components rather than one: demo:lib:demo, demo:test:spec"
          )

    it "a value is not a string" $
      entries [listingTable ["\"a.hs\" = true"]]
        `shouldReturn` Left
          ( TiliaTomlMalformed
              4
              "a.hs takes cabal-script, stack-script, runghc-script or a component, written as a target"
          )

    it "a key re-includes rather than selects" $
      entries [listingTable ["\"!a.hs\" = \"lib:demo\""]]
        `shouldReturn` Left
          (TiliaTomlMalformed 4 "!a.hs is not a pattern of files")

  describe "the files a table lists" $ do
    it "are the Haskell sources its patterns select, outside dist-newstyle and hidden directories" $
      listing [listingTable ["\"*\" = \"lib:demo\""]]
        `shouldReturn` [ ("examples/A.hs", "demo"),
                         ("examples/B.lhs", "demo"),
                         ("src/Demo.hs", "demo"),
                         ("test/Main.hs", "demo"),
                         ("test/Shared/Deep/T.hs", "demo")
                       ]

    it "leave out what lies under a pattern's directory without matching it" $
      listing
        [ listingTable ["\"examples/*.hs\" = \"lib:demo\""],
          ("examples/sub/X.hs", "x = 1\n")
        ]
        `shouldReturn` [("examples/A.hs", "demo")]

    it "go with the last entry whose pattern selects them" $
      listing
        [ listingTable
            ["\"examples/\" = \"test:spec\"", "\"A.hs\" = \"lib:demo\""]
        ]
        `shouldReturn` [("examples/A.hs", "demo"), ("examples/B.lhs", "spec")]

    it "take a Markdown file only where an entry that selects it names Markdown files" $
      listing
        [ listingTable ["\"*.md\" = \"test:spec\"", "\"docs/\" = \"lib:demo\""],
          ("README.md", "# Demo\n"),
          ("docs/Guide.md", "# Guide\n"),
          ("docs/Notes.markdown", "# Notes\n")
        ]
        `shouldReturn` [ ("README.md", "spec"),
                         ("docs/Guide.md", "spec")
                       ]

    it "leave out what the project's .tiliaignore files exclude" $
      listing
        [ listingTable ["\"examples/*.hs\" = \"lib:demo\""],
          (".tiliaignore", "B.lhs\nA.hs\n")
        ]
        `shouldReturn` []

    it "are not looked for past links to directories" $
      withProject (listingProject [listingTable ["\"*\" = \"lib:demo\""]]) $
        \p -> do
          createDirectoryLink
            (projectPath p </> "src")
            (projectPath p </> "linked")
          fmap fst <$> listingIn p
            `shouldReturn` [ "examples/A.hs",
                             "examples/B.lhs",
                             "src/Demo.hs",
                             "test/Main.hs",
                             "test/Shared/Deep/T.hs"
                           ]

  describe "a listed runghc script"
    $ it "needs no block"
    $ listing
      [ listingTable ["\"script/\" = \"runghc-script\""],
        ("script/Gen.hs", "main = pure ()\n")
      ]
      `shouldReturn` [("script/Gen.hs", "runghc-script")]

  describe "a listed stack script" $ do
    it "takes the build settings its header names"
      $ withProject
        ( listingProject
            [ listingTable ["\"stack/\" = \"stack-script\""],
              ("stack/S.hs", "#!/usr/bin/env stack\n-- stack script --package text\n")
            ]
        )
      $ \p -> do
        Right listed <- listedIn p
        fmap dependencies (Map.elems listed) `shouldBe` [["text"]]

    it "fails the run where it has no header" $
      unsettled
        [ listingTable ["\"stack/\" = \"stack-script\""],
          ("stack/S.hs", "main = pure ()\n")
        ]
        >>= \case
          Just (ScriptBlockMissing file header) ->
            (takeFileName file, header) `shouldBe` ("S.hs", "-- stack header")
          other -> expectationFailure ("listed " <> show other)

  describe "a listed cabal script" $ do
    it "takes the build settings its block names"
      $ withProject
        (listingProject [listingTable ["\"examples/\" = \"cabal-script\""]])
      $ \p -> do
        Right listed <- listedIn p
        fmap dependencies (Map.elems listed) `shouldBe` [["base"], ["base"]]

    it "fails the run where it has no block" $
      unsettled [scripts, ("scripts/S.hs", "main = pure ()\n")] >>= \case
        Just (ScriptBlockMissing file _) -> takeFileName file `shouldBe` "S.hs"
        other -> expectationFailure ("listed " <> show other)

    it "fails the run where its block does not parse" $
      unsettled [scripts, ("scripts/S.hs", "{- cabal:\nbuild-depends: {\n-}\n")]
        >>= \case
          Just (PackageMalformed file _) -> takeFileName file `shouldBe` "S.hs"
          other -> expectationFailure ("listed " <> show other)

-- | The name of the component that adopts a file, or of the kind of script
-- it is.
named :: Adopter ScriptType -> Text
named = \case
  AdoptingComponent _ _ name -> name
  CustomBuildInfo CabalScript -> "cabal-script"
  CustomBuildInfo StackScript -> "stack-script"
  CompilerDefaults -> "runghc-script"

-- | The name of the component that adopts a file, or of what else does.
adoptedBy :: Adopter a -> Text
adoptedBy = \case
  AdoptingComponent _ _ name -> name
  CustomBuildInfo _ -> "its own build settings"
  CompilerDefaults -> "runghc-script"

-- | What a file's own build settings make it depend on, if it has them.
dependencies :: Adopter BuildInfo -> [String]
dependencies = foldMap (fmap prettyShow . targetBuildDepends)

-- | What adopts the files of each entry of the table of files of a project
-- with these files besides a package of its own.
entries :: [(FilePath, Text)] -> IO (Either TiliaTomlProblem [Text])
entries files =
  withProject (listingProject files) $ \p -> do
    Right components <- projectComponents p
    Right toml <- readTiliaToml (projectPath p)
    pure (fmap (named . snd) <$> extraFilesIn components toml)

-- | The files a project with these files besides a package of its own lists,
-- under its root, each with what adopts it.
listing :: [(FilePath, Text)] -> IO [(FilePath, Text)]
listing files = withProject (listingProject files) listingIn

-- | The files a project lists, under its root, each with what adopts it.
listingIn :: Project -> IO [(FilePath, Text)]
listingIn p =
  listedIn p >>= \case
    Left _ -> fail "The files a project lists could not be read"
    Right listed ->
      pure
        [ (makeRelative (projectPath p) file, adoptedBy a)
        | (file, a) <- Map.toList listed
        ]

-- | Why a project with these files besides a package of its own cannot tell
-- what a file it lists is written in, if it cannot.
unsettled :: [(FilePath, Text)] -> IO (Maybe PackageProblem)
unsettled files =
  withProject (listingProject files) $ \p ->
    listedIn p <&> \case
      Left (NoPackage _ problem) -> Just problem
      _ -> Nothing

-- | The files a project lists, each with what adopts it.
listedIn ::
  Project -> IO (Either FormatError (Map FilePath (Adopter BuildInfo)))
listedIn p = do
  Right components <- projectComponents p
  Right toml <- readTiliaToml (projectPath p)
  Right listed <- pure (extraFilesIn components toml)
  ignored <- newIgnored (projectPath p)
  listedExtraFiles (projectPath p) ignored listed

-- | A @tilia.toml@ that lists the files under @scripts@ as cabal scripts.
scripts :: (FilePath, Text)
scripts = listingTable ["\"scripts/\" = \"cabal-script\""]
