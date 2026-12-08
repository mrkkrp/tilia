{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Working with cabal targets.
module Tilia.Cabal.TargetSpec (spec) where

import Data.List (isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (addUTCTime)
import System.Directory (getModificationTime, setModificationTime)
import System.FilePath (isPathSeparator, makeRelative, takeFileName, (</>))
import Test.Hspec

import Tilia.Cabal.Project (Marker (..), ProjectRoot (..), findProjectRoot)
import Tilia.Cabal.Target
import Tilia.TestUtils (withFiles)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = do
  describe "reading a target as it was written" $ do
    it "takes all as everything" $
      parseTarget "all" `shouldBe` Right Everything

    it "takes a bare word as a name that may be either" $
      parseTarget "tilia" `shouldBe` Right (Called "tilia")

    it "takes each kind of component" $ do
      parseTarget "lib:tilia" `shouldBe` Right (Qualified Nothing Lib "tilia")
      parseTarget "flib:tilia" `shouldBe` Right (Qualified Nothing FLib "tilia")
      parseTarget "exe:tilia" `shouldBe` Right (Qualified Nothing Exe "tilia")
      parseTarget "test:tests" `shouldBe` Right (Qualified Nothing Test "tests")
      parseTarget "bench:speed"
        `shouldBe` Right (Qualified Nothing Bench "speed")

    it "takes every spelling of a kind cabal takes, in any case" $ do
      parseTarget "library:tilia"
        `shouldBe` Right (Qualified Nothing Lib "tilia")
      parseTarget "foreign-library:tilia"
        `shouldBe` Right (Qualified Nothing FLib "tilia")
      parseTarget "executable:tilia"
        `shouldBe` Right (Qualified Nothing Exe "tilia")
      parseTarget "tst:tests" `shouldBe` Right (Qualified Nothing Test "tests")
      parseTarget "test-suite:tests"
        `shouldBe` Right (Qualified Nothing Test "tests")
      parseTarget "benchmark:speed"
        `shouldBe` Right (Qualified Nothing Bench "speed")
      parseTarget "LIB:tilia" `shouldBe` Right (Qualified Nothing Lib "tilia")

    it "takes a package in front of the kind" $
      parseTarget "tilia:lib:tilia"
        `shouldBe` Right (Qualified (Just "tilia") Lib "tilia")

    it "takes a name with a Haskell source extension as a file" $ do
      parseTarget "src/A.hs" `shouldBe` Right (File "src/A.hs")
      parseTarget "B.hs-boot" `shouldBe` Right (File "B.hs-boot")
      parseTarget "C.hsig" `shouldBe` Right (File "C.hsig")

    it "ignores space around it" $
      parseTarget "  lib:tilia  "
        `shouldBe` Right (Qualified Nothing Lib "tilia")

    it "refuses an empty target" $
      parseTarget "" `shouldSatisfy` failed

    it "refuses a kind it does not know" $
      parseTarget "doc:thing" `shouldSatisfy` failed

    it "refuses more colons than it can account for" $
      parseTarget "a:lib:b:c" `shouldSatisfy` failed

    it "says what it would have accepted" $
      case parseTarget "doc:thing" of
        Left why -> why `shouldSatisfy` T.isInfixOf "lib:"
        Right _ -> expectationFailure "should not have parsed"

  describe "reading the targets written on the command line" $ do
    it "takes none at all as everything" $
      parseTargets [] `shouldBe` Right [Everything]

    it "reads each of them" $
      parseTargets ["lib:tilia", "src/A.hs"]
        `shouldBe` Right [Qualified Nothing Lib "tilia", File "src/A.hs"]

    it "refuses them where it refuses one" $
      parseTargets ["src/A.hs", "doc:thing"] `shouldSatisfy` failed

  describe "against this very project" $ do
    root <- runIO (findProjectRoot ".")
    case root of
      Nothing ->
        it "needs a project" $
          expectationFailure "no project above the working directory"
      Just here -> do
        it "is rooted at the cabal.project, not the .cabal file" $
          prMarker here `shouldBe` ProjectFile

        it "finds the four components this package declares" $
          componentsOfTarget here Everything >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right cs ->
              sort (fmap (\c -> (componentKind c, componentName c)) cs)
                `shouldBe` sort
                  [ (Lib, "tilia"),
                    (Exe, "tilia"),
                    (Test, "tests"),
                    (Bench, "bench")
                  ]

        it "narrows to one component when asked for one" $
          filesOfTargets here [Qualified Nothing Lib "tilia"] >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right files ->
              files
                `shouldSatisfy` any ("src/Tilia/Cabal/Target.hs" `isSuffixOf`)

        it "selects no component for a file" $
          componentsOfTarget here (File "app/Main.hs")
            >>= either
              (expectationFailure . T.unpack . describeTargetProblem)
              (`shouldSatisfy` null)

        it "selects a file named on its own and nothing else" $
          fmap (fmap (makeRelative (prPath here)))
            <$> filesOfTargets here [File "src/Tilia/Cabal/Target.hs"]
            `shouldReturn` Right ["src/Tilia/Cabal/Target.hs"]

        it "selects a file once, however often the targets select it" $
          fmap (fmap (makeRelative (prPath here)))
            <$> filesOfTargets
              here
              [ Qualified Nothing Exe "tilia",
                File "app/Main.hs",
                File "./app/Main.hs"
              ]
            `shouldReturn` Right ["app/Main.hs"]

        it "takes the package name as all of its components" $
          componentsOfTarget here (Called "tilia") >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right cs -> length cs `shouldBe` 4

        it "refuses a target the project does not hold, and says what it does" $
          componentsOfTarget here (Called "nothing-like-this") >>= \case
            Right cs ->
              expectationFailure
                ("matched " <> show (length cs) <> " components")
            Left problem -> do
              let said = describeTargetProblem problem
              said `shouldSatisfy` T.isInfixOf "tilia:lib:tilia"
              said `shouldSatisfy` T.isInfixOf "tilia:test:tests"
              said `shouldSatisfy` T.isInfixOf "\n  all"

        it "finds this module among the test component's files" $
          filesOfTargets here [Qualified Nothing Test "tests"] >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right files ->
              fmap takeFileName files `shouldSatisfy` elem "TargetSpec.hs"

        it "finds only Haskell in it" $
          filesOfTargets here [Everything] >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right files ->
              filter (not . haskell) files `shouldBe` []

        it "does not wander into the build directory" $
          filesOfTargets here [Everything] >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right files ->
              filter (T.isInfixOf "dist-newstyle" . T.pack) files `shouldBe` []

  describe "against a project made up for the purpose" $ do
    it "reads the packages a cabal.project names"
      $ withProject
        [ ("cabal.project", "packages: one two\n"),
          ("one/one.cabal", package "one" "src"),
          ("one/src/A.hs", "module A where\n"),
          ("two/two.cabal", package "two" "lib"),
          ("two/lib/B.hs", "module B where\n")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "reads a package an entry goes up to"
      $ withProject
        [ ("proj/cabal.project", "packages: ../lib\n"),
          ("lib/lib.cabal", packageWith "lib" ["src"] ["L"]),
          ("lib/src/L.hs", "module L where\n")
        ]
      $ \root -> do
        let project = ProjectRoot (prPath root </> "proj") ProjectFile
        filesOfTargets project [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            fmap takeFileName files `shouldBe` ["L.hs"]

    it "reads a package an absolute entry names with forward slashes"
      $ withProject
        [ ("proj/cabal.project", ""),
          ("lib/lib.cabal", package "lib" "src")
        ]
      $ \root -> do
        let entry = T.map forward (T.pack (prPath root </> "lib"))
        writeUtf8File
          (prPath root </> "proj" </> "cabal.project")
          ("packages: " <> entry <> "\n")
        componentsOfTarget
          (ProjectRoot (prPath root </> "proj") ProjectFile)
          Everything
          >>= \case
            Left problem ->
              expectationFailure (T.unpack (describeTargetProblem problem))
            Right cs -> fmap componentPackage cs `shouldBe` ["lib"]

    it "reads a package in a directory whose name begins with a dot"
      $ withProject
        [ ("cabal.project", "packages: .hidden\n"),
          (".hidden/hidden.cabal", package "hidden" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> fmap componentPackage cs `shouldBe` ["hidden"]

    it "expands a glob in the packages field"
      $ withProject
        [ ("cabal.project", "packages: pkgs/*/*.cabal\n"),
          ("pkgs/one/one.cabal", package "one" "src"),
          ("pkgs/two/two.cabal", package "two" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "expands a component with more than one star in it"
      $ withProject
        [ ("cabal.project", "packages: pkgs/*-*\n"),
          ("pkgs/one-a/one.cabal", package "one" "src"),
          ("pkgs/two-b/two.cabal", package "two" "src"),
          ("pkgs/three/three.cabal", package "three" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "reads a quoted entry as a Haskell string, as cabal does"
      $ withProject
        [ ( "cabal.project",
            "packages: \"one\", \"my two\", 'four', \"p\\x6Bgs/t*\"\n"
          ),
          ("one/one.cabal", package "one" "src"),
          ("my two/two.cabal", package "two" "src"),
          ("pkgs/three/three.cabal", package "three" "src"),
          ("'four'/four.cabal", package "four" "src"),
          ("pkgs/five/five.cabal", package "five" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs ->
            sort (fmap componentPackage cs)
              `shouldBe` ["four", "one", "three", "two"]

    it "expands a double star to any depth, none included"
      $ withProject
        [ ("cabal.project", "packages: pkgs/**/*.cabal\n"),
          ("pkgs/one.cabal", package "one" "src"),
          ("pkgs/a/two.cabal", package "two" "src"),
          ("pkgs/a/b/three.cabal", package "three" "src"),
          ("other/four.cabal", package "four" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs ->
            sort (fmap componentPackage cs) `shouldBe` ["one", "three", "two"]

    it "passes over a package a comment has taken out"
      $ withProject
        [ ("cabal.project", "packages:\n  one\n  -- two\n"),
          ("one/one.cabal", package "one" "src"),
          ("two/two.cabal", package "two" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> fmap componentPackage cs `shouldBe` ["one"]

    it "reads a packages field continued onto later lines"
      $ withProject
        [ ("cabal.project", "packages:\n  one\n  two\n"),
          ("one/one.cabal", package "one" "src"),
          ("two/two.cabal", package "two" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "reads one continued with tabs, as cabal itself does"
      $ withProject
        [ ("cabal.project", "packages:\n\tone\n\ttwo\n"),
          ("one/one.cabal", package "one" "src"),
          ("two/two.cabal", package "two" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "finds one a conditional has put inside a section"
      $ withProject
        [ ("cabal.project", "if impl(ghc >= 9.4)\n  packages: one\n"),
          ("one/one.cabal", package "one" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> fmap componentPackage cs `shouldBe` ["one"]

    it "reads the packages the files it imports name, as cabal does"
      $ withProject
        [ ("cabal.project", "packages: one\nimport: config/more.config\n"),
          ("config/more.config", "packages: two\nimport: last.config\n"),
          ("config/last.config", "packages: three\n"),
          ("one/one.cabal", package "one" "src"),
          ("two/two.cabal", package "two" "src"),
          ("three/three.cabal", package "three" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs ->
            sort (fmap componentPackage cs) `shouldBe` ["one", "three", "two"]

    it "reads the packages a cabal.project.local adds, as cabal does"
      $ withProject
        [ ("cabal.project", "packages: one\n"),
          ("cabal.project.local", "packages: two\n"),
          ("one/one.cabal", package "one" "src"),
          ("two/two.cabal", package "two" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "reads a cabal.project.local beside a package with no cabal.project"
      $ withProject
        [ ("one.cabal", package "one" "src"),
          ("cabal.project.local", "packages: two\n"),
          ("two/two.cabal", package "two" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> sort (fmap componentPackage cs) `shouldBe` ["one", "two"]

    it "reads a file imported in a cycle once"
      $ withProject
        [ ("cabal.project", "packages: one\nimport: more.config\n"),
          ("more.config", "import: ./cabal.project\n"),
          ("one/one.cabal", package "one" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs -> fmap componentPackage cs `shouldBe` ["one"]

    it "looks in every source directory a component names"
      $ withProject
        [ ("only.cabal", packageWith "only" ["src", "gen"] ["A", "B"]),
          ("src/A.hs", "module A where\n"),
          ("gen/B.hs", "module B where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            sort (fmap takeFileName files) `shouldBe` ["A.hs", "B.hs"]

    it "spells a path through a dot source directory without the dot"
      $ withProject
        [ ("only.cabal", packageWith "only" ["."] ["A", "Nested.B"]),
          ("A.hs", "module A where\n"),
          ("Nested/B.hs", "module Nested.B where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            filter (T.isInfixOf "/./" . T.pack) files `shouldBe` []

    it "spells a path through a dot-slash source directory without the dot"
      $ withProject
        [ ("only.cabal", packageWith "only" ["./"] ["A"]),
          ("A.hs", "module A where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            files `shouldBe` [prPath root </> "A.hs"]

    it "names a file once even when two components reach it"
      $ withProject
        [ ("both.cabal", twoComponents),
          ("app/One.hs", "module Main where\n"),
          ("app/Two.hs", "module Main where\n"),
          ("app/Shared.hs", "module Shared where\n")
        ]
      $ \root -> do
        fmap length <$> componentsOfTarget root Everything
          `shouldReturn` Right 2
        fmap (fmap takeFileName) <$> filesOfTargets root [Everything]
          `shouldReturn` Right ["One.hs", "Shared.hs", "Two.hs"]

    it "selects a Haskell file a module includes, and no other"
      $ withProject
        [ ("only.cabal", packageWith "only" ["src"] ["A"]),
          ("src/A.hs", including "A"),
          ("src/T.hs", "a = ()\n"),
          ("src/Unused.hs", "b = ()\n")
        ]
      $ \root ->
        fmap (fmap takeFileName) <$> filesOfTargets root [Everything]
          `shouldReturn` Right ["A.hs", "T.hs"]

    it "selects what a component includes only with that component"
      $ withProject
        [ ("both.cabal", twoComponents),
          ("app/One.hs", including "Main"),
          ("app/Two.hs", "module Main where\n"),
          ("app/Shared.hs", "module Shared where\n"),
          ("app/T.hs", "a = ()\n")
        ]
      $ \root -> do
        fmap (fmap takeFileName) <$> filesOfTargets root [Called "one"]
          `shouldReturn` Right ["One.hs", "Shared.hs", "T.hs"]
        fmap (fmap takeFileName) <$> filesOfTargets root [Called "two"]
          `shouldReturn` Right ["Shared.hs", "Two.hs"]

    it "names a file once when two packages reach its directory differently"
      $ withProject
        [ ("cabal.project", "packages: one two\n"),
          ("one/one.cabal", packageWith "one" ["src", "shared"] ["A", "Common"]),
          ("one/src/A.hs", "module A where\n"),
          ("one/shared/Common.hs", "module Common where\n"),
          ("two/two.cabal", packageWith "two" ["src", "../one/shared"] ["B", "Common"]),
          ("two/src/B.hs", "module B where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            files
              `shouldBe` fmap
                (prPath root </>)
                ["one/shared/Common.hs", "one/src/A.hs", "two/src/B.hs"]

    it "leaves out files no component declares"
      $ withProject
        [ ("only.cabal", packageWith "only" ["."] ["A"]),
          ("A.hs", "module A where\n"),
          ("Stray.hs", "module Stray where\n"),
          ("data/Example.hs", "main = pure ()\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            fmap takeFileName files `shouldBe` ["A.hs"]

    it "takes the boot file and signature of a declared module"
      $ withProject
        [ ("only.cabal", packageWith "only" ["src"] ["A", "B"]),
          ("src/A.hs", "module A where\n"),
          ("src/A.hs-boot", "module A where\n"),
          ("src/B.hsig", "signature B where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            fmap takeFileName files `shouldBe` ["A.hs", "A.hs-boot", "B.hsig"]

    it "takes what every conditional branch declares"
      $ withProject
        [ ("only.cabal", conditional),
          ("src/A.hs", "module A where\n"),
          ("unix/B.hs", "module B where\n"),
          ("windows/C.hs", "module C where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            fmap takeFileName files `shouldBe` ["A.hs", "B.hs", "C.hs"]

    it "looks for inherited modules in the directories a branch adds"
      $ withProject
        [ ("only.cabal", platformSpecific),
          ("src/A.hs", "module A where\n"),
          ("unix/B.hs", "module B where\n"),
          ("windows/B.hs", "module B where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            files
              `shouldBe` fmap
                (prPath root </>)
                ["src/A.hs", "unix/B.hs", "windows/B.hs"]

    it "passes over a declared module with no source, such as a generated one"
      $ withProject
        [ ("only.cabal", packageWith "only" ["src"] ["A", "Paths_only"]),
          ("src/A.hs", "module A where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            fmap takeFileName files `shouldBe` ["A.hs"]

    it "excludes files and directory trees .tiliaignore names"
      $ withProject
        [ ( "only.cabal",
            packageWith
              "only"
              ["src"]
              ["Runner", "Generated", "Fixtures.Input", "Fixtures.Nested.Other", "FixturesOther.Keep"]
          ),
          (".tiliaignore", "# Generated sources and runtime fixtures\r\n\r\n/src/Fixtures/ \r\nsrc/Generated.hs\r\n"),
          ("src/Runner.hs", "module Runner where\n"),
          ("src/Generated.hs", "module Generated where\n"),
          ("src/Fixtures/Input.hs", "module Fixtures.Input where\n"),
          ("src/Fixtures/Nested/Other.hs", "module Fixtures.Nested.Other where\n"),
          ("src/FixturesOther/Keep.hs", "module FixturesOther.Keep where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            sort (map takeFileName files) `shouldBe` ["Keep.hs", "Runner.hs"]

    it
      "uses the project ignore file for packages and explicit fixture source directories"
      $ withProject
        [ ("cabal.project", "packages: one two\n"),
          (".tiliaignore", "one/fixtures\n"),
          ("one/one.cabal", packageWith "one" ["src", "fixtures"] ["A", "Input"]),
          ("one/src/A.hs", "module A where\n"),
          ("one/fixtures/Input.hs", "module Input where\n"),
          ("two/two.cabal", packageWith "two" ["fixtures"] ["B"]),
          ("two/fixtures/B.hs", "module B where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            sort (map takeFileName files) `shouldBe` ["A.hs", "B.hs"]

    it "reads .tiliaignore the way Git reads .gitignore"
      $ withProject
        [ ("cabal.project", "packages: one\n"),
          (".tiliaignore", "*Spec.hs\n!/one/test/KeepSpec.hs\n"),
          ("one/.tiliaignore", "Gen*/\n"),
          ("one/one.cabal", packageWith "one" ["src", "test"] ["A", "Generated.B", "KeepSpec", "DropSpec"]),
          ("one/src/A.hs", "module A where\n"),
          ("one/src/Generated/B.hs", "module Generated.B where\n"),
          ("one/test/KeepSpec.hs", "module KeepSpec where\n"),
          ("one/test/DropSpec.hs", "module DropSpec where\n")
        ]
      $ \root ->
        filesOfTargets root [Everything] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            sort (map takeFileName files) `shouldBe` ["A.hs", "KeepSpec.hs"]

    it "refuses a file that does not exist" $
      withProject [("only.cabal", package "only" "src")] $ \root -> do
        let missing = prPath root </> "src" </> "Missing.hs"
        filesOfTargets root [File missing]
          `shouldReturn` Left (NoSuchFile missing)

    it "refuses a file outside the project" $
      withProject [("only.cabal", package "only" "src")] $ \root -> withFiles [("B.hs", "module B where\n")] $ \elsewhere -> do
        let outside = elsewhere </> "B.hs"
        filesOfTargets root [File outside]
          `shouldReturn` Left (NotInProject outside (prPath root))

    it "leaves out a file named on its own that .tiliaignore ignores"
      $ withProject
        [ ("only.cabal", package "only" "src"),
          (".tiliaignore", "src/A.hs\n"),
          ("src/A.hs", "module A where\n")
        ]
      $ \root ->
        filesOfTargets root [File (prPath root </> "src" </> "A.hs")]
          `shouldReturn` Right []

    it "can exclude every file of an explicitly selected component"
      $ withProject
        [ ("only.cabal", packageWith "only" ["fixtures"] ["Input"]),
          (".tiliaignore", "fixtures/\n"),
          ("fixtures/Input.hs", "module Input where\n")
        ]
      $ \root ->
        filesOfTargets root [Called "only"] `shouldReturn` Right []

    it
      "takes the setup script under all and the package name, not under a component"
      $ withProject
        [ ("only.cabal", packageWith "only" ["src"] ["A"]),
          ("Setup.hs", "import Distribution.Simple\nmain = defaultMain\n"),
          ("src/A.hs", "module A where\n")
        ]
      $ \root -> do
        let filesFor target =
              fmap (fmap takeFileName) <$> filesOfTargets root [target]
        filesFor Everything `shouldReturn` Right ["Setup.hs", "A.hs"]
        filesFor (Called "only") `shouldReturn` Right ["Setup.hs", "A.hs"]
        filesFor (Qualified Nothing Lib "only") `shouldReturn` Right ["A.hs"]

    it "finds the modules of a foreign library, and names it as a plan does"
      $ withProject
        [ ("only.cabal", withForeignLibrary),
          ("src/A.hs", "module A where\n"),
          ("flib/F.hs", "module F where\n")
        ]
      $ \root ->
        filesOfTargets root [Qualified Nothing FLib "foreign"] >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right files ->
            fmap takeFileName files `shouldBe` ["F.hs"]

    it "does not offer the setup script as a target"
      $ withProject
        [ ("only.cabal", packageWith "only" ["src"] ["A"]),
          ("Setup.hs", "import Distribution.Simple\nmain = defaultMain\n")
        ]
      $ \root ->
        componentsOfTarget root (Called "setup") >>= \case
          Right cs ->
            expectationFailure ("matched " <> show (length cs) <> " components")
          Left problem ->
            describeTargetProblem problem
              `shouldNotSatisfy` T.isInfixOf ":setup"

    it "says so when a cabal.project names nothing that exists" $
      withProject [("cabal.project", "packages: nowhere\n")] $ \root ->
        componentsOfTarget root Everything >>= \case
          Right cs ->
            expectationFailure ("found " <> show (length cs) <> " components")
          Left problem ->
            describeTargetProblem problem
              `shouldSatisfy` T.isInfixOf "no packages"

    it "says what the parser said of a cabal.project that will not parse" $
      withProject [("cabal.project", "packages: one\nfoo bar: baz\n")] $ \root ->
        componentsOfTarget root Everything >>= \case
          Right cs ->
            expectationFailure ("found " <> show (length cs) <> " components")
          Left problem -> do
            let said = describeTargetProblem problem
            said `shouldSatisfy` T.isInfixOf "cabal.project does not parse:"
            said `shouldSatisfy` T.isInfixOf "line 2, column 5"

    it "says so when a file it imports will not parse"
      $ withProject
        [ ("cabal.project", "packages: one\nimport: more.config\n"),
          ("more.config", "foo bar: baz\n"),
          ("one/one.cabal", package "one" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Right cs ->
            expectationFailure ("found " <> show (length cs) <> " components")
          Left problem ->
            describeTargetProblem problem
              `shouldSatisfy` T.isInfixOf "more.config does not parse:"

    it "includes optional packages that exist, ignoring absent ones"
      $ withProject
        [ ("cabal.project", "packages: main\noptional-packages: optional absent\n"),
          ("main/main.cabal", package "main" "src"),
          ("optional/optional.cabal", package "optional" "src")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Left problem ->
            expectationFailure (T.unpack (describeTargetProblem problem))
          Right cs ->
            sort (map componentPackage cs) `shouldBe` ["main", "optional"]

    it "says so when a .cabal file will not parse"
      $ withProject
        [ ("cabal.project", "packages: .\n"),
          ("broken.cabal", "this is not a cabal file at all\n")
        ]
      $ \root ->
        componentsOfTarget root Everything >>= \case
          Right cs ->
            expectationFailure ("found " <> show (length cs) <> " components")
          Left problem ->
            describeTargetProblem problem
              `shouldSatisfy` T.isInfixOf "does not parse"

  describe "the modules a project declares" $ do
    it "takes those of every package the project names"
      $ withProject
        [ ("cabal.project", "packages: one two\n"),
          ("one/one.cabal", packageWith "one" ["src"] ["A"]),
          ("two/two.cabal", packageWith "two" ["src"] ["B", "C"])
        ]
      $ \root ->
        projectModulesOf root
          `shouldReturn` Right
            (Map.fromList [("A", one), ("B", two), ("C", two)])

    it "takes those every conditional branch declares" $
      withProject [("only.cabal", conditional)] $ \root ->
        projectModulesOf root
          `shouldReturn` Right
            (Map.fromList [("A", only), ("B", only), ("C", only)])

    it "takes those of optional packages that exist, ignoring absent ones"
      $ withProject
        [ ("cabal.project", "packages: one\noptional-packages: two absent\n"),
          ("one/one.cabal", packageWith "one" ["src"] ["A"]),
          ("two/two.cabal", packageWith "two" ["src"] ["B"])
        ]
      $ \root ->
        projectModulesOf root
          `shouldReturn` Right (Map.fromList [("A", one), ("B", two)])

    it "says so when a .cabal file will not parse"
      $ withProject
        [ ("cabal.project", "packages: one two\n"),
          ("one/one.cabal", packageWith "one" ["src"] ["A"]),
          ("two/two.cabal", "library\n  exposed-modules: {\n")
        ]
      $ \root ->
        projectModulesOf root >>= \case
          Right modules -> expectationFailure ("found " <> show modules)
          Left problem ->
            describeProjectProblem problem
              `shouldSatisfy` T.isInfixOf "does not parse"

    it "reads a .cabal file again once it has been modified" $
      withProject [("one.cabal", packageWith "one" ["src"] ["A"])] $ \root -> do
        let file = prPath root </> "one.cabal"
        projectModulesOf root `shouldReturn` Right (Map.fromList [("A", one)])
        modified <- getModificationTime file
        writeUtf8File file (packageWith "one" ["src"] ["A", "B"])
        setModificationTime file (addUTCTime 1 modified)
        projectModulesOf root
          `shouldReturn` Right (Map.fromList [("A", one), ("B", one)])
  where
    one = Set.singleton "one"
    two = Set.singleton "two"
    only = Set.singleton "only"
    projectModulesOf root =
      packageFilesOf root >>= either (pure . Left) projectModules

----------------------------------------------------------------------------
-- Helpers

-- | Turn a path separator into a forward slash, which every system takes.
forward :: Char -> Char
forward c = if isPathSeparator c then '/' else c

failed :: Either Text a -> Bool
failed = \case
  Left _ -> True
  Right _ -> False

haskell :: FilePath -> Bool
haskell path = any (`isSuffixOf` path) [".hs", ".hs-boot", ".hsig"]

-- | A @.cabal@ file for a package with one library that declares no
-- modules.
package :: Text -> Text -> Text
package name dir = packageWith name [dir] []

-- | A @.cabal@ file for a package with one library.
packageWith ::
  -- | The name of the package.
  Text ->
  -- | Its source directories.
  [Text] ->
  -- | The modules it exposes.
  [Text] ->
  Text
packageWith name dirs modules =
  T.unlines
    [ "cabal-version: 2.4",
      "name: " <> name,
      "version: 0.1.0.0",
      "",
      "library",
      "  hs-source-dirs: " <> T.intercalate ", " dirs,
      "  exposed-modules: " <> T.intercalate ", " modules,
      "  default-language: Haskell2010"
    ]

-- | Lay out a project in a temporary directory and hand over its root.
withProject :: [(FilePath, Text)] -> (ProjectRoot -> IO a) -> IO a
withProject files act =
  withFiles files $ \directory -> act (ProjectRoot directory (marker files))
  where
    marker fs
      | any ((== "cabal.project") . fst) fs = ProjectFile
      | (named : _) <- [p | (p, _) <- fs, ".cabal" `isSuffixOf` p] =
          PackageFile named
      | otherwise = ProjectFile

-- | A module of this name that includes @T.hs@.
including :: Text -> Text
including name =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module " <> name <> " where",
      "#include \"T.hs\""
    ]

-- | A package with two executables that share a module.
twoComponents :: Text
twoComponents =
  T.unlines
    [ "cabal-version: 2.4",
      "name: both",
      "version: 0.1.0.0",
      "",
      "executable one",
      "  main-is: One.hs",
      "  hs-source-dirs: app",
      "  other-modules: Shared",
      "  default-language: Haskell2010",
      "",
      "executable two",
      "  main-is: Two.hs",
      "  hs-source-dirs: app",
      "  other-modules: Shared",
      "  default-language: Haskell2010"
    ]

-- | A package with a library and a foreign library.
withForeignLibrary :: Text
withForeignLibrary =
  T.unlines
    [ "cabal-version: 2.4",
      "name: only",
      "version: 0.1.0.0",
      "",
      "library",
      "  hs-source-dirs: src",
      "  exposed-modules: A",
      "  default-language: Haskell2010",
      "",
      "foreign-library foreign",
      "  type: native-shared",
      "  hs-source-dirs: flib",
      "  other-modules: F",
      "  default-language: Haskell2010"
    ]

-- | A package whose library declares its modules once and finds one of
-- them in a directory that depends on the platform.
platformSpecific :: Text
platformSpecific =
  T.unlines
    [ "cabal-version: 2.4",
      "name: only",
      "version: 0.1.0.0",
      "",
      "library",
      "  hs-source-dirs: src",
      "  exposed-modules: A, B",
      "  default-language: Haskell2010",
      "  if os(windows)",
      "    hs-source-dirs: windows",
      "  else",
      "    hs-source-dirs: unix"
    ]

-- | A package whose library declares a module in each branch of a
-- conditional, each from a source directory of its own.
conditional :: Text
conditional =
  T.unlines
    [ "cabal-version: 2.4",
      "name: only",
      "version: 0.1.0.0",
      "",
      "library",
      "  hs-source-dirs: src",
      "  exposed-modules: A",
      "  default-language: Haskell2010",
      "  if os(windows)",
      "    hs-source-dirs: windows",
      "    other-modules: C",
      "  else",
      "    hs-source-dirs: unix",
      "    other-modules: B"
    ]
