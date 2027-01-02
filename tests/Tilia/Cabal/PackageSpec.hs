{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Information obtained from @.cabal@ files.
module Tilia.Cabal.PackageSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List (isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Time.Clock (addUTCTime)
import Distribution.CabalSpecVersion
  ( CabalSpecVersion (CabalSpecV2_4),
    cabalSpecLatest,
    showCabalSpecVersion,
  )
import Distribution.PackageDescription
  ( BuildInfo,
    GenericPackageDescription,
    emptyBuildInfo,
    mkFlagAssignment,
  )
import GHC.LanguageExtensions.Type (Extension (..))
import System.Directory
  ( createDirectoryIfMissing,
    getModificationTime,
    removeFile,
    setModificationTime,
  )
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Package
  ( Adopter (..),
    BranchSections (..),
    ComponentSection (..),
    Kind (..),
    PackageProblem (..),
    declaredModuleNames,
    describePackageProblem,
    moduleDefaults,
    newPackageReader,
    packageComponents,
    packageSourceDirs,
    parsePackageDescription,
    readPackageDescription,
    renamedModules,
  )
import Tilia.Cabal.Plan (BuildPlan (..), plannedCompiler)
import Tilia.Cabal.Script (parseCabalScriptBuildInfo)
import Tilia.Cpp.Macros (Macros (..))
import Tilia.Literate (LiterateStyle (..))
import Tilia.Pragma (Defaults (..), effectiveExtensions)
import Tilia.TestUtils (cabalHeader, withEnvironment, withFiles)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = do
  describe "a .cabal file" $ do
    it "parses whatever version of the format it declares, up to the newest" $
      for_ [CabalSpecV2_4 .. cabalSpecLatest] $ \v ->
        let held =
              "cabal-version: "
                <> fromString (showCabalSpecVersion v)
                <> "\nname: t\nversion: 0\nlibrary\n"
         in parsePackageDescription "t.cabal" held `shouldSatisfy` isRight

    it "is said to be unreadable without being named again" $
      withSystemTempDirectory "tilia-gone" $ \root -> do
        let cabalFile = root </> "t.cabal"
        fmap (const ()) <$> readPackageDescription cabalFile
          `shouldReturn` Left (PackageUnreadable cabalFile "does not exist")

  describe "the component a file belongs to" $ do
    it "is the one whose source directory holds it" $
      inPackage twoComponents ["src", "test"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        suite <- asked (root </> "test" </> "S.hs")
        (has ImportQualifiedPost library, has ImportQualifiedPost suite)
          `shouldBe` (True, False)

    it "settles the extensions separately for each" $
      inPackage twoComponents ["src", "test"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        suite <- asked (root </> "test" </> "S.hs")
        (has OverloadedStrings library, has OverloadedStrings suite)
          `shouldBe` (False, True)

    it "is none of them when the file is outside every source directory" $
      inPackage twoComponents ["src", "test", "scratch"] $ \root ->
        (unclaimed <$> asked (root </> "scratch" </> "X.hs"))
          `shouldReturn` True

    it "is the package's own directory when it names no source directory" $
      inPackage besideTheCabalFile [] $ \root ->
        (has ImportQualifiedPost <$> asked (root </> "M.hs"))
          `shouldReturn` True

    it "is the nearer one when a wider component covers it as well" $
      inPackage overTheWholeTree ["tests"] $ \root ->
        (has ImportQualifiedPost <$> asked (root </> "tests" </> "S.hs"))
          `shouldReturn` True

    it "is still the wider one for a file only it covers" $
      inPackage overTheWholeTree ["tests"] $ \root ->
        (has ImportQualifiedPost <$> asked (root </> "M.hs"))
          `shouldReturn` False

    it "prefers the component that names a module in a shared source directory" $
      inPackage sharedTests ["tests"] $ \root -> do
        unit <- asked (root </> "tests" </> "Unit.hs")
        driver <- asked (root </> "tests" </> "Doctests.hs")
        (has BangPatterns unit, has BangPatterns driver)
          `shouldBe` (True, False)

    it "is a foreign library where its source directory holds the file" $
      inPackage withForeignLibrary ["src", "flib"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        flib <- asked (root </> "flib" </> "F.hs")
        (has OverloadedStrings library, has OverloadedStrings flib)
          `shouldBe` (False, True)

    it "inherits settings in conditional source directories" $
      inPackage conditionalLibrary ["src", "new"] $ \root ->
        (has BangPatterns <$> asked (root </> "new" </> "M.hs"))
          `shouldReturn` True

  describe "a file a component adopts" $ do
    it "takes that component's extensions where none declares it" $
      inPackage adoptingFixture ["src", "test", "examples"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (adoptedByLibrary root)
        (has OverloadedStrings <$> ask (root </> "examples" </> "E.hs"))
          `shouldReturn` True

    it "takes it over the component whose directories cover it" $
      inPackage adoptingFixture ["src", "test"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (adoptedByLibrary root)
        listed <- ask (root </> "test" </> "E.hs")
        (has OverloadedStrings listed, has LambdaCase listed)
          `shouldBe` (True, False)

    it "takes what that component's flags turn on, and no more" $
      inPackage adoptingWithFlags ["src", "examples"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (adoptedByLibrary root)
        listed <- ask (root </> "examples" </> "E.hs")
        ( has OverloadedStrings listed,
          has LambdaCase listed,
          has MultiWayIf listed
          )
          `shouldBe` (True, True, False)

    it "takes the edition GHC defaults to where its own settings name none" $
      inPackage adoptingFixture ["src", "test"] $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            []
            (const (Just (CustomBuildInfo emptyBuildInfo)))
        script <- ask (root </> "test" </> "S.hs")
        (has ImportQualifiedPost script, has LambdaCase script)
          `shouldBe` (True, False)

    it "takes what the compiler puts in force by default, as runghc does" $
      inPackage adoptingFixture ["src", "test"] $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            []
            (const (Just CompilerDefaults))
        script <- ask (root </> "test" </> "S.hs")
        ( has OverloadedStrings script,
          has LambdaCase script,
          has ImportQualifiedPost script
          )
          `shouldBe` (False, False, True)

    it "keeps the component that declares it" $
      inPackage adoptingFixture ["src", "test"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (adoptedByLibrary root)
        suite <- ask (root </> "test" </> "Main.hs")
        (has OverloadedStrings suite, has LambdaCase suite)
          `shouldBe` (False, True)

    it "takes what its own block puts in force, in Haskell2010 by default" $
      inPackage adoptingFixture ["src", "test"] $ \root -> do
        Right block <-
          pure
            ( parseCabalScriptBuildInfo
                "S.hs"
                "{- cabal:\ndefault-extensions: TupleSections\n-}\n"
            )
        ask <-
          newPackageReader
            Nothing
            Map.empty
            []
            (const (Just (CustomBuildInfo block)))
        script <- ask (root </> "test" </> "S.hs")
        ( has TupleSections script,
          has LambdaCase script,
          has ImportQualifiedPost script
          )
          `shouldBe` (True, False, False)

  describe "the setup script" $ do
    it "takes the compiler's defaults, not those of a component around it" $
      inPackage aroundTheSetupScript [] $ \root -> do
        library <- asked (root </> "M.hs")
        setup <- asked (root </> "Setup.hs")
        (has OverloadedStrings library, has OverloadedStrings setup)
          `shouldBe` (True, False)
        (has ImportQualifiedPost library, has ImportQualifiedPost setup)
          `shouldBe` (False, True)

    it "is settled when no component covers it" $
      inPackage twoComponents ["src", "test"] $ \root ->
        (has ImportQualifiedPost <$> asked (root </> "Setup.hs"))
          `shouldReturn` True

    it "takes the compiler's defaults where it is literate" $
      inPackage aroundTheSetupScript [] $ \root ->
        (has OverloadedStrings <$> asked (root </> "Setup.lhs"))
          `shouldReturn` False

  describe "the extensions a component puts in force" $ do
    it "are the language edition's" $
      inPackage twoComponents ["src"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        (Set.size . (`effectiveExtensions` "") <$> library)
          `shouldSatisfy` either (const False) (> 40)

    it "are Haskell98's where it names no edition, as cabal builds it" $
      inPackage namesNoEdition ["src"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        (has NondecreasingIndentation library, has ImportQualifiedPost library)
          `shouldBe` (True, False)

    it "can be turned off again by default-extensions" $
      inPackage refusesAnEdition ["src"] $ \root ->
        (has ImportQualifiedPost <$> asked (root </> "src" </> "M.hs"))
          `shouldReturn` False

    it "take in the extensions field older packages use, as cabal does" $
      inPackage usesTheOldField ["src"] $ \root ->
        (has Cpp <$> asked (root </> "src" </> "M.hs"))
          `shouldReturn` True

    it "take in those of every branch the build takes" $
      inPackage conditionalExtensions ["src"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        (has StarIsType library, has MagicHash library)
          `shouldBe` (False, True)

    it "leave out those of a branch the build does not take" $
      inPackage conditionalExtensions ["src"] $ \root -> do
        library <- asked (root </> "src" </> "M.hs")
        (has BangPatterns library, has Strict library)
          `shouldBe` (False, False)

    it "take the compiler's version from the plan where it names one" $
      inPackage conditionalExtensions ["src"] $ \root -> do
        ask <-
          newPackageReader
            (plannedCompiler (BuildPlan "ghc-8.4.4" []))
            Map.empty
            []
            (const Nothing)
        library <- ask (root </> "src" </> "M.hs")
        (has StarIsType library, has BangPatterns library)
          `shouldBe` (True, True)

    it "take the parser's compiler where neither the plan nor ghc names one" $
      inPackage conditionalExtensions ["src"] $ \root -> do
        library <-
          withEnvironment [("PATH", root)] (asked (root </> "src" </> "M.hs"))
        (has StarIsType library, has BangPatterns library)
          `shouldBe` (False, False)

    it "take the flags from the plan where it sets them" $
      inPackage conditionalExtensions ["src"] $ \root -> do
        let flags = mkFlagAssignment [("fast", False), ("strict", True)]
        ask <-
          newPackageReader
            Nothing
            (Map.singleton "demo" flags)
            []
            (const Nothing)
        library <- ask (root </> "src" </> "M.hs")
        (has MagicHash library, has Strict library)
          `shouldBe` (False, True)

    it "take in their own branch's too, for a module only it declares" $
      inPackage conditionalExtensions ["src", "old"] $ \root -> do
        old <- asked (root </> "old" </> "Old.hs")
        (has BangPatterns old, has StarIsType old) `shouldBe` (True, False)

  describe "a file nothing can be settled for" $ do
    it "says so when there is no package above it" $
      withSystemTempDirectory "tilia-nopackage" $ \root ->
        asked (root </> "M.hs")
          `shouldReturn` Left NoPackageFile

    it "says so, and how, when the package does not parse" $
      inPackage "library\n  hs-source-dirs\n" [] $ \root ->
        asked (root </> "M.hs") >>= \case
          Left (PackageMalformed file complaints) -> do
            file `shouldSatisfy` (("demo.cabal" `isSuffixOf`))
            complaints `shouldSatisfy` not . null
          other ->
            expectationFailure ("expected a parse failure, got " <> show other)

  describe "a module no package above it claims" $ do
    it "is claimed by a package of the project that names it"
      $ withFiles
        [ ("one/one.cabal", reachingOut "../common"),
          ("common/Common.hs", "module Common where\n")
        ]
      $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            [root </> "one" </> "one.cabal"]
            (const Nothing)
        (has LambdaCase <$> ask (root </> "common" </> "Common.hs"))
          `shouldReturn` True

    it "is claimed so where the package above it does not name it"
      $ withFiles
        [ ("one/one.cabal", reachingOut "../two/shared"),
          ("two/two.cabal", twoComponents),
          ("two/shared/Common.hs", "module Common where\n")
        ]
      $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            [root </> "one" </> "one.cabal", root </> "two" </> "two.cabal"]
            (const Nothing)
        (has LambdaCase <$> ask (root </> "two" </> "shared" </> "Common.hs"))
          `shouldReturn` True

    it "is still unclaimed where no package of the project names it"
      $ withFiles
        [ ("one/one.cabal", reachingOut "../common"),
          ("other/Other.hs", "module Other where\n")
        ]
      $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            [root </> "one" </> "one.cabal"]
            (const Nothing)
        ask (root </> "other" </> "Other.hs") `shouldReturn` Left NoPackageFile

    it "is claimed so where the .cabal file above it does not parse"
      $ withFiles
        [ ("one/one.cabal", reachingOut "../common"),
          ("common/broken.cabal", "this is not a cabal file {\n"),
          ("common/Common.hs", "module Common where\n")
        ]
      $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            [root </> "one" </> "one.cabal"]
            (const Nothing)
        (has LambdaCase <$> ask (root </> "common" </> "Common.hs"))
          `shouldReturn` True

    it "is said to be under one that does not parse where none names it"
      $ withFiles
        [ ("one/one.cabal", reachingOut "../common"),
          ("other/broken.cabal", "this is not a cabal file {\n"),
          ("other/Other.hs", "module Other where\n")
        ]
      $ \root -> do
        ask <-
          newPackageReader
            Nothing
            Map.empty
            [root </> "one" </> "one.cabal"]
            (const Nothing)
        ask (root </> "other" </> "Other.hs") >>= \case
          Left (PackageMalformed file _) ->
            file `shouldBe` root </> "other" </> "broken.cabal"
          other ->
            expectationFailure ("expected a parse failure, got " <> show other)

  describe "a reader kept between files" $ do
    it "answers as a fresh one would" $
      inPackage twoComponents ["src", "test"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (const Nothing)
        kept <- traverse ask (modules root)
        fresh <- traverse asked (modules root)
        kept `shouldBe` fresh

    it "reads a package once, not once per file" $
      inPackage twoComponents ["src"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (const Nothing)
        first <- ask (root </> "src" </> "A.hs")
        removeFile (root </> "demo.cabal")
        ask (root </> "src" </> "B.hs") `shouldReturn` first

    it "remembers every directory the walk went through" $
      inPackage twoComponents ["src" </> "deep"] $ \root -> do
        ask <- newPackageReader Nothing Map.empty [] (const Nothing)
        deep <- ask (root </> "src" </> "deep" </> "A.hs")
        removeFile (root </> "demo.cabal")
        ask (root </> "src" </> "B.hs") `shouldReturn` deep

    it "is what makes those pass, and not the file surviving" $
      inPackage twoComponents ["src"] $ \root -> do
        removeFile (root </> "demo.cabal")
        (unreadableOrMissing <$> asked (root </> "src" </> "A.hs"))
          `shouldReturn` True

  describe "plain fields" $ do
    it "reads a one-line field" $
      exposed "library\n  exposed-modules: A.B, C.D\n"
        `shouldMatchList` ["A.B", "C.D"]

    it "reads a field spread over indented lines" $
      exposed "library\n  exposed-modules:\n    A.B\n    C.D\n    E\n"
        `shouldMatchList` ["A.B", "C.D", "E"]

    it "reads a mixture of commas and lines" $
      exposed "library\n  exposed-modules: A.B,\n    C.D\n"
        `shouldMatchList` ["A.B", "C.D"]

    it "is not confused by the field name's case" $
      exposed "library\n  Exposed-Modules: A.B\n" `shouldMatchList` ["A.B"]

    it "finds nothing when there is no such field" $
      exposed "library\n  build-depends: base\n" `shouldBe` []

  describe "what must not be picked up" $ do
    it "takes other-modules too, which a re-export may lead into" $
      exposed "library\n  exposed-modules: A\n  other-modules: B\n"
        `shouldMatchList` ["A", "B"]

    it "ignores reexported-modules" $
      exposed "library\n  exposed-modules: A\n  reexported-modules: B\n"
        `shouldMatchList` ["A"]

    it "stops at the next field" $
      exposed "library\n  exposed-modules:\n    A\n  build-depends: base\n"
        `shouldMatchList` ["A"]

  describe "conditionals" $ do
    it "takes a branch nested inside an if" $
      exposed
        "flag fancy\n\
        \library\n\
        \  exposed-modules: A\n\
        \  if flag(fancy)\n\
        \    exposed-modules: B\n"
        `shouldMatchList` ["A", "B"]

    it "takes both branches of an if/else" $
      exposed
        "library\n\
        \  if os(windows)\n\
        \    exposed-modules: W\n\
        \  else\n\
        \    exposed-modules: U\n"
        `shouldMatchList` ["W", "U"]

    it "takes a branch nested two deep" $
      exposed
        "flag a\n\
        \flag b\n\
        \library\n\
        \  if flag(a)\n\
        \    if flag(b)\n\
        \      exposed-modules: Deep\n"
        `shouldMatchList` ["Deep"]

    it "takes every library stanza, including named ones" $
      exposed
        "library\n\
        \  exposed-modules: Main.Lib\n\
        \\n\
        \library internal\n\
        \  exposed-modules: Internal.Lib\n"
        `shouldMatchList` ["Main.Lib", "Internal.Lib"]

  describe "comments" $ do
    it "does not let one at the margin cut a module list short" $
      exposed "library\n  exposed-modules:\n    A\n--    B\n    C\n"
        `shouldMatchList` ["A", "C"]

    it "does not count a module somebody commented out" $
      exposed "library\n  exposed-modules:\n    A\n    -- B\n    C\n"
        `shouldMatchList` ["A", "C"]

    it "keeps reading source directories past one" $
      sourceDirs
        "library\n\
        \  hs-source-dirs: src\n\
        \-- a comment\n\
        \test-suite t\n\
        \  type: exitcode-stdio-1.0\n\
        \  main-is: T.hs\n\
        \  hs-source-dirs: tests\n"
        `shouldBe` ["src", "tests", "."]

  describe "where a component with no hs-source-dirs lives" $ do
    it "offers the package directory even when other components name one" $
      sourceDirs
        "library\n\
        \  build-depends: base\n\
        \test-suite t\n\
        \  type: exitcode-stdio-1.0\n\
        \  main-is: T.hs\n\
        \  hs-source-dirs: tests\n"
        `shouldBe` ["tests", "."]

    it "offers it last, so a named directory is tried first" $
      last (sourceDirs "library\n  hs-source-dirs: src\n") `shouldBe` "."

    it "offers it once when it is named as well" $
      sourceDirs "library\n  hs-source-dirs: .\n" `shouldBe` ["."]

    it "offers it when nothing names anything" $
      sourceDirs "library\n  build-depends: base\n" `shouldBe` ["."]

  describe "what the package puts in force" $ do
    it "starts from Haskell98 where GHC does not know its edition" $ do
      extensions "library\n  default-language: GHC2099\n"
        `shouldSatisfy` Set.member NondecreasingIndentation
      extensions "library\n  default-language: GHC2099\n"
        `shouldSatisfy` Set.notMember ImportQualifiedPost

    it "names a Safe Haskell mode where a component turns one on" $ do
      defaultsSafe (inForceFor "library\n  default-extensions: Trustworthy\n")
        `shouldBe` True
      defaultsSafe (inForceFor "library\n  default-extensions: LambdaCase\n")
        `shouldBe` False

    it "reads an extension the .cabal turns on" $
      extensions "library\n  default-extensions: LambdaCase\n"
        `shouldSatisfy` Set.member LambdaCase

    it "reads several, however they are written" $ do
      let found =
            extensions
              "library\n  default-extensions:\n    LambdaCase\n    MultiWayIf, BlockArguments\n"
      found `shouldSatisfy` Set.member LambdaCase
      found `shouldSatisfy` Set.member MultiWayIf
      found `shouldSatisfy` Set.member BlockArguments

    it "reads the extensions field older packages use" $
      extensions "library\n  extensions: BangPatterns\n"
        `shouldSatisfy` Set.member BangPatterns

    it "lets default-extensions take back what that field turns on" $
      extensions
        "library\n\
        \  extensions: LambdaCase\n\
        \  default-extensions: NoLambdaCase\n"
        `shouldSatisfy` Set.notMember LambdaCase

    it "takes one back that the .cabal turns off" $
      extensions
        "library\n  default-extensions: ImplicitPrelude, NoImplicitPrelude\n"
        `shouldSatisfy` Set.notMember ImplicitPrelude

    it "starts from what the language edition puts in force" $ do
      extensions "library\n  default-language: GHC2021\n"
        `shouldSatisfy` Set.member TypeOperators
      extensions "library\n  default-language: Haskell2010\n"
        `shouldSatisfy` Set.notMember TypeOperators

    it "starts from Haskell98 where it names no edition, as cabal builds it" $ do
      extensions "library\n  build-depends: base\n"
        `shouldSatisfy` Set.member NondecreasingIndentation
      extensions "library\n  build-depends: base\n"
        `shouldSatisfy` Set.notMember ImportQualifiedPost

    it "takes what every edition in the file puts in force" $
      extensions
        "library\n\
        \  default-language: Haskell2010\n\
        \test-suite spec\n\
        \  type: exitcode-stdio-1.0\n\
        \  main-is: T.hs\n\
        \  default-language: GHC2021\n"
        `shouldSatisfy` Set.member TypeOperators

    it "still has the earlier edition's own extensions" $
      extensions
        "library\n\
        \  default-language: Haskell2010\n\
        \test-suite spec\n\
        \  type: exitcode-stdio-1.0\n\
        \  main-is: T.hs\n\
        \  default-language: GHC2021\n"
        `shouldSatisfy` Set.member ImplicitPrelude

    it "passes over a name no compiler knows" $
      extensions "library\n  default-extensions: LambdaCase, NotAnExtension\n"
        `shouldSatisfy` Set.member LambdaCase

    it "takes only the components that list the module" $ do
      let found =
            extensions
              "library\n\
              \  exposed-modules: M\n\
              \  default-extensions: LambdaCase\n\
              \  if impl(ghc >= 9)\n\
              \    default-extensions: MultiWayIf\n\
              \test-suite t\n\
              \  type: exitcode-stdio-1.0\n\
              \  main-is: T.hs\n\
              \  default-extensions: NoImplicitPrelude\n"
      found `shouldSatisfy` Set.member LambdaCase
      found `shouldSatisfy` Set.member MultiWayIf
      found `shouldSatisfy` Set.member ImplicitPrelude

    it "takes every component's where none lists the module" $ do
      let found =
            extensions
              "library\n\
              \  default-extensions: LambdaCase\n\
              \test-suite t\n\
              \  type: exitcode-stdio-1.0\n\
              \  main-is: T.hs\n\
              \  default-extensions: MultiWayIf\n"
      found `shouldSatisfy` Set.member LambdaCase
      found `shouldSatisfy` Set.member MultiWayIf

  describe "the union is deliberate" $
    it "does not need to know which branch a build would take" $ do
      let both =
            exposed
              "library\n\
              \  if impl(ghc >= 9.6)\n\
              \    exposed-modules: New\n\
              \  else\n\
              \    exposed-modules: Old\n"
      both `shouldMatchList` ["New", "Old"]

  describe "the macros a component's cpp-options define" $
    it "are defined for its modules, where another's are undefined" $
      inPackage macrosOfTwoComponents ["src", "test"] $ \root -> do
        let settled m = (macroDefined m, macroUndefined m)
        fmap (settled . defaultsMacros) <$> asked (root </> "src" </> "M.hs")
          `shouldReturn` Right (Set.singleton "FAST", Set.singleton "SLOW")

  describe "what reads a component's literate modules" $
    it "is markdown-unlit where its ghc-options name it with -pgmL" $
      inPackage literateOfThreeComponents ["src", "test", "tour"] $ \root -> do
        let literate = fmap (fmap defaultsLiterate) . asked . (root </>)
        literate ("src" </> "M.lhs") `shouldReturn` Right Unlit
        literate ("test" </> "README.lhs") `shouldReturn` Right MarkdownUnlit
        literate ("tour" </> "Tour.lhs") `shouldReturn` Right MarkdownUnlit

  describe "the modules a component's mixins give other names"
    $ it "are each named with the package and the module behind them"
    $ renamedIn "library\n  mixins: base (Data.Function as Fn), base\n"
      `shouldBe` [("Fn", ("base", "Data.Function"))]

  describe "a .cabal file read again" $ do
    it "is read anew once it has been modified" $
      withSystemTempDirectory "tilia-again" $ \root -> do
        let cabalFile = root </> "t.cabal"
        writeUtf8File cabalFile (withModule "A")
        _ <- readPackageDescription cabalFile
        writeUtf8File cabalFile (withModule "B")
        later <- addUTCTime 10 <$> getModificationTime cabalFile
        setModificationTime cabalFile later
        fmap declaredModuleNames <$> readPackageDescription cabalFile
          `shouldReturn` Right ["B"]

    it "is not read again while it has not been modified" $
      withSystemTempDirectory "tilia-again" $ \root -> do
        let cabalFile = root </> "t.cabal"
        writeUtf8File cabalFile (withModule "A")
        stamp <- getModificationTime cabalFile
        _ <- readPackageDescription cabalFile
        writeUtf8File cabalFile (withModule "B")
        setModificationTime cabalFile stamp
        fmap declaredModuleNames <$> readPackageDescription cabalFile
          `shouldReturn` Right ["A"]

----------------------------------------------------------------------------
-- The packages the tests are run against

-- | A library on @GHC2021@ and a test suite on @Haskell2010@, so that the
-- two disagree about everything worth asking.
twoComponents :: Text
twoComponents =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: GHC2021",
      "",
      "test-suite spec",
      "  type: exitcode-stdio-1.0",
      "  main-is: S.hs",
      "  hs-source-dirs: test",
      "  default-language: Haskell2010",
      "  default-extensions: OverloadedStrings"
    ]

-- | A library, and a foreign library with settings of its own.
withForeignLibrary :: Text
withForeignLibrary =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "",
      "foreign-library demo",
      "  type: native-shared",
      "  other-modules: F",
      "  hs-source-dirs: flib",
      "  default-language: Haskell2010",
      "  default-extensions: OverloadedStrings"
    ]

-- | A library that names no @hs-source-dirs@, so its modules sit beside the
-- @.cabal@ file.
besideTheCabalFile :: Text
besideTheCabalFile =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  default-language: GHC2021"
    ]

-- | A library beside the @.cabal@ file with settings a setup script there
-- does not share.
aroundTheSetupScript :: Text
aroundTheSetupScript =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  default-language: Haskell2010",
      "  default-extensions: OverloadedStrings"
    ]

-- | A library that spreads over the whole tree, and a suite inside it.
--
-- The library names no @hs-source-dirs@ and so takes the package
-- directory, which holds the test suite's directory as well as its own
-- modules.
overTheWholeTree :: Text
overTheWholeTree =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  default-language: Haskell2010",
      "",
      "test-suite spec",
      "  type: exitcode-stdio-1.0",
      "  main-is: S.hs",
      "  hs-source-dirs: tests",
      "  default-language: GHC2021"
    ]

-- | A library that names no language edition.
namesNoEdition :: Text
namesNoEdition =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src"
    ]

-- | An edition, and then one of the things it brings taken back out.
refusesAnEdition :: Text
refusesAnEdition =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: GHC2021",
      "  default-extensions: NoImportQualifiedPost"
    ]

-- | An extension turned on in the field that came before
-- @default-extensions@.
usesTheOldField :: Text
usesTheOldField =
  T.unlines
    [ "cabal-version: >= 1.10",
      "name: demo",
      "version: 0",
      "build-type: Simple",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  extensions: CPP"
    ]

-- | Extensions behind conditions on the compiler, one met and one not, and
-- behind a flag on by default and one off.
conditionalExtensions :: Text
conditionalExtensions =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "flag fast",
      "  default: True",
      "",
      "flag strict",
      "  default: False",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  if impl(ghc >= 8.6)",
      "    default-extensions: NoStarIsType",
      "  if impl(ghc < 8.6)",
      "    other-modules: Old",
      "    hs-source-dirs: old",
      "    default-extensions: BangPatterns",
      "  if flag(fast)",
      "    default-extensions: MagicHash",
      "  if flag(strict)",
      "    default-extensions: Strict"
    ]

----------------------------------------------------------------------------
-- Running one

sharedTests :: Text
sharedTests =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "test-suite doctests",
      "  type: exitcode-stdio-1.0",
      "  main-is: Doctests.hs",
      "  hs-source-dirs: tests",
      "  default-language: Haskell2010",
      "test-suite unittests",
      "  type: exitcode-stdio-1.0",
      "  main-is: Unittests.hs",
      "  other-modules: Unit",
      "  hs-source-dirs: tests",
      "  default-language: Haskell2010",
      "  default-extensions: BangPatterns"
    ]

-- | A library with @LambdaCase@ on that declares @Common@, which is in the
-- source directory given, outside the package.
reachingOut :: Text -> Text
reachingOut shared =
  T.unlines
    [ "cabal-version: 2.4",
      "name: reaching",
      "version: 0",
      "library",
      "  exposed-modules: Common",
      "  hs-source-dirs: src " <> shared,
      "  default-language: Haskell2010",
      "  default-extensions: LambdaCase"
    ]

conditionalLibrary :: Text
conditionalLibrary =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  default-extensions: BangPatterns",
      "  if impl(ghc >= 9.10)",
      "    hs-source-dirs: new"
    ]

-- | Write a @.cabal@ file and the given directories, and hand back the root.
inPackage :: Text -> [FilePath] -> (FilePath -> IO a) -> IO a
inPackage contents dirs use =
  withFiles [("demo.cabal", contents)] $ \root -> do
    mapM_ (createDirectoryIfMissing True . (root </>)) (sort dirs)
    use root

-- | A library and a test suite, each turning on an extension of its own.
adoptingFixture :: Text
adoptingFixture =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  default-extensions: OverloadedStrings",
      "",
      "test-suite spec",
      "  type: exitcode-stdio-1.0",
      "  main-is: Main.hs",
      "  hs-source-dirs: test",
      "  default-language: Haskell2010",
      "  default-extensions: LambdaCase"
    ]

-- | A package whose library puts more in force under a flag on by default,
-- and more still under one off by default.
adoptingWithFlags :: Text
adoptingWithFlags =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "flag on",
      "  default: True",
      "",
      "flag off",
      "  default: False",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  default-extensions: OverloadedStrings",
      "  if flag(on)",
      "    default-extensions: LambdaCase",
      "  if flag(off)",
      "    default-extensions: MultiWayIf"
    ]

-- | The library of 'adoptingFixture', for every file named @E.hs@ or
-- @Main.hs@ in the package.
adoptedByLibrary :: FilePath -> FilePath -> Maybe (Adopter BuildInfo)
adoptedByLibrary root file
  | takeFileName file `elem` ["E.hs", "Main.hs"] =
      Just (AdoptingComponent (root </> "demo.cabal") Lib "demo")
  | otherwise = Nothing

-- | Ask about one file with a reader of its own, which is what a test that
-- is not about caching wants.
asked :: FilePath -> IO (Either PackageProblem Defaults)
asked path = do
  ask <- newPackageReader Nothing Map.empty [] (const Nothing)
  ask path

-- | One module in each of the two components.
modules :: FilePath -> [FilePath]
modules root = [root </> "src" </> "M.hs", root </> "test" </> "S.hs"]

unreadableOrMissing :: Either PackageProblem Defaults -> Bool
unreadableOrMissing = either (const True) (const False)

has :: Extension -> Either PackageProblem Defaults -> Bool
has e = either (const False) (Set.member e . (`effectiveExtensions` ""))

unclaimed :: Either PackageProblem Defaults -> Bool
unclaimed = either isFileUnclaimed (const False)
  where
    isFileUnclaimed = \case
      FileUnclaimed _ -> True
      _ -> False

-- | The modules a @.cabal@ of this shape holds.
exposed :: Text -> [Text]
exposed = declaredModuleNames . described

-- | The directories a @.cabal@ of this shape offers modules under.
sourceDirs :: Text -> [FilePath]
sourceDirs = packageSourceDirs . described

-- | What a @.cabal@ of this shape puts in force for a module it does not
-- list.
inForceFor :: Text -> Defaults
inForceFor = (`moduleDefaults` "M") . described

-- | The extensions a @.cabal@ of this shape puts in force.
extensions :: Text -> Set Extension
extensions = (`effectiveExtensions` "") . inForceFor

-- | The modules the mixins of a @.cabal@ of this shape give other names.
renamedIn :: Text -> [(Text, (Text, Text))]
renamedIn fields =
  [ renamed
  | (_, _, branches) <- packageComponents (described fields),
    branch <- branches,
    renamed <- renamedModules (sectionInfo (ownSection branch))
  ]

-- | A library whose @cpp-options@ define @FAST@ and a suite whose define
-- @SLOW@.
macrosOfTwoComponents :: Text
macrosOfTwoComponents =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "  cpp-options: -DFAST",
      "",
      "test-suite spec",
      "  type: exitcode-stdio-1.0",
      "  main-is: S.hs",
      "  hs-source-dirs: test",
      "  cpp-options: -DSLOW"
    ]

-- | A library with no @-pgmL@, and a suite and an executable whose
-- @ghc-options@ read their literate modules with @markdown-unlit@, the
-- second naming it attached to the flag.
literateOfThreeComponents :: Text
literateOfThreeComponents =
  T.unlines
    [ "cabal-version: 2.4",
      "name: demo",
      "version: 0",
      "",
      "library",
      "  exposed-modules: M",
      "  hs-source-dirs: src",
      "",
      "test-suite readme",
      "  type: exitcode-stdio-1.0",
      "  main-is: README.lhs",
      "  hs-source-dirs: test",
      "  ghc-options: -Wall -pgmL markdown-unlit",
      "",
      "executable tour",
      "  main-is: Tour.lhs",
      "  hs-source-dirs: tour",
      "  ghc-options: -pgmLmarkdown-unlit"
    ]

-- | A @.cabal@ file whose library declares one module.
withModule :: Text -> Text
withModule m =
  "cabal-version: 2.4\nname: t\nversion: 0\nlibrary\n  exposed-modules: "
    <> m
    <> "\n"

-- | What a @.cabal@ file holding the fields given describes, for a package
-- @t@ at version 0.
described :: Text -> GenericPackageDescription
described fields =
  either (error . T.unpack . describePackageProblem) id $
    parsePackageDescription "t.cabal" (T.encodeUtf8 (cabalHeader <> fields))
