{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Formatting what an editor holds of a module.
module Tilia.EditorSpec (spec) where

import Control.Exception (throwIO)
import Data.Choice (pattern Don't)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Version (makeVersion)
import GHC.LanguageExtensions.Type (Extension (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Editor
  ( Compiled (..),
    Outcome (..),
    compiledSession,
    editorSession,
    formatBuffer,
  )
import Tilia.Fixity (Direction (..), Fixity (..), Namespace (..), OpName (..))
import Tilia.Fixity.Interface
  ( Interface (..),
    InterfaceExport (..),
    InterfaceName (..),
  )
import Tilia.Format.Error (FormatError, formatErrorExitCode)
import Tilia.TestUtils (withOpsProject)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = describe "formatting what an editor holds" $ do
  it "formats the buffer rather than the file it comes from" $
    withProject $ \buffer ->
      buffer ("src" </> "Ops.hs") "module Ops where\nx=1\n"
        `shouldReturn` CameTo "module Ops where\n\nx = 1\n"

  it "says nothing changed where nothing would" $
    withProject $ \buffer ->
      buffer ("src" </> "Ops.hs") "module Ops where\n\nx = 1\n"
        `shouldReturn` CameOut

  it "formats a module that is not on disk yet" $
    withProject $ \buffer ->
      buffer ("src" </> "New.hs") "module New where\nx=1\n"
        `shouldReturn` CameTo "module New where\n\nx = 1\n"

  it "keeps the line endings of the buffer" $
    withProject $ \buffer ->
      buffer ("src" </> "Ops.hs") "module Ops where\r\nx=1\r\n"
        `shouldReturn` CameTo "module Ops where\r\n\r\nx = 1\r\n"

  it "keeps the byte order mark the buffer begins with" $
    withProject $ \buffer ->
      buffer ("src" </> "Ops.hs") "\xFEFFmodule Ops where\nx=1\n"
        `shouldReturn` CameTo "\xFEFFmodule Ops where\n\nx = 1\n"

  it "takes fixities from the modules the buffer imports" $
    withProject $ \buffer ->
      buffer ("src" </> "Uses.hs") "module Uses where\nimport Ops\nx=a <+> b\n"
        `shouldReturn` CameTo "module Uses where\n\nimport Ops\n\nx = a <+> b\n"

  it "puts the imports of the project's own modules after the rest" $
    withProject $ \buffer ->
      buffer ("src" </> "Uses.hs") importsOfBoth
        `shouldReturn` CameTo importsOfBothGrouped

  it "takes an import naming another package for one of that package's" $
    withProject $ \buffer ->
      buffer ("src" </> "Uses.hs") importsByPackage
        `shouldReturn` CameTo importsByPackageGrouped

  it "takes fixities from a module that begins with a byte order mark" $
    withProject $ \buffer ->
      buffer
        ("src" </> "Uses.hs")
        "module Uses where\nimport Marked\nx=a <-> b\n"
        `shouldReturn` CameTo
          "module Uses where\n\nimport Marked\n\nx = a <-> b\n"

  it "declines an operator from a module it cannot read" $
    withProject $ \buffer ->
      buffer
        ("src" </> "Uses.hs")
        "module Uses where\nimport Nowhere\nx=a <?> b\n"
        `shouldReturn` CameDeclined 24

  it "reads an operator from a module only a flag that is off adds"
    $ withProjectHolding
      [("fake.cabal", flagged), ("src" </> "Fast.hs", fastOps)]
    $ \buffer ->
      buffer ("src" </> "Uses.hs") flaggedOff `shouldReturn` CameOut

  it "takes fixities for a buffer whose branches do not parse together" $
    withProject $ \buffer ->
      buffer ("src" </> "Checks.hs") alternatives `shouldReturn` CameOut

  it
    "declines an operator it cannot settle where the branches do not parse together"
    $ withProject
    $ \buffer ->
      buffer ("src" </> "Uses.hs") alternativesUsingUnknown
        `shouldReturn` CameDeclined 24

  it "leaves alone a file the project's .tiliaignore excludes" $
    withProject $ \buffer ->
      buffer ("src" </> "Generated.hs") "module Generated where\nx=1\n"
        `shouldReturn` CameOut

  it "fails on a buffer that does not parse" $
    withProject $ \buffer ->
      buffer ("src" </> "Ops.hs") "module Ops where\nx = (\n"
        `shouldReturn` CameFailed 10

  it "fails on a file no package of the project holds" $
    withProject $ \buffer ->
      buffer "Scratch.hs" "module Scratch where\nx=1\n"
        `shouldReturn` CameFailed 9

  it "fails where no project is above the file" $
    withSystemTempDirectory "tilia-editor" $ \dir ->
      either (Just . failure) (const Nothing)
        <$> editorSession
          (dir </> "A.hs")
          (Don't #useCache)
          (Don't #download)
          (Don't #checkAst)
          (Don't #checkIdempotence)
          (Don't #debugFixity)
        `shouldReturn` Just 2

  it "fails where a .cabal file of the project does not parse" $
    inProject [] $ \project -> do
      writeUtf8File (project </> "fake.cabal") "library\n  exposed-modules: {\n"
      either (Just . failure) (const Nothing)
        <$> editorSession
          (project </> "src" </> "Ops.hs")
          (Don't #useCache)
          (Don't #download)
          (Don't #checkAst)
          (Don't #checkIdempotence)
          (Don't #debugFixity)
        `shouldReturn` Just 4

  it "fails before solving where the project names no packages" $
    withSystemTempDirectory "tilia-editor" $ \dir -> do
      writeUtf8File (dir </> "cabal.project") "packages: missing\n"
      either (Just . failure) (const Nothing)
        <$> editorSession
          (dir </> "A.hs")
          (Don't #useCache)
          (Don't #download)
          (Don't #checkAst)
          (Don't #checkIdempotence)
          (Don't #debugFixity)
        `shouldReturn` Just 4

  describe "given the project's tilia.toml" $ do
    it "breaks what runs past the column limit it sets" $
      withProjectHolding [("tilia.toml", "column-limit = 20\n")] $ \buffer ->
        buffer ("src" </> "Ops.hs") breakable
          `shouldReturn` CameTo brokenAtTwenty

    it "breaks at the column limit it sets under the preprocessor" $
      withProjectHolding [("tilia.toml", "column-limit = 20\n")] $ \buffer ->
        buffer ("src" </> "Ops.hs") conditionallyBreakable
          `shouldReturn` CameTo conditionallyBrokenAtTwenty

    it "breaks at the column limit it sets given what compiling establishes" $
      withCompiledHolding [("tilia.toml", "column-limit = 20\n")] $ \buffer ->
        buffer ("src" </> "Ops.hs") breakable
          `shouldReturn` CameTo brokenAtTwenty

    it "formats a file it lists that no package of the project holds"
      $ withProjectHolding
        [ ("tilia.toml", "[extra-formattable-files]\n\"Scratch.hs\" = \"lib:fake\"\n"),
          ("Scratch.hs", "module Scratch where\nx=1\n")
        ]
      $ \buffer ->
        buffer "Scratch.hs" "module Scratch where\nx=1\n"
          `shouldReturn` CameTo "module Scratch where\n\nx = 1\n"

    it "fails where it cannot be used" $
      withProjectHolding [("tilia.toml", "column-limit = 0\n")] $ \buffer ->
        buffer ("src" </> "Ops.hs") "module Ops where\nx=1\n"
          `shouldReturn` CameFailed 5

  describe "a cabal script" $ do
    it "takes what its block puts in force where the project lists it"
      $ withProjectHolding
        [ ("tilia.toml", "[extra-formattable-files]\n\"scripts/\" = \"cabal-script\"\n"),
          ("scripts" </> "S.hs", lambdaScript)
        ]
      $ \buffer ->
        buffer ("scripts" </> "S.hs") lambdaScript
          `shouldReturn` CameTo lambdaScriptFormatted

    it "is formatted where a lone tilia.toml lists it" $
      withSystemTempDirectory "tilia-editor" $ \dir -> do
        writeUtf8File
          (dir </> "tilia.toml")
          "[extra-formattable-files]\n\"S.hs\" = \"cabal-script\"\n"
        writeUtf8File (dir </> "S.hs") lambdaScript
        editorSession
          (dir </> "S.hs")
          (Don't #useCache)
          (Don't #download)
          (Don't #checkAst)
          (Don't #checkIdempotence)
          (Don't #debugFixity)
          >>= \case
            Left e -> expectationFailure (show (failure e))
            Right session ->
              came <$> formatBuffer session (dir </> "S.hs") lambdaScript
                `shouldReturn` CameTo lambdaScriptFormatted

  describe "given what compiling the project establishes" $ do
    it "puts the imports of the project's own modules after the rest" $
      withCompiled $ \buffer ->
        buffer ("src" </> "Uses.hs") importsOfBoth
          `shouldReturn` CameTo importsOfBothGrouped

    it "takes fixities from the interfaces it is given" $
      withCompiled $ \buffer ->
        buffer
          ("src" </> "Uses.hs")
          "module Uses where\nimport Ops\nx=a <+> b\n"
          `shouldReturn` CameTo
            "module Uses where\n\nimport Ops\n\nx = a <+> b\n"

    it "declines an operator from a module it is given no interface of" $
      withCompiled $ \buffer ->
        buffer
          ("src" </> "Uses.hs")
          "module Uses where\nimport Nowhere\nx=a <?> b\n"
          `shouldReturn` CameDeclined 24

    it "parses with the extensions it is given rather than the package's" $
      withCompiled $ \buffer ->
        buffer
          ("src" </> "Uses.hs")
          "module Uses where\nf = \\case\n    _ -> 1\n"
          `shouldReturn` CameTo "module Uses where\n\nf = \\case\n  _ -> 1\n"

    it "fails a module whose formatting throws rather than throwing itself" $
      withCompiled $ \buffer ->
        buffer
          ("src" </> "Uses.hs")
          "module Uses where\nimport Boom\nx=a <?> b\n"
          `shouldReturn` CameFailed 29

    it "leaves out the branches the versions it is given rule out" $
      withCompiled $ \buffer ->
        buffer ("src" </> "Uses.hs") versioned `shouldReturn` CameOut

    it "leaves alone a file the project's .tiliaignore excludes" $
      withCompiled $ \buffer ->
        buffer ("src" </> "Generated.hs") "module Generated where\nx=1\n"
          `shouldReturn` CameOut

-- | A cabal script whose block turns on @LambdaCase@, which it uses.
lambdaScript :: Text
lambdaScript =
  T.unlines
    [ "{- cabal:",
      "build-depends: base",
      "default-extensions: LambdaCase",
      "-}",
      "f = \\case",
      "    _ -> 1"
    ]

-- | 'lambdaScript', formatted.
lambdaScriptFormatted :: Text
lambdaScriptFormatted =
  T.unlines
    [ "{- cabal:",
      "build-depends: base",
      "default-extensions: LambdaCase",
      "-}",
      "f = \\case",
      "  _ -> 1"
    ]

-- | A module importing one of the project's own modules among others, with
-- a comment between them.
importsOfBoth :: Text
importsOfBoth =
  T.unlines
    [ "module Uses where",
      "import Ops",
      "",
      "-- Sorting.",
      "import Data.List (sort)",
      "import Data.Char",
      "x = sort"
    ]

-- | 'importsOfBoth', with the project's own modules after the rest and no
-- empty line in either group.
importsOfBothGrouped :: Text
importsOfBothGrouped =
  T.unlines
    [ "module Uses where",
      "",
      "import Data.Char",
      "-- Sorting.",
      "import Data.List (sort)",
      "",
      "import Ops",
      "",
      "x = sort"
    ]

-- | A module importing the project's own module and a module of the same
-- name from another package, each by the name of its package.
importsByPackage :: Text
importsByPackage =
  T.unlines
    [ "{-# LANGUAGE PackageImports #-}",
      "module Uses where",
      "import \"fake\" Ops",
      "import qualified \"other\" Ops as Other",
      "import Data.List (sort)",
      "x = sort"
    ]

-- | 'importsByPackage', with the import naming the project's package after
-- the rest.
importsByPackageGrouped :: Text
importsByPackageGrouped =
  T.unlines
    [ "{-# LANGUAGE PackageImports #-}",
      "",
      "module Uses where",
      "",
      "import Data.List (sort)",
      "import qualified \"other\" Ops as Other",
      "",
      "import \"fake\" Ops",
      "",
      "x = sort"
    ]

-- | A module with a binding that runs past column 20.
breakable :: Text
breakable = T.unlines ["module Ops where", "xs = [alpha, beta, gamma]"]

-- | 'breakable', broken where it runs past column 20.
brokenAtTwenty :: Text
brokenAtTwenty =
  T.unlines
    [ "module Ops where",
      "",
      "xs =",
      "  [ alpha,",
      "    beta,",
      "    gamma",
      "  ]"
    ]

-- | 'breakable', in each branch of a conditional.
conditionallyBreakable :: Text
conditionallyBreakable =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Ops where",
      "#ifdef FLAG",
      "xs = [alpha, beta, gamma]",
      "#else",
      "xs = [alpha, beta, delta]",
      "#endif"
    ]

-- | 'conditionallyBreakable', broken where it runs past column 20.
conditionallyBrokenAtTwenty :: Text
conditionallyBrokenAtTwenty =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "",
      "module Ops where",
      "",
      "#ifdef FLAG",
      "xs =",
      "  [ alpha,",
      "    beta,",
      "    gamma",
      "  ]",
      "#else",
      "xs =",
      "  [ alpha,",
      "    beta,",
      "    delta",
      "  ]",
      "#endif"
    ]

-- | A formatted module with a conditional around two alternatives, which do
-- not parse one after the other.
alternatives :: Text
alternatives =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "",
      "module Checks where",
      "",
      "g :: IO ()",
      "g =",
      "#ifdef CHECK",
      "  id $",
      "    do",
      "      print 1",
      "#else",
      "  do",
      "    print 1",
      "#endif",
      "",
      "h :: Int -> String",
      "h n =",
      "  error $",
      "    \"count: \" ++ show n"
    ]

-- | The same kind of alternatives, using an operator from a module that
-- cannot be read.
alternativesUsingUnknown :: Text
alternativesUsingUnknown =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Uses where",
      "import Nowhere",
      "x =",
      "#ifdef CHECK",
      "  id $ do",
      "    a <?> b",
      "#else",
      "  do",
      "    a <?> b",
      "#endif"
    ]

-- | A module with a branch for a version of the package other than the one
-- built, which uses an operator from a module only that version has.
versioned :: Text
versioned =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "",
      "module Uses where",
      "",
      "#if MIN_VERSION_fake(1,0,0)",
      "import Nowhere",
      "",
      "x = a <?> b",
      "#else",
      "import Ops",
      "",
      "x = a <+> b",
      "#endif"
    ]

-- | The package of 'withProject', with @FAST@ defined and @Fast@ added
-- under a flag that is off.
flagged :: Text
flagged =
  T.unlines
    [ "cabal-version: 2.4",
      "name: fake",
      "version: 0.1.0.0",
      "flag fast",
      "  default: False",
      "library",
      "  exposed-modules: Ops, Marked, Uses",
      "  hs-source-dirs: src",
      "  build-depends: base",
      "  default-language: Haskell2010",
      "  if flag(fast)",
      "    other-modules: Fast",
      "    cpp-options: -DFAST"
    ]

-- | The module 'flagged' adds under its flag, declaring @infixr 5 <?>@.
fastOps :: Text
fastOps =
  T.unlines
    [ "module Fast where",
      "",
      "infixr 5 <?>",
      "",
      "(<?>) :: Int -> Int -> Int",
      "a <?> b = a + b"
    ]

-- | A module with a branch behind @FAST@, which uses an operator from
-- @Fast@.
flaggedOff :: Text
flaggedOff =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "",
      "module Uses where",
      "",
      "#ifdef FAST",
      "import Fast",
      "",
      "x = a <?> b",
      "#else",
      "import Ops",
      "",
      "x = a <+> b",
      "#endif"
    ]

-- | What formatting a buffer came to, with errors told apart by the status
-- they exit with.
data Came
  = -- | Nothing to change.
    CameOut
  | -- | Formatted into this.
    CameTo Text
  | -- | Declined.
    CameDeclined Int
  | -- | Failed.
    CameFailed Int
  deriving (Eq, Show)

-- | Tell what became of a buffer.
came :: Outcome -> Came
came = \case
  Unchanged -> CameOut
  Changed _ formatted -> CameTo formatted
  Declined e -> CameDeclined (failure e)
  Failed e -> CameFailed (failure e)

-- | The status a failure exits with.
failure :: FormatError -> Int
failure = formatErrorExitCode

-- | A project with a module declaring @infixl 6 <+>@, one beginning with a
-- byte order mark declaring @infixr 0 <->@, and a @.tiliaignore@
-- excluding @src/Generated.hs@, handed to the test as a way to format a
-- buffer as one of its files.
withProject :: ((FilePath -> Text -> IO Came) -> Expectation) -> Expectation
withProject = withProjectHolding []

-- | 'withProject', with further files in the project.
withProjectHolding ::
  -- | The files, by their paths in the project.
  [(FilePath, Text)] ->
  -- | The test, given a way to format a buffer as one of the files.
  ((FilePath -> Text -> IO Came) -> Expectation) ->
  Expectation
withProjectHolding files act =
  inProject files $ \project ->
    act $ \file text -> do
      let path = project </> file
      editorSession
        path
        (Don't #useCache)
        (Don't #download)
        (Don't #checkAst)
        (Don't #checkIdempotence)
        (Don't #debugFixity)
        >>= \case
          Left e -> pure (CameFailed (failure e))
          Right session -> came <$> formatBuffer session path text

-- | The project of 'withProject', with what compiling it would establish
-- given instead of a plan: @LambdaCase@ in force, version 0.1.0.0 of the
-- package, and the interfaces of @Ops@ and of an empty @Prelude@; asking for
-- that of @Boom@ throws.
withCompiled :: ((FilePath -> Text -> IO Came) -> Expectation) -> Expectation
withCompiled = withCompiledHolding []

-- | 'withCompiled', with further files in the project.
withCompiledHolding ::
  -- | The files, by their paths in the project.
  [(FilePath, Text)] ->
  -- | The test, given a way to format a buffer as one of the files.
  ((FilePath -> Text -> IO Came) -> Expectation) ->
  Expectation
withCompiledHolding files act =
  inProject files $ \project ->
    act $ \file text -> do
      let path = project </> file
      compiledSession path compiled (Don't #checkAst) (Don't #checkIdempotence)
        >>= \case
          Left e -> pure (CameFailed (failure e))
          Right session -> came <$> formatBuffer session path text
  where
    compiled =
      Compiled
        { compiledExtensions = [ImplicitPrelude, LambdaCase],
          compiledWith = makeVersion [9, 14, 1],
          compiledPackages = Map.singleton "fake" (makeVersion [0, 1, 0, 0]),
          compiledInterface = \case
            "Boom" -> throwIO (userError "boom")
            m -> pure (Map.lookup m interfaces)
        }
    interfaces =
      Map.fromList
        [ ( "Ops",
            Interface
              { interfaceModule = "Ops",
                interfaceExports =
                  [Avail (InterfaceName "Ops" InTerms (OpName "<+>"))],
                interfaceFixities =
                  [(InTerms, OpName "<+>", Fixity LeftAssoc 6)]
              }
          ),
          ( "Prelude",
            Interface
              { interfaceModule = "Prelude",
                interfaceExports = [],
                interfaceFixities = []
              }
          )
        ]

-- | A project with a module declaring @infixl 6 <+>@, one beginning with a
-- byte order mark declaring @infixr 0 <->@, and a @.tiliaignore@ excluding
-- @src/Generated.hs@.
inProject ::
  -- | Further files of the project, by their paths in it.
  [(FilePath, Text)] ->
  -- | The test, given the project's directory.
  (FilePath -> Expectation) ->
  Expectation
inProject files =
  withOpsProject
    ( [ ( "src" </> "Marked.hs",
          T.unlines
            [ "\xFEFFmodule Marked ((<->)) where",
              "infixr 0 <->",
              "(<->) :: a -> a -> a",
              "(<->) = const"
            ]
        ),
        (".tiliaignore", "src/Generated.hs\n")
      ]
        <> files
    )
