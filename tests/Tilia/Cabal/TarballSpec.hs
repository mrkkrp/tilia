{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Reading a package's source tarball: the modules its @.cabal@ file
-- declares and what it holds for a module.
module Tilia.Cabal.TarballSpec (spec) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Data.ByteString.Lazy qualified as BL
import Data.Choice (pattern Do, pattern Don't)
import Data.Foldable (for_)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Tarball
import Tilia.TestUtils (cabalHeader)

spec :: Spec
spec = do
  describe "finding the cabal file in a tarball" $ do
    it "takes the modules out of the package's own cabal file" $
      ( fmap (elem "Test.Hspec.Runner")
          <$> modulesOf
            [ ("hspec-2.11.17/Setup.lhs", "main = undefined\n"),
              ( "hspec-2.11.17/hspec.cabal",
                cabalHeader
                  <> "library\n\
                     \  exposed-modules: Test.Hspec, Test.Hspec.Runner\n"
              )
            ]
      )
        `shouldReturn` Just True

    it "takes no cabal file further down or above the package's directory" $
      for_ ["hspec-2.11.17/vendor/other.cabal", "hspec.cabal"] $ \path ->
        modulesOf [(path, declaring)] `shouldReturn` Nothing

    it "reads only a path written with the separator a tar file uses" $
      modulesOf [("hspec-2.11.17\\hspec.cabal", declaring)]
        `shouldReturn` Nothing

    it "takes the modules of every library, hidden ones too, and no others" $
      modulesOf
        [ ( "t-0/t.cabal",
            cabalHeader
              <> "library\n\
                 \  exposed-modules: A\n\
                 \  other-modules: B\n\
                 \library internal\n\
                 \  exposed-modules: C\n\
                 \foreign-library f\n\
                 \  type: native-shared\n\
                 \  other-modules: D\n\
                 \executable e\n\
                 \  main-is: Main.hs\n\
                 \  other-modules: E\n\
                 \test-suite t\n\
                 \  type: exitcode-stdio-1.0\n\
                 \  main-is: Main.hs\n\
                 \  other-modules: F\n\
                 \benchmark b\n\
                 \  type: exitcode-stdio-1.0\n\
                 \  main-is: Main.hs\n\
                 \  other-modules: G\n"
          )
        ]
        `shouldReturn` Just ["A", "B", "C"]

  describe "a tarball that cannot be read" $ do
    it "leaves its package unread when it is not gzip" $
      withTarball "not really a tarball" packageModules
        `shouldReturn` Nothing

    it "leaves its package unread when it is cut short in its cabal file" $ do
      let names = ["M" <> T.pack (show n) | n <- [1 .. 5000 :: Int]]
          cabal =
            cabalHeader
              <> "library\n  exposed-modules: "
              <> T.intercalate ", " names
          whole = tarballOf [("big-1.0/big.cabal", cabal)]
      withTarball (BL.take (BL.length whole `div` 2) whole) packageModules
        `shouldReturn` Nothing

    it "leaves its modules unread when it is not gzip" $
      isNothing <$> withTarball "not really a tarball" readTarball
        `shouldReturn` True

  describe "a module's file in a tarball" $ do
    it "is found under a source directory" $
      textOf "src" "Foo.Parser" [("t-0/src/Foo/Parser.hs", "found")]
        `shouldReturn` Just "found"

    it "is found in the package directory" $
      textOf "." "Parser" [("t-0/Parser.hs", "found")]
        `shouldReturn` Just "found"

    it "is found under any of the source directories" $
      textOf "src, lib" "Parser" [("t-0/lib/Parser.hs", "found")]
        `shouldReturn` Just "found"

    it "is found under a source directory however it is spelled" $
      traverse
        (\dir -> textOf dir "Parser" [("t-0/src/Parser.hs", "found")])
        ["src/", "./src"]
        `shouldReturn` [Just "found", Just "found"]

    it "is not a file of that name below a source directory" $
      textOf "src" "Parser" [("t-0/src/Foo/Parser.hs", "module Foo.Parser")]
        `shouldReturn` Nothing

    it "is not a file under a directory of that name further down" $
      textOf "src" "Parser" [("t-0/vendor/src/Parser.hs", "vendored")]
        `shouldReturn` Nothing

    it "is not found in a tarball without a cabal file" $
      withTarball (tarballOf [("t-0/Parser.hs", "found")]) $ \path ->
        (moduleIn "Parser" =<<) <$> readTarball path
          `shouldReturn` Nothing

    it "is read past the byte order mark it begins with" $
      textOf "." "Parser" [("t-0/Parser.hs", "\xFEFFmodule Parser where\n")]
        `shouldReturn` Just "module Parser where\n"

    it "is the code of a literate module written with bird tracks" $
      textOf
        "."
        "Parser"
        [ ( "t-0/Parser.lhs",
            "A parser.\n\n> module Parser where\n>\n#if A\n> f = 1\n#endif\n"
          )
        ]
        `shouldReturn` Just "\n\nmodule Parser where\n\n#if A\nf = 1\n#endif\n"

    it "is the code of a literate module written in code blocks" $
      textOf
        "."
        "Parser"
        [ ( "t-0/Parser.lhs",
            "A parser.\n\\begin{code}\nmodule Parser where\n\\end{code}\n\
            \> code too\n\\begin{spec}\nf = 1\n\\end{spec}\n"
          )
        ]
        `shouldReturn` Just
          "\n\nmodule Parser where\n{- TILIA_PROSE 0 -}\n  code too\n"

    it "is nothing to read where it is written for hsc2hs" $
      foundIn "." "Parser" [("t-0/Parser.hsc", "#include <stdio.h>\n")]
        `shouldReturn` Just ForHsc

    it "is the .hs file where the package also holds it as .hsc" $
      textOf
        "."
        "Parser"
        [ ("t-0/Parser.hsc", "#include <stdio.h>\n"),
          ("t-0/Parser.hs", "generated")
        ]
        `shouldReturn` Just "generated"

    it "holds what a Haskell file it includes holds, in the tarball's paths" $
      foundIn
        "src"
        "Parser.Posix"
        [ ("t-0/src/Parser/Posix.hs", "#define OS Posix\n#include \"../A.hs\"\n"),
          ("t-0/src/A.hs", "module Parser.OS where\n")
        ]
        `shouldReturn` Just
          ( Haskell
              "#define OS Posix\nmodule Parser.OS where\n"
              (Don't #includesUnread)
          )

    it "says so where it includes a file it cannot read in" $
      for_ ["\"config.h\"", "\"Missing.hs\""] $ \name -> do
        let text = "#include " <> name <> "\nmodule Parser where\n"
        foundIn "." "Parser" [("t-0/Parser.hs", text)]
          `shouldReturn` Just (Haskell text (Do #includesUnread))

-- | The modules a tarball of these files declares.
modulesOf :: [(FilePath, Text)] -> IO (Maybe [Text])
modulesOf files = withTarball (tarballOf files) packageModules

-- | The text a tarball of these files holds for a module, where its
-- @.cabal@ file names this source directory.
textOf :: FilePath -> Text -> [(FilePath, Text)] -> IO (Maybe Text)
textOf dir modName files =
  foundIn dir modName files >>= \case
    Just (Haskell text _) -> pure (Just text)
    _ -> pure Nothing

-- | What a tarball of these files holds for a module, where its @.cabal@
-- file names this source directory.
foundIn :: FilePath -> Text -> [(FilePath, Text)] -> IO (Maybe ModuleText)
foundIn dir modName files =
  withTarball (tarballOf (("t-0/t.cabal", cabal) : files)) $ \path ->
    (moduleIn modName =<<) <$> readTarball path
  where
    cabal =
      cabalHeader <> "library\n  hs-source-dirs: " <> T.pack dir <> "\n"

-- | A @.cabal@ file that declares one module.
declaring :: Text
declaring = cabalHeader <> "library\n  exposed-modules: A\n"

-- | A gzipped tarball of these files, in order.
tarballOf :: [(FilePath, Text)] -> BL.ByteString
tarballOf = GZip.compress . Tar.write . fmap (uncurry entryFor)

-- | A tar entry at the given path, holding the given text.
entryFor :: FilePath -> Text -> Tar.Entry
entryFor path contents = case Tar.toTarPath False path of
  Left why -> error why
  Right tarPath -> Tar.fileEntry tarPath (BL.fromStrict (T.encodeUtf8 contents))

-- | Run something with a tarball holding these bytes.
withTarball :: BL.ByteString -> (FilePath -> IO a) -> IO a
withTarball bytes act =
  withSystemTempDirectory "tilia-tarball" $ \dir -> do
    let path = dir </> "t-0.tar.gz"
    BL.writeFile path bytes
    act path
