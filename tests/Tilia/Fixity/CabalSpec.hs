{-# LANGUAGE OverloadedStrings #-}

-- | Reading a package's description out of its @.cabal@ file and its
-- tarball.
module Tilia.Fixity.CabalSpec (spec) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Package (declaredModuleNames)
import Tilia.Fixity.Archive (Archive (..), InArchive (..), moduleIn)
import Tilia.Fixity.Cabal
import Tilia.TestUtils (cabalHeader, described)

spec :: Spec
spec = do
  describe "finding the cabal file in an archive" $ do
    it "spells an entry's path the way the archive holds it" $
      entryPosixPath (entryFor "hspec-2.11.17/hspec.cabal" "")
        `shouldBe` "hspec-2.11.17/hspec.cabal"

    it "is the same spelling on every machine" $
      entryPosixPath (entryFor "hspec-2.11.17/hspec.cabal" "")
        `shouldBe` Tar.fromTarPathToPosixPath
          (Tar.entryTarPath (entryFor "hspec-2.11.17/hspec.cabal" ""))

    it "knows a package's own cabal file from one further down" $
      fmap
        cabalFileAtTop
        [ "hspec-2.11.17/hspec.cabal",
          "hspec-2.11.17/vendor/other.cabal",
          "hspec.cabal"
        ]
        `shouldBe` [True, False, False]

    it "reads only a path written with the separator a tar file uses" $
      cabalFileAtTop "hspec-2.11.17\\hspec.cabal" `shouldBe` False

    it "takes the modules out of an archive's cabal file" $
      cabalFileInArchive
        ( archiveOf
            [ ("hspec-2.11.17/Setup.lhs", "main = undefined\n"),
              ( "hspec-2.11.17/hspec.cabal",
                cabalHeader
                  <> "library\n\
                     \  exposed-modules: Test.Hspec, Test.Hspec.Runner\n"
              )
            ]
        )
        `shouldSatisfy` maybe
          False
          (elem "Test.Hspec.Runner" . declaredModuleNames)

  describe "a tarball that cannot be read" $ do
    it "leaves its package unread when it is not gzip" $
      withTarball "not really a tarball" $ \path ->
        packageModules path `shouldReturn` Nothing

    it "leaves its package unread when it is cut short in its cabal file" $ do
      let names = ["M" <> T.pack (show n) | n <- [1 .. 5000 :: Int]]
          cabal =
            cabalHeader
              <> "library\n  exposed-modules: "
              <> T.intercalate ", " names
          whole = GZip.compress (Tar.write [entryFor "big-1.0/big.cabal" cabal])
      withTarball (BL.take (BL.length whole `div` 2) whole) $ \path ->
        packageModules path `shouldReturn` Nothing

  describe "a module's file in an archive" $ do
    it "is found under a source directory" $
      textOf "src" "Foo.Parser" [("t-0/src/Foo/Parser.hs", "found")]
        `shouldBe` Just "found"

    it "is found in the package directory" $
      textOf "." "Parser" [("t-0/Parser.hs", "found")]
        `shouldBe` Just "found"

    it "is found under a source directory however it is spelled" $
      fmap
        (\dir -> textOf dir "Parser" [("t-0/src/Parser.hs", "found")])
        ["src/", "./src"]
        `shouldBe` [Just "found", Just "found"]

    it "is not a file of that name below a source directory" $
      textOf "src" "Parser" [("t-0/src/Foo/Parser.hs", "module Foo.Parser")]
        `shouldBe` Nothing

    it "is not a file under a directory of that name further down" $
      textOf "src" "Parser" [("t-0/vendor/src/Parser.hs", "vendored")]
        `shouldBe` Nothing

    it "is the code of a literate module written with bird tracks" $
      textOf
        "."
        "Parser"
        [ ( "t-0/Parser.lhs",
            "A parser.\n\n> module Parser where\n>\n#if A\n> f = 1\n#endif\n"
          )
        ]
        `shouldBe` Just "\n\n  module Parser where\n \n#if A\n  f = 1\n#endif\n"

    it "is the code of a literate module written in code blocks" $
      textOf
        "."
        "Parser"
        [ ( "t-0/Parser.lhs",
            "A parser.\n\\begin{code}\nmodule Parser where\n\\end{code}\n\
            \> code too\n\\begin{spec}\nf = 1\n\\end{spec}\n"
          )
        ]
        `shouldBe` Just "\n\nmodule Parser where\n\n  code too\n\n\n\n"

    it "holds what a Haskell file it includes holds, in the tarball's paths" $
      textOf
        "src"
        "Parser.Posix"
        [ ("t-0/src/Parser/Posix.hs", "#define OS Posix\n#include \"../A.hs\"\n"),
          ("t-0/src/A.hs", "module Parser.OS where\n")
        ]
        `shouldBe` Just "#define OS Posix\nmodule Parser.OS where\n"

-- | The text an archive of these files gives for a module, where its
-- @.cabal@ file names this source directory.
textOf :: FilePath -> Text -> [(FilePath, BS.ByteString)] -> Maybe Text
textOf dir modName files =
  case moduleIn modName (Archive (Just cabal) files) of
    Just (Haskell text _) -> Just text
    _ -> Nothing
  where
    cabal =
      described ("library\n  hs-source-dirs: " <> T.pack dir <> "\n")

-- | A tar entry at the given path, holding the given text.
entryFor :: FilePath -> Text -> Tar.Entry
entryFor path contents = case Tar.toTarPath False path of
  Left why -> error why
  Right tarPath -> Tar.fileEntry tarPath (BL.fromStrict (T.encodeUtf8 contents))

-- | Run something with a tarball holding these bytes.
withTarball :: BL.ByteString -> (FilePath -> Expectation) -> Expectation
withTarball bytes act =
  withSystemTempDirectory "tilia-tarball" $ \dir -> do
    let path = dir </> "big-1.0.tar.gz"
    BL.writeFile path bytes
    act path

-- | An archive of those entries, in order.
archiveOf :: [(FilePath, Text)] -> Tar.Entries e
archiveOf = foldr (Tar.Next . uncurry entryFor) Tar.Done
