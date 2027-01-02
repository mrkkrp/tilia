{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Formatting files, and what becomes of them.
module Tilia.FormatSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (throw)
import Data.ByteString qualified as BS
import Data.Choice (pattern Don't)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO qualified as T
import System.Directory
  ( createFileLink,
    getModificationTime,
    getPermissions,
    listDirectory,
    pathIsSymbolicLink,
    setOwnerExecutable,
    setOwnerWritable,
    setPermissions,
  )
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.Package (PackageProblem (..))
import Tilia.Corpus.Session (exampleSession)
import Tilia.Format
import Tilia.Format.Error
  ( FormatError (..),
    describeFormatError,
    formatErrorExitCode,
  )
import Tilia.Literate (LiterateStyle (..))
import Tilia.Pragma (Defaults (..), defaultsOf)
import Tilia.Session (Session)
import Tilia.Settings (defaultSettings)
import Tilia.Terminal.Palette (Coloration (..))
import Tilia.TestUtils (decline, failure, withBytes, withFiles)

spec :: Spec
spec = do
  describe "what became of a file" $ do
    it "counts a rewrite as a difference and nothing else" $
      fmap differs [Changed "a" "b", Unchanged, decline, failure]
        `shouldBe` [True, False, False, False]

  describe "the status a run leaves behind" $ do
    it "has none to give when nothing failed" $
      exitCodeOf
        [("A.hs", Unchanged), ("B.hs", decline), ("C.hs", Changed "a" "b")]
        `shouldBe` Nothing

    it "gives the code of the failure when there is one" $
      exitCodeOf [("A.hs", failure)]
        `shouldBe` Just (formatErrorExitCode (Unreadable "A.hs" "gone"))

    it "gives the lowest code when there are several" $
      exitCodeOf [("A.hs", failure), ("B.hs", otherFailure)]
        `shouldBe` Just
          (min (formatErrorExitCode unreadable) (formatErrorExitCode unclaimed))

    it "puts a failure of formatting itself before the lower code of another" $
      exitCodeOf
        [("A.hs", failure), ("B.hs", Failed (NotEquivalent "B.hs" "x"))]
        `shouldBe` Just (formatErrorExitCode (NotEquivalent "B.hs" "x"))

    it "does not depend on the order the failures came back in" $
      exitCodeOf [("A.hs", failure), ("B.hs", otherFailure)]
        `shouldBe` exitCodeOf [("B.hs", otherFailure), ("A.hs", failure)]

    it "is not swayed by a decline, however many there are" $
      exitCodeOf [("A.hs", decline), ("B.hs", decline)] `shouldBe` Nothing

    it "gives the code of a decline once declining is not allowed" $
      exitCodeOf
        [("A.hs", failIfDeclined decline), ("B.hs", failIfDeclined Unchanged)]
        `shouldBe` Just (formatErrorExitCode (PositionPragmas "A.hs"))

  describe "what would be written back" $ do
    it "is unchanged when the formatter gave back what was there" $
      differs <$> formatted "module A where\n" `shouldReturn` False

    it "is unchanged when a file with Windows endings formats to itself" $
      differs <$> formatted "module A where\r\n" `shouldReturn` False

    it "puts the file's own endings back on what it writes" $
      written <$> formatted "module A where\r\nx=1\r\n"
        `shouldReturn` Just "module A where\r\n\r\nx = 1\r\n"

    it "leaves a file that ends its lines with newlines alone" $
      written <$> formatted "module A where\nx=1\n"
        `shouldReturn` Just "module A where\n\nx = 1\n"

    it "counts a file whose endings disagree as one that would change" $
      differs <$> formatted "module A where\r\n\r\nx = 1\n"
        `shouldReturn` True

  describe "a module GHC reads translated" $
    it "is declined, and the translator named, where it does not parse" $
      formatted "{-# OPTIONS_GHC -F -pgmF hsx2hs #-}\nmodule A where\nx = <p/>\n"
        >>= \case
          Declined e ->
            describeFormatError Plain e
              `shouldBe` "will not format A.hs: GHC reads it as translated by"
                <> " hsx2hs, and it does not parse as written"
          _ -> expectationFailure "did not decline it"

  describe "a literate module" $ do
    it "is read as markdown-unlit reads it where its component says so" $
      written
        <$> formatFile
          ( exampleSession
              (Don't #check)
              defaultSettings
              ( Just
                  (defaultsOf False mempty []){defaultsLiterate = MarkdownUnlit}
              )
              mempty
          )
          "README.lhs"
          ( T.unlines
              [ "# Shelf",
                "",
                "> A quote, not code.",
                "",
                "```haskell",
                "module Main (main) where",
                "main :: IO ()",
                "main = putStrLn   \"shelf\"",
                "```"
              ]
          )
        `shouldReturn` Just
          ( T.unlines
              [ "# Shelf",
                "",
                "> A quote, not code.",
                "",
                "```haskell",
                "module Main (main) where",
                "",
                "main :: IO ()",
                "main = putStrLn \"shelf\"",
                "```"
              ]
          )

    it "fails, naming the line of its prose, where formatting moves it" $
      formatFile
        bareSession
        "A.lhs"
        ( T.unlines
            [ "> module A where",
              "",
              "> data T",
              ">   = A",
              "",
              "Another constructor.",
              "",
              ">   | B"
            ]
        )
        >>= \case
          Failed e ->
            describeFormatError Plain e
              `shouldBe` "formatting A.lhs moved the prose at line 6"
          _ -> expectationFailure "did not fail it"

  describe "putting a file back" $ do
    it "writes one that changed" $
      withSource "module A where\n" $ \path -> do
        _ <- writeBack (path, Changed "module A where\n" "module B where\n")
        T.readFile path `shouldReturn` "module B where\n"

    it "writes it as UTF-8, and as the bytes it was given" $
      withSource "module A where\n" $ \path -> do
        _ <- writeBack (path, Changed "module A where\n" "-- ✓ über\r\n")
        BS.readFile path `shouldReturn` T.encodeUtf8 "-- ✓ über\r\n"

    it "takes back exactly what it read, over a whole round trip" $
      withBytes (T.encodeUtf8 "-- ü\r\nmodule A where\r\nx=1\r\n") $ \path -> do
        _ <- traverse writeBack =<< formatFiles bareSession [path]
        BS.readFile path
          `shouldReturn` T.encodeUtf8 "-- ü\r\nmodule A where\r\n\r\nx = 1\r\n"

    it "leaves one that did not alone, down to its modification time" $
      untouched Unchanged

    it "leaves one it would not format alone" $
      untouched decline

    it "leaves one it could not format alone" $
      untouched failure

    it "fails one it cannot write, and says why, naming it once" $
      withSystemTempDirectory "tilia-run" $ \directory -> do
        let path = directory </> "gone" </> "A.hs"
        (_, outcome) <- writeBack (path, Changed "module A where\n" "x\n")
        case outcome of
          Failed e ->
            describeFormatError Plain e
              `shouldBe` "cannot write " <> T.pack path <> ": does not exist"
          _ -> expectationFailure "wrote a file it cannot write"

    it "leaves one it fails to write in full as it was" $
      withSource "module A where\n" $ \path -> do
        let cut = throw (userError "disk full")
        (_, outcome) <- writeBack (path, Changed "module A where\n" cut)
        T.readFile path `shouldReturn` "module A where\n"
        listDirectory (takeDirectory path) `shouldReturn` ["A.hs"]
        unwritten outcome `shouldBe` Just "disk full"

    it "fails one it may not write, and leaves it alone" $
      withSource "module A where\n" $ \path -> do
        setPermissions path . setOwnerWritable False =<< getPermissions path
        (_, outcome) <- writeBack (path, Changed "module A where\n" "x\n")
        unwritten outcome `shouldBe` Just "permission denied"
        T.readFile path `shouldReturn` "module A where\n"

    it "keeps the permissions of one it writes" $
      withSource "module A where\n" $ \path -> do
        setPermissions path . setOwnerExecutable True =<< getPermissions path
        permissions <- getPermissions path
        _ <- writeBack (path, Changed "module A where\n" "x\n")
        getPermissions path `shouldReturn` permissions

    it "writes the file a symbolic link points to, keeping the link" $
      withSource "module A where\n" $ \path -> do
        let link = takeDirectory path </> "B.hs"
        createFileLink path link
        _ <- writeBack (link, Changed "module A where\n" "x\n")
        pathIsSymbolicLink link `shouldReturn` True
        T.readFile path `shouldReturn` "x\n"

  describe "running over the files of a run" $
    it "formats the ones it reads and fails the ones it cannot" $
      withSource "module A where\nx=1\n" $ \path -> do
        outcomes <-
          formatFiles bareSession [path, path <> ".gone"]
        fmap (written . snd) outcomes
          `shouldBe` [Just "module A where\n\nx = 1\n", Nothing]
        exitCodeOf outcomes
          `shouldBe` Just (formatErrorExitCode (Unreadable "" ""))

----------------------------------------------------------------------------
-- Helpers

unreadable, unclaimed :: FormatError
unreadable = Unreadable "A.hs" "gone"
unclaimed = NoPackage "B.hs" NoPackageFile

-- | A file we could not format, for a reason other than 'failure''s.
otherFailure :: Outcome
otherFailure = Failed unclaimed

-- | A file with the given contents, in a directory of its own.
withSource :: Text -> (FilePath -> IO a) -> IO a
withSource contents act = withFiles [("A.hs", contents)] (act . (</> "A.hs"))

-- | A session in a project where only the boot packages can be read.
bareSession :: Session
bareSession = exampleSession (Don't #check) defaultSettings Nothing mempty

-- | What formatting a module of no package comes to.
formatted :: Text -> IO Outcome
formatted = formatFile bareSession "A.hs"

-- | Why a file could not be written back, if it could not.
unwritten :: Outcome -> Maybe Text
unwritten = \case
  Failed (Unwritable _ why) -> Just why
  _ -> Nothing

-- | What writing this outcome back would put in the file.
written :: Outcome -> Maybe Text
written = \case
  Changed _ wouldBe -> Just wouldBe
  _ -> Nothing

-- | Writing this outcome back should do nothing whatsoever.
untouched :: Outcome -> Expectation
untouched outcome =
  withSource "module A where\n" $ \path -> do
    stamped <- getModificationTime path
    threadDelay 10000
    _ <- writeBack (path, outcome)
    stampedAgain <- getModificationTime path
    stampedAgain `shouldBe` stamped
    T.readFile path `shouldReturn` "module A where\n"
