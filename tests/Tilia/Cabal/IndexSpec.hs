{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The index of a package repository that @cabal update@ keeps.
module Tilia.Cabal.IndexSpec (spec) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Index qualified as Index
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Distribution.Pretty (prettyShow)
import Distribution.Version (mkVersion)
import System.Directory (getFileSize)
import System.FilePath ((</>))
import Test.Hspec

import Tilia.Cabal.Index
import Tilia.Cabal.PackageCache (indexArchiveFile, indexTableFile)
import Tilia.Terminal.Progress (WorkUnit (..))
import Tilia.TestUtils (indexArchive, recording, withIndex)

spec :: Spec
spec = do
  describe "an index" $ do
    it "holds the versions of a package" $
      withRead releases $ \index ->
        sort (indexedVersions index "foo")
          `shouldBe` [mkVersion [1, 0], mkVersion [2, 0]]

    it "holds no versions of a package it does not name" $
      withRead releases $ \index ->
        indexedVersions index "nowhere" `shouldBe` []

    it "holds the latest revision of a .cabal file" $
      withRead releases $ \index ->
        indexedCabalFile index "foo" (mkVersion [2, 0])
          `shouldReturn` Just "name: foo\nversion: 2.0\nx-revision: 1\n"

    it "holds no .cabal file for a release it does not name" $
      withRead releases $ \index ->
        indexedCabalFile index "foo" (mkVersion [9, 9]) `shouldReturn` Nothing

    it "holds the versions the maintainers prefer" $
      withRead releases $ \index ->
        fmap prettyShow <$> preferredVersions index "foo"
          `shouldReturn` Just "<2.0 || >2.0"

    it "holds no preference where the maintainers said none" $
      withRead releases $ \index ->
        preferredVersions index "bar" `shouldReturn` Nothing

    it "holds the hash the repository signed a tarball with" $
      withRead releases $ \index ->
        indexedTarballHash index "foo" (mkVersion [1, 0])
          `shouldReturn` Just "c0ffee"

    it "holds no hash where the repository signed none" $
      withRead releases $ \index ->
        indexedTarballHash index "foo" (mkVersion [2, 0]) `shouldReturn` Nothing

    it "is not there where no index was written" $
      withIndex [] $ \repo ->
        isNothing <$> readPackageIndex (repo </> "elsewhere")
          `shouldReturn` True

  describe "an index with a table of its entries beside it" $ do
    it "reads what the table holds" $
      withIndex releases $ \repo -> do
        writeTable repo releases
        Just index <- readPackageIndex repo
        sort (indexedVersions index "foo")
          `shouldBe` [mkVersion [1, 0], mkVersion [2, 0]]

    it "reads on past where the table ends" $
      withIndex (releases <> later) $ \repo -> do
        writeTable repo releases
        Just index <- readPackageIndex repo
        sort (indexedVersions index "foo")
          `shouldBe` [mkVersion [1, 0], mkVersion [2, 0], mkVersion [3, 0]]

    it "reads the archive only past where the table ends" $
      withIndex (releases <> later) $ \repo -> do
        writeTable repo releases
        blanked repo releases
        Just index <- readPackageIndex repo
        sort (indexedVersions index "foo")
          `shouldBe` [mkVersion [1, 0], mkVersion [2, 0], mkVersion [3, 0]]

    it "reads the archive through where the table cannot be read" $
      withIndex releases $ \repo -> do
        BS.writeFile (repo </> indexTableFile) "not a table"
        Just index <- readPackageIndex repo
        sort (indexedVersions index "foo")
          `shouldBe` [mkVersion [1, 0], mkVersion [2, 0]]

  describe "the table of an index's entries" $
    it "is built by reading the archive through, saying how far it has got" $
      withIndex releases $ \repo -> do
        let archive = repo </> indexArchiveFile
        (progress, said) <- recording
        built <- indexTable archive progress
        expected <- Index.serialise <$> tableOf releases
        built `shouldBe` expected
        size <- fromIntegral <$> getFileSize archive
        events <- said
        take 1 events `shouldBe` [Left (IndexBytesTabulated, Just size)]
        sum [n | Right (n, _) <- events] `shouldBe` size

-- | Run something on the index of the files given.
withRead :: [(FilePath, Text)] -> (PackageIndex -> Expectation) -> Expectation
withRead files act =
  withIndex files $ \repo ->
    readPackageIndex repo >>= \case
      Nothing -> expectationFailure "the index was not read"
      Just index -> act index

-- | Write beside a repository's index a table of the entries of an index of
-- the files given.
writeTable :: FilePath -> [(FilePath, Text)] -> IO ()
writeTable repo files =
  BS.writeFile (repo </> indexTableFile) . Index.serialise
    =<< tableOf files

-- | Overwrite with zeros the part of a repository's index that the table of
-- the entries of an index of the files given covers.
blanked :: FilePath -> [(FilePath, Text)] -> IO ()
blanked repo files = do
  covered <-
    (* 512) . fromIntegral . Index.indexEndEntryOffset <$> tableOf files
  archive <- BS.readFile path
  BS.writeFile path (BS.replicate covered 0 <> BS.drop covered archive)
  where
    path = repo </> indexArchiveFile

-- | The table of the entries of an index of the files given.
tableOf :: [(FilePath, Text)] -> IO Index.TarIndex
tableOf files =
  either (const (fail "no table of the entries")) pure $
    Index.build (Tar.read (indexArchive files))

-- | Two releases of @foo@, the second revised, one of @bar@, and what the
-- repository says about them.
releases :: [(FilePath, Text)]
releases =
  [ ("foo/1.0/foo.cabal", "name: foo\nversion: 1.0\n"),
    ("foo/1.0/package.json", signed "foo-1.0" "c0ffee"),
    ("foo/2.0/foo.cabal", "name: foo\nversion: 2.0\n"),
    ("bar/1.0/bar.cabal", "name: bar\nversion: 1.0\n"),
    ("foo/2.0/foo.cabal", "name: foo\nversion: 2.0\nx-revision: 1\n"),
    ("foo/preferred-versions", "foo <2.0 || >2.0\n")
  ]

-- | A release of @foo@ uploaded after them.
later :: [(FilePath, Text)]
later = [("foo/3.0/foo.cabal", "name: foo\nversion: 3.0\n")]

-- | What the repository signs for a release's tarball.
signed :: Text -> Text -> Text
signed release hash =
  "{\"signed\":{\"targets\":{\"<repo>/package/"
    <> release
    <> ".tar.gz\":{\"hashes\":{\"sha256\":\""
    <> hash
    <> "\"}}}}}"
