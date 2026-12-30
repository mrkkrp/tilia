{-# LANGUAGE OverloadedStrings #-}

-- | The package cache, where @cabal@ keeps a directory per repository with
-- the repository's index and the tarballs of the releases it downloads.
module Tilia.Cabal.PackageCacheSpec (spec) where

import Control.Exception (bracket)
import Data.Foldable (traverse_)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cabal.PackageCache
import Tilia.Cabal.Project (Project (..), findProject)
import Tilia.TestUtils (withEnvironment)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = do
  layout
  packageCache

-- | Where @cabal@ puts things in its package cache.
layout :: Spec
layout = describe "the layout of the package cache" $
  it "is the one cabal writes" $ do
    repositoryIn "cabal"
      `shouldBe` "cabal" </> "packages" </> "hackage.haskell.org"
    indexArchiveFile `shouldBe` "01-index.tar"
    indexTableFile `shouldBe` "01-index.tar.idx"
    tarballFile "repo" "text-conversions" "0.3.1.1"
      `shouldBe` "repo"
        </> "text-conversions"
        </> "0.3.1.1"
        </> "text-conversions-0.3.1.1.tar.gz"

-- | Where the package cache is looked for.
--
-- @cabal@ answers this differently on each platform and has answered it two
-- ways on this one, so the rule is to look everywhere it could be and take
-- whichever place holds an index. These drive the search by moving the
-- directories it derives from, which on Unix are these two variables.
packageCache :: Spec
packageCache = describe "where the package cache is looked for" $ do
  it "is the one the project's own configuration names" $
    withSystemTempDirectory "tilia-own-cache" $ \dir -> do
      writeUtf8File (dir </> "cabal.project") . T.pack $
        "packages: .\nremote-repo-cache: " <> (dir </> "packages") <> "\n"
      writeUtf8File (dir </> "thing.cabal") $
        "cabal-version: 3.0\nname: thing\nversion: 1.0\n\nlibrary\n"
      withEnvironment [("CABAL_CONFIG", dir </> "absent")] $
        ( hackageRepository . foldMap (foldMap projectConfigFiles)
            =<< findProject dir
        )
          `shouldReturn` (dir </> "packages" </> "hackage.haskell.org")

  it "is the one the user's configuration names, where the project's does not" $
    withSystemTempDirectory "tilia-user-cache" $ \dir -> do
      let config = dir </> "config"
      writeUtf8File config . T.pack $
        "remote-repo-cache: " <> (dir </> "packages") <> "\n"
      withEnvironment [("CABAL_CONFIG", config)] $
        hackageRepository []
          `shouldReturn` (dir </> "packages" </> "hackage.haskell.org")

  it "is the project's rather than the user's, where both name one" $
    withSystemTempDirectory "tilia-both-caches" $ \dir -> do
      let config = dir </> "config"
      writeUtf8File (dir </> "cabal.project") . T.pack $
        "packages: .\nremote-repo-cache: " <> (dir </> "project") <> "\n"
      writeUtf8File (dir </> "thing.cabal") ""
      writeUtf8File config . T.pack $
        "remote-repo-cache: " <> (dir </> "user") <> "\n"
      withEnvironment [("CABAL_CONFIG", config)] $
        ( hackageRepository . foldMap (foldMap projectConfigFiles)
            =<< findProject dir
        )
          `shouldReturn` (dir </> "project" </> "hackage.haskell.org")

  describe "and where it is guessed, where no configuration names it" $ do
    it "is what CABAL_DIR says, above all else" $
      withSystemTempDirectory "tilia-cabal-dir" $ \dir ->
        withEnvironment [("CABAL_DIR", dir)] $
          guessedHackageRepository `shouldReturn` repositoryIn dir

    it "is the XDG cache where the index is there" $
      withLayouts $ \xdg _ -> do
        withIndexIn xdg
        guessedHackageRepository `shouldReturn` xdg

    it "is still the old directory where the index is there instead" $
      withLayouts $ \_ legacy -> do
        withIndexIn legacy
        guessedHackageRepository `shouldReturn` legacy

    it "is the platform's own default where there is no index anywhere" $
      withLayouts $
        \xdg _ -> guessedHackageRepository `shouldReturn` xdg

-- | Run something against a home and an XDG cache directory of its own,
-- handing it both of the places Hackage's repository could then be in.
withLayouts :: (FilePath -> FilePath -> Expectation) -> Expectation
withLayouts act =
  withSystemTempDirectory "tilia-home" $ \home ->
    withSystemTempDirectory "tilia-xdg" $ \cache ->
      withEnvironment [("HOME", home), ("XDG_CACHE_HOME", cache)] $
        bracket
          (lookupEnv "CABAL_DIR" <* unsetEnv "CABAL_DIR")
          (traverse_ (setEnv "CABAL_DIR"))
          ( const
              ( act
                  (repositoryIn (cache </> "cabal"))
                  (repositoryIn (home </> ".cabal"))
              )
          )

-- | Put a Hackage index in a repository.
withIndexIn :: FilePath -> IO ()
withIndexIn repo = do
  createDirectoryIfMissing True repo
  writeUtf8File (repo </> indexArchiveFile) ""
