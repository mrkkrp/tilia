{-# LANGUAGE OverloadedStrings #-}

-- | Reading what the compiler says it has.
module Tilia.PackageDbSpec (spec) where

import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
  ( createDirectoryIfMissing,
    getPermissions,
    setOwnerExecutable,
    setPermissions,
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.PackageDb
import Tilia.TestUtils (withEnvironment)
import Tilia.Utils (writeUtf8File)

spec :: Spec
spec = do
  describe "one record of ghc-pkg dump" $ do
    it "reads the directories a package's interfaces are in" $
      dirsOf [("import-dirs", "/opt/ghc/lib/base-4.20.2.0")]
        `shouldBe` Just ["/opt/ghc/lib/base-4.20.2.0"]

    it "puts the package root where the registration left a variable" $
      dirsOf
        [ ("pkgroot", "\"/opt/ghc/lib\""),
          ("import-dirs", "${pkgroot}/../lib/base-4.20.2.0")
        ]
        `shouldBe` Just ["/opt/ghc/lib/../lib/base-4.20.2.0"]

    it "leaves the variable alone when the record does not say" $
      dirsOf [("import-dirs", "${pkgroot}/../lib/base-4.20.2.0")]
        `shouldBe` Just ["${pkgroot}/../lib/base-4.20.2.0"]

    it "reads the package root as ghc-pkg writes it, escapes and all" $
      dirsOf
        [ ("pkgroot", "\"/opt/J\\243zef, \\\"q\\\"/lib\""),
          ("import-dirs", "${pkgroot}/base")
        ]
        `shouldBe` Just ["/opt/Józef, \"q\"/lib/base"]

    it "reads a directory ghc-pkg quotes, as it does one with a space" $
      dirsOf
        [ ("pkgroot", "\"/opt/lib\""),
          ( "import-dirs",
            " \"${pkgroot}/a b\" ${pkgroot}/plain \"${pkgroot}/c,d\" \
            \\"/with space/\\233\""
          )
        ]
        `shouldBe` Just
          [ "/opt/lib/a b",
            "/opt/lib/plain",
            "/opt/lib/c,d",
            "/with space/é"
          ]

    it "roots every directory a package names" $
      dirsOf
        [ ("pkgroot", "/opt/ghc/lib"),
          ("import-dirs", "${pkgroot}/one ${pkgroot}/two")
        ]
        `shouldBe` Just ["/opt/ghc/lib/one", "/opt/ghc/lib/two"]

    it "keeps a module another package holds apart, with its name there" $
      fmap
        (\p -> (ipModules p, ipReexports p))
        ( fromFields . Map.fromList $
            [ ("name", "ghc-prim"),
              ("version", "0.13.1"),
              ( "exposed-modules",
                "GHC.Prim from ghc-internal-9.1401.0:GHC.Internal.Prim,\n\
                \GHC.Types from ghc-internal-9.1401.0:GHC.Internal.Types, GHC.Own"
              )
            ]
        )
        `shouldBe` Just
          ( ["GHC.Own"],
            [ ("GHC.Prim", "GHC.Internal.Prim"),
              ("GHC.Types", "GHC.Internal.Types")
            ]
          )

    it "says nothing of a record that names no package" $
      fromFields (Map.fromList [("import-dirs", "/opt/ghc/lib")])
        `shouldBe` Nothing

  describe "what ghc-pkg dumps" $ do
    it "is read record by record, a field however many lines it takes" $
      withDump $ \_ installed ->
        fmap (\p -> (ipName p, ipModules p)) (installedPackages installed)
          `shouldBe` [ ("foo", ["Foo", "Foo.Bar", "Foo.Baz", "Foo.Internal"]),
                       ("foo", []),
                       ("bar", [])
                     ]

    it "names an internal library after the package it belongs to" $
      withDump $ \_ installed ->
        fmap ipName (installedPackages installed)
          `shouldBe` ["foo", "foo", "bar"]

    it "gives the unit each package is and the units it depends on" $
      withDump $ \_ installed ->
        fmap (\p -> (ipId p, ipDepends p)) (installedPackages installed)
          `shouldBe` [ ("foo-1.0-abc", ["base-4.20.2.0", "text-2.1.4"]),
                       ("foo-1.0-abc-internal", ["foo-1.0-abc"]),
                       ("bar-2.0", [])
                     ]

    it "names the databases it was read from, once each, where they are" $
      withDump $ \dir installed ->
        installedDatabases installed
          `shouldBe` [dir </> "db-one" </> "package.conf.d"]

    it "identifies the compiler by the ghc-pkg it asks" $
      withDump $ \dir _ ->
        compilerIdentity `shouldReturn` T.pack (dir </> "bin" </> "ghc-pkg")

  describe "a compiler with no ghc-pkg to ask" $
    it "has nothing installed, and no identity" $
      withSystemTempDirectory "tilia-no-ghc-pkg" $ \dir ->
        withEnvironment [("PATH", dir)] $ do
          readInstalledPackages `shouldReturn` Installed [] []
          compilerIdentity `shouldReturn` ""

  describe "what this compiler reports" $
    it "leaves no path variable in any import directory" $ do
      installed <- readInstalledPackages
      [ dir
        | p <- installedPackages installed,
          dir <- ipImportDirs p,
          "${" `isInfixOf` dir
        ]
        `shouldBe` []

-- | The import directories one record amounts to, given its fields.
dirsOf :: [(Text, Text)] -> Maybe [FilePath]
dirsOf fields =
  ipImportDirs
    <$> fromFields (Map.fromList (named <> fields))
  where
    named = [("name", "base"), ("version", "4.20.2.0")]

-- | Read what a @ghc-pkg@ on the path dumps: @foo@, its internal library,
-- both in a database that is there, and @bar@, in one that is not.
withDump :: (FilePath -> Installed -> Expectation) -> Expectation
withDump act =
  withSystemTempDirectory "tilia-ghc-pkg" $ \dir -> do
    let bin = dir </> "bin"
        script = bin </> "ghc-pkg"
    createDirectoryIfMissing True bin
    createDirectoryIfMissing True (dir </> "db-one" </> "package.conf.d")
    writeUtf8File (dir </> "dump") (dump dir)
    writeUtf8File script . T.pack $
      "#!/bin/sh\nexec cat '" <> (dir </> "dump") <> "'\n"
    setPermissions script . setOwnerExecutable True =<< getPermissions script
    path <- fromMaybe "" <$> lookupEnv "PATH"
    withEnvironment [("PATH", bin <> ":" <> path)] $
      act dir =<< readInstalledPackages
  where
    dump dir =
      T.unlines
        [ "name: foo",
          "version: 1.0",
          "id: foo-1.0-abc",
          "exposed-modules:",
          "    Foo Foo.Bar,",
          "    Foo.Baz",
          "hidden-modules: Foo.Internal",
          "depends:",
          "    base-4.20.2.0 text-2.1.4",
          "pkgroot: \"" <> T.pack (dir </> "db-one") <> "\"",
          "---",
          "name: z-foo-z-internal",
          "version: 1.0",
          "package-name: foo",
          "id: foo-1.0-abc-internal",
          "depends: foo-1.0-abc",
          "pkgroot: \"" <> T.pack (dir </> "db-one") <> "\"",
          "---",
          "name: bar",
          "version: 2.0",
          "id: bar-2.0",
          "pkgroot: \"" <> T.pack (dir </> "db-two") <> "\""
        ]
