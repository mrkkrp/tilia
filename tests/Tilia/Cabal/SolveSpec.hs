{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Solving a plan without @cabal@.
module Tilia.Cabal.SolveSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as BL
import Data.Choice (pattern Do, pattern Don't)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.Fields (Field, readFields)
import Distribution.Parsec (Position, simpleParsec)
import Distribution.Types.Flag (mkFlagAssignment, mkFlagName)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath (takeDirectory, takeFileName, (</>))
import Test.Hspec

import Tilia.Cabal.Index (readPackageIndex)
import Tilia.Cabal.Package (parsePackageDescription)
import Tilia.Cabal.PackageCache
  ( hackageRepository,
    indexArchiveFile,
    repositoryIn,
  )
import Tilia.Cabal.Plan
import Tilia.Cabal.Project (Project (..), findProject)
import Tilia.Cabal.Solve
  ( checkoutsIn,
    parsePlan,
    renderPlan,
    solvePlan,
    solvePlanWith,
  )
import Tilia.Cache (openCache)
import Tilia.PackageDb (InstalledPackage (..))
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.TestUtils
  ( indexArchive,
    signed,
    withEnvironment,
    withFiles,
    withIndex,
  )
import Tilia.Utils (readUtf8File, writeUtf8File)

spec :: Spec
spec = do
  solving
  remembering

-- | Solving a plan.
solving :: Spec
solving = describe "a plan solved without cabal" $ do
  it "takes a dependency at its latest release the maintainers prefer" $
    versionsIn [] (depending ["foo"]) `shouldReturn` [("foo", "2.0")]

  it "takes the latest release the bounds written for it admit" $
    versionsIn [] (depending ["foo < 1.5"]) `shouldReturn` [("foo", "1.0")]

  it "takes a release past the upper bounds allow-newer lifts" $
    forM_ ["foo", "all", "*", "project:foo", "project-1.0:foo", "*:^foo"] $
      \lifted ->
        versionsWithin ("allow-newer: " <> lifted) [] (depending ["foo < 1.5"])
          `shouldReturn` [("foo", "2.0")]

  it "keeps the upper bounds allow-newer does not lift" $
    forM_ ["none", "bar", "bar:foo"] $ \lifted ->
      versionsWithin ("allow-newer: " <> lifted) [] (depending ["foo < 1.5"])
        `shouldReturn` [("foo", "1.0")]

  it "takes what a cabal script depends on, as allow-newer lifts it" $ do
    scripted "" ["foo < 1.5"] `shouldReturn` [("foo", "1.0")]
    scripted "allow-newer: all" ["foo < 1.5"] `shouldReturn` [("foo", "2.0")]

  it "takes a release past a dependency's bounds allow-newer lifts" $ do
    versionsIn [] (depending ["corge"])
      `shouldReturn` [("corge", "1.0"), ("foo", "1.0")]
    versionsWithin "allow-newer: corge:foo" [] (depending ["corge"])
      `shouldReturn` [("corge", "1.0"), ("foo", "2.0")]

  it "takes the latest release preferred where the bounds admit none" $
    versionsIn [] (depending ["foo > 7"]) `shouldReturn` [("foo", "2.0")]

  it "takes a release not preferred where the bounds admit no other" $
    versionsIn [] (depending ["foo >= 3"]) `shouldReturn` [("foo", "3.0")]

  it "takes the latest release every range written for it admits" $
    versionsIn
      []
      ( depending ["foo >= 1.5"]
          <> "executable tool\n  main-is: Main.hs\n  build-depends: foo < 2\n"
      )
      `shouldReturn` [("foo", "1.5"), ("bar", "1.0")]

  it "takes what a dependency depends on from the latest revision" $
    versionsIn [] (depending ["foo == 1.5"])
      `shouldReturn` [("foo", "1.5"), ("bar", "1.0")]

  it "takes what a dependency depends on where its flags' defaults take it" $
    versionsIn [] (depending ["bar"])
      >>= (`shouldNotContain` [("baz", "1.0")])

  it "takes what a dependency depends on under the flags set for it"
    $ forM_
      [ "constraints: bar +fancy",
        "constraints: any.bar +fancy",
        "package bar\n  flags: fancy",
        "package bar\n  flags: +fancy"
      ]
    $ \configuration ->
      versionsWithin configuration [] (depending ["bar"])
        `shouldReturn` [("bar", "1.0"), ("baz", "1.0")]

  it "takes what a dependency depends on under the ghc installed" $ do
    versionsIn [unit "ghc" "9.14.1" []] (depending ["grault"])
      `shouldReturn` [("grault", "1.0"), ("baz", "1.0")]
    versionsIn [unit "ghc" "9.8.1" []] (depending ["grault"])
      `shouldReturn` [("grault", "1.0"), ("foo", "2.0")]

  it "takes both branches of a condition no installed ghc settles" $
    versionsIn [] (depending ["grault"])
      `shouldReturn` [("grault", "1.0"), ("baz", "1.0"), ("foo", "2.0")]

  it "does not take a sublibrary of a dependency from the index" $
    versionsIn [] (depending ["bar"])
      >>= (`shouldNotContain` [("bar-internal", "9.9")])

  it "takes a package named like a sublibrary of the project's own" $
    versionsIn [] (naming "project" "baz") `shouldReturn` [("baz", "1.0")]

  it "takes a package named like a sublibrary of a dependency" $
    versionsIn [] (depending ["quux"])
      `shouldReturn` [("quux", "1.0"), ("baz", "1.0")]

  it "takes what every branch of the project's components depends on" $
    versionsIn [] branching `shouldReturn` [("bar", "1.0"), ("foo", "2.0")]

  it "takes what the project's custom setup depends on" $
    versionsIn [] (depending [] <> "custom-setup\n  setup-depends: foo\n")
      `shouldReturn` [("foo", "2.0")]

  it "takes the hash the repository signed the tarball with" $ do
    plan <- solvedPlan [] (depending ["foo < 1.5"])
    fmap ppSource (dependenciesOf plan)
      `shouldBe` [RepoPackage (Just "c0ffee")]

  it "takes an installed package over the index, with what it depends on" $ do
    plan <- solvedPlan [installedFoo, installedQux] (depending ["foo"])
    fmap (\p -> (ppName p, ppVersion p, ppSource p)) (dependenciesOf plan)
      `shouldBe` [("foo", "0.5", PreExisting), ("qux", "1.0", PreExisting)]

  it "takes a release the bounds admit over an installed version" $
    versionsIn [installedFoo, installedQux] (depending ["foo >= 1"])
      `shouldReturn` [("foo", "2.0")]

  it "takes an installed version where the bounds admit none" $
    versionsIn [installedFoo, installedQux] (depending ["foo > 7"])
      `shouldReturn` [("foo", "0.5"), ("qux", "1.0")]

  it "takes a package cabal never builds anew as installed" $
    versionsIn [unit "base" "4.20" []] (depending ["base < 4.18"])
      `shouldReturn` [("base", "4.20")]

  it "takes a package cabal has checked out over the index" $ do
    plan <-
      solved
        ""
        [("checkout", release "foo" "9.0" [])]
        []
        [("project", depending ["foo"])]
    fmap (\p -> (ppName p, ppVersion p, ppSource p)) (dependenciesOf plan)
      `shouldBe` [("foo", "9.0", CheckedOut "checkout")]

  it "takes what a package cabal has checked out depends on" $ do
    plan <-
      solved
        ""
        [("checkout", release "foo" "9.0" ["baz"])]
        []
        [("project", depending ["foo"])]
    fmap (\p -> (ppName p, ppVersion p)) (dependenciesOf plan)
      `shouldBe` [("foo", "9.0"), ("baz", "1.0")]

  it "reads only the checkouts the configuration names" $ do
    fields <-
      configured . T.unlines $
        [ "source-repository-package",
          "  type: git",
          "  location: https://example.com/foo.git",
          "source-repository-package",
          "  type: git",
          "  location: https://example.com/lengthy-package/"
        ]
    withFiles
      [ ("dist-newstyle/src/bar-c0ffee/bar.cabal", release "bar" "1.0" []),
        ("dist-newstyle/src/foo-c0ffee/foo.cabal", release "foo" "1.0" []),
        ( "dist-newstyle/src/lengthy-p_-c0ffee/lengthy-package.cabal",
          release "lengthy-package" "1.0" []
        )
      ]
      (fmap (fmap takeFileName) . checkoutsIn fields)
      `shouldReturn` ["foo.cabal", "lengthy-package.cabal"]

  it "leaves out a package nothing holds" $
    versionsIn [] (depending ["nowhere"]) `shouldReturn` []

  it "takes the project's own packages from where they are" $ do
    plan <- solvedPlan [] (depending [])
    fmap ppSource (bpPackages plan) `shouldBe` [LocalPackage "project"]

  it "takes a dependency the project holds from where it is" $ do
    plan <-
      solved
        ""
        []
        []
        [("project", depending ["foo"]), ("foo", release "foo" "0.1" [])]
    fmap (\p -> (ppName p, ppVersion p, ppSource p)) (bpPackages plan)
      `shouldBe` [ ("project", "1.0", LocalPackage "project"),
                   ("foo", "0.1", LocalPackage "foo")
                 ]

  it "gives the project's packages the flags the configuration sets" $ do
    plan <-
      solved
        "package project\n  flags: -slow fancy\n"
        []
        []
        [("project", depending [])]
    fmap ppFlags (bpPackages plan)
      `shouldBe` [ mkFlagAssignment
                     [(mkFlagName "fancy", True), (mkFlagName "slow", False)]
                 ]

  it "gives the project's packages and checkouts its top-level flags" $ do
    plan <-
      solved
        "flags: -slow fancy\n"
        [("checkout", release "foo" "9.0" [])]
        []
        [("project", depending ["foo"])]
    let flags =
          mkFlagAssignment
            [(mkFlagName "fancy", True), (mkFlagName "slow", False)]
    fmap ppFlags (bpPackages plan) `shouldBe` [flags, flags]

  it "gives a dependency none of the project's top-level flags" $
    versionsWithin "flags: +fancy" [] (depending ["bar"])
      >>= (`shouldNotContain` [("baz", "1.0")])

  it "gives no package the flags of package *, as cabal does" $ do
    plan <-
      solved
        "package *\n  flags: +fancy\n"
        []
        []
        [("project", depending ["bar"])]
    fmap (\p -> (ppName p, ppFlags p)) (bpPackages plan)
      `shouldBe` [("project", mempty), ("bar", mempty)]

  it "names the compiler after the ghc that is installed" $ do
    plan <- solvedPlan [unit "ghc" "9.14.1" []] (depending [])
    bpCompiler plan `shouldBe` "ghc-9.14.1"
  where
    installedFoo = unit "foo" "0.5" ["qux-1.0-id"]
    installedQux = unit "qux" "1.0" []

-- | Remembering a solved plan between runs.
remembering :: Spec
remembering = describe "a plan remembered between runs" $ do
  it "reads back as it was written" $
    parsePlan (renderPlan everyKind) `shouldBe` Just everyKind

  it "is taken again while what it was solved from stays the same" $
    withProject (depending ["foo"]) $ \dir -> do
      solvedIn dir `shouldReturn` [("foo", "2.0")]
      remembered dir (T.replace "package foo 2.0" "package foo 9.9")
      solvedIn dir `shouldReturn` [("foo", "9.9")]

  it "is solved again where what was remembered does not read back" $
    withProject (depending ["foo"]) $ \dir -> do
      solvedIn dir `shouldReturn` [("foo", "2.0")]
      remembered dir (T.replace "package foo 2.0" "package foo")
      solvedIn dir `shouldReturn` [("foo", "2.0")]

  it "is solved again once a .cabal file changes" $
    withProject (depending ["foo"]) $ \dir -> do
      solvedIn dir `shouldReturn` [("foo", "2.0")]
      writeUtf8File (dir </> "project.cabal") (depending ["foo < 1.5"])
      solvedIn dir `shouldReturn` [("foo", "1.0")]

  it "is solved again once the configuration changes" $
    withProject (depending ["foo < 1.5"]) $ \dir -> do
      solvedIn dir `shouldReturn` [("foo", "1.0")]
      writeUtf8File (dir </> "cabal.project") "packages: .\nallow-newer: foo\n"
      solvedIn dir `shouldReturn` [("foo", "2.0")]

  it "is solved again once the index changes" $
    withProject (depending ["foo"]) $ \dir -> do
      solvedIn dir `shouldReturn` [("foo", "2.0")]
      indexed dir (releases <> [("foo/2.5/foo.cabal", release "foo" "2.5" [])])
      solvedIn dir `shouldReturn` [("foo", "2.5")]
  where
    everyKind =
      BuildPlan
        "ghc-9.14.1"
        [ PlanPackage "project" "1.0" (LocalPackage "/a dir/project") flags,
          PlanPackage "foo" "1.0" (RepoPackage (Just "c0ffee")) mempty,
          PlanPackage "bar" "1.0" (RepoPackage Nothing) mempty,
          PlanPackage "base" "4.20" PreExisting mempty,
          PlanPackage "thing" "1.0" (CheckedOut "/b/thing") flags
        ]
    flags =
      mkFlagAssignment [(mkFlagName "fancy", True), (mkFlagName "slow", False)]

-- | Run something on the directory of a project of one package, with an
-- index of 'releases' where @cabal@ keeps it and a cache of its own.
withProject :: Text -> (FilePath -> IO a) -> IO a
withProject own act =
  withFiles [("project/project.cabal", own)] $ \root -> do
    let dir = root </> "project"
    indexed dir releases
    withEnvironment
      [("CABAL_DIR", root </> "cabal"), ("XDG_CACHE_HOME", root </> "cache")]
      (act dir)

-- | Put an index of the files given where 'withProject' keeps it for the
-- project in the directory given.
indexed :: FilePath -> [(FilePath, Text)] -> IO ()
indexed dir files = do
  createDirectoryIfMissing True repo
  BL.writeFile (repo </> indexArchiveFile) (indexArchive files)
  where
    repo = repositoryIn (takeDirectory dir </> "cabal")

-- | Change the plan the cache remembers for the project in the directory
-- given, as 'withProject' keeps it.
remembered :: FilePath -> (Text -> Text) -> IO ()
remembered dir change = do
  [version] <- listDirectory tilia
  let plans = tilia </> version </> "plans"
  [file] <- listDirectory plans
  Just text <- readUtf8File (plans </> file)
  writeUtf8File (plans </> file) (change text)
  where
    tilia = takeDirectory dir </> "cache" </> "tilia"

-- | The name and version of each dependency of the plan solved, through the
-- cache, for the project in the directory given.
solvedIn :: FilePath -> IO [(Text, Text)]
solvedIn dir = do
  Just (Right project) <- findProject dir
  installed <- getInstalledPackages =<< openCache (Do #useCache)
  repo <- hackageRepository (projectConfigFiles project)
  plan <-
    solvePlan
      (Do #useCache)
      (Don't #download)
      installed
      repo
      project
      []
      noProgressReporting
  pure [(ppName p, ppVersion p) | p <- bpPackages plan, ppName p /= "project"]

-- | The plan solved for a project, against the index of 'releases'.
solved ::
  -- | The project's configuration.
  Text ->
  -- | The packages checked out, each with its directory.
  [(FilePath, Text)] ->
  -- | The installed packages.
  [InstalledPackage] ->
  -- | The project's packages, each with its directory.
  [(FilePath, Text)] ->
  IO BuildPlan
solved configuration checkouts installed own =
  withIndex releases $ \repo -> do
    index <- readPackageIndex repo
    fields <- configured configuration
    packages <- traverse (uncurry described) own
    checkedOut <- traverse (uncurry described) checkouts
    solvePlanWith installed index fields packages checkedOut []
  where
    described dir text =
      either (fail . show) (pure . (dir,)) $
        parsePackageDescription (dir <> ".cabal") (T.encodeUtf8 text)

-- | The packages and versions a plan takes for what a project's cabal
-- scripts depend on, against the index of 'releases'.
scripted ::
  -- | The project's configuration.
  Text ->
  -- | What the scripts depend on.
  [Text] ->
  IO [(Text, Text)]
scripted configuration written =
  withIndex releases $ \repo -> do
    index <- readPackageIndex repo
    fields <- configured configuration
    dependencies <-
      maybe (fail "A dependency does not parse") pure $
        traverse (simpleParsec . T.unpack) written
    plan <- solvePlanWith [] index fields [] [] dependencies
    pure [(ppName p, ppVersion p) | p <- bpPackages plan]

-- | The fields of a project's configuration.
configured :: Text -> IO [Field Position]
configured = either (fail . show) pure . readFields . T.encodeUtf8

-- | 'solved' for a project of one package, with no configuration and
-- nothing checked out.
solvedPlan :: [InstalledPackage] -> Text -> IO BuildPlan
solvedPlan installed own = solved "" [] installed [("project", own)]

-- | The name and version of each package other than the project's own of
-- the plan solved with the configuration given.
versionsWithin ::
  -- | The project's configuration.
  Text ->
  -- | The installed packages.
  [InstalledPackage] ->
  -- | The project's package.
  Text ->
  IO [(Text, Text)]
versionsWithin configuration installed own =
  fmap (\p -> (ppName p, ppVersion p)) . dependenciesOf
    <$> solved configuration [] installed [("project", own)]

-- | 'versionsWithin' with no configuration.
versionsIn :: [InstalledPackage] -> Text -> IO [(Text, Text)]
versionsIn = versionsWithin ""

-- | The packages of a plan other than the project's own.
dependenciesOf :: BuildPlan -> [PlanPackage]
dependenciesOf plan =
  [p | p <- bpPackages plan, ppSource p /= LocalPackage "project"]

-- | An installed package depending on the units given.
unit :: Text -> Text -> [Text] -> InstalledPackage
unit name version depends =
  InstalledPackage
    { ipName = name,
      ipVersion = version,
      ipId = name <> "-" <> version <> "-id",
      ipDepends = depends,
      ipModules = [],
      ipReexports = [],
      ipImportDirs = []
    }

-- | A package whose library depends on what is given.
depending :: [Text] -> Text
depending deps =
  T.unlines $
    [ "cabal-version: 2.4",
      "name: project",
      "version: 1.0",
      "library"
    ]
      <> ["  build-depends: " <> T.intercalate ", " deps | not (null deps)]

-- | A package whose library depends on the package its sublibrary is named
-- like.
naming ::
  -- | The package's name.
  Text ->
  -- | Its sublibrary's.
  Text ->
  Text
naming name sublibrary =
  T.unlines
    [ "cabal-version: 3.4",
      "name: " <> name,
      "version: 1.0",
      "library",
      "  build-depends: " <> sublibrary,
      "library " <> sublibrary
    ]

-- | A package depending on @bar@ under a flag that is off and on @foo@ in
-- an executable only built on Windows.
branching :: Text
branching =
  T.unlines
    [ "cabal-version: 2.4",
      "name: project",
      "version: 1.0",
      "flag extra",
      "  default: False",
      "library",
      "  if flag(extra)",
      "    build-depends: bar",
      "executable tool",
      "  main-is: Main.hs",
      "  if os(windows)",
      "    build-depends: foo"
    ]

-- | An index of releases of @foo@, one of them deprecated and one revised to
-- depend on @bar@, of @bar@, whose library depends on its own sublibrary
-- and on @baz@ under a flag that is off, of a package named like that
-- sublibrary, of @quux@, whose sublibrary is named like @baz@, of @corge@,
-- which bounds @foo@ above, of @grault@, which depends on @baz@ or @foo@ by
-- the compiler's version, and of @base@.
releases :: [(FilePath, Text)]
releases =
  [ ("foo/1.0/foo.cabal", release "foo" "1.0" []),
    ("foo/1.0/package.json", signed "foo-1.0" "c0ffee"),
    ("foo/1.5/foo.cabal", release "foo" "1.5" []),
    ("foo/2.0/foo.cabal", release "foo" "2.0" []),
    ("foo/3.0/foo.cabal", release "foo" "3.0" []),
    ("foo/1.5/foo.cabal", release "foo" "1.5" ["bar"]),
    ("foo/preferred-versions", "foo <3.0 || >3.0\n"),
    ( "bar/1.0/bar.cabal",
      T.unlines
        [ "cabal-version: 2.4",
          "name: bar",
          "version: 1.0",
          "flag fancy",
          "  default: False",
          "library",
          "  build-depends: bar-internal",
          "  if flag(fancy)",
          "    build-depends: baz",
          "library bar-internal"
        ]
    ),
    ("bar-internal/9.9/bar-internal.cabal", release "bar-internal" "9.9" []),
    ("baz/1.0/baz.cabal", release "baz" "1.0" []),
    ("quux/1.0/quux.cabal", naming "quux" "baz"),
    ("corge/1.0/corge.cabal", release "corge" "1.0" ["foo < 1.5"]),
    ( "grault/1.0/grault.cabal",
      T.unlines
        [ "cabal-version: 2.4",
          "name: grault",
          "version: 1.0",
          "library",
          "  if impl(ghc >= 9.10)",
          "    build-depends: baz",
          "  else",
          "    build-depends: foo"
        ]
    ),
    ("base/4.17/base.cabal", release "base" "4.17" [])
  ]

-- | A release whose library depends on what is given.
release ::
  -- | Its name.
  Text ->
  -- | Its version.
  Text ->
  -- | What it depends on.
  [Text] ->
  Text
release name version deps =
  T.unlines $
    [ "cabal-version: 2.4",
      "name: " <> name,
      "version: " <> version,
      "library"
    ]
      <> ["  build-depends: " <> T.intercalate ", " deps | not (null deps)]
