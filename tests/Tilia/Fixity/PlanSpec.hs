{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The whole fixity pipeline, run against this project's own dependencies.
--
-- These tests read the real build plan, the real package cache and real
-- Hackage sources. That is the point: every other test in the suite works
-- on constructed inputs, and constructed inputs are exactly what a pipeline
-- that talks to the outside world will not fail on.
--
-- Running the test suite implies the project was built, so the plan and the
-- sources are there. Where they are not, each test fails and says why.
module Tilia.Fixity.PlanSpec (spec) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as BL
import Data.Choice (pattern Do, pattern Don't, pattern Is)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.List qualified
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.PackageDescription (mkFlagAssignment)
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath
  ( dropExtension,
    takeBaseName,
    takeDirectory,
    (</>),
  )
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

import Tilia.Cabal.Fetch (fetchUninstalledWith)
import Tilia.Cabal.Package (newPackageReader)
import Tilia.Cabal.Plan
import Tilia.Cabal.Solve (solvePlan)
import Tilia.Cpp.Macros (Macros (..))
import Tilia.Fixity
import Tilia.Fixity.Cache (PlanToken (..), openCache)
import Tilia.Fixity.HiFile (HiExport (..), HiFile (..), HiName (..))
import Tilia.Fixity.Interface (shownHiFile)
import Tilia.Fixity.PackageDb
  ( Installed (..),
    InstalledPackage (..),
    compilerIdentity,
    readInstalledPackages,
  )
import Tilia.Fixity.Plan
import Tilia.Parser
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.TestUtils
  ( installedPlanned,
    parsed,
    routedResolver,
    unreadOnly,
    withEnvironment,
  )
import Tilia.Utils (inParallel, writeUtf8File)
import Tilia.WithProjectPlan (withProjectPlan)

spec :: Spec
spec = do
  tokens
  plannedMacros
  reexports
  hscModules
  literateModules
  includingModules
  generatedModuleSpec
  askedAtOnce
  givenInterfaces
  shownInterfaces
  readBefore
  namedAlike
  heldByThePlan
  gitDependencies
  packageCache
  fetching
  withProjectPlan withPlan

-- | What a cached failure is filed under.
--
-- A failure to read a module leans on the plan and on the compiler this run
-- can ask, so both have to be in the token. Were the environment left out,
-- a shell that cannot see a package would hand its "could not be read" to
-- one that can.
tokens :: Spec
tokens = describe "the token a plan is cached under" $ do
  it "differs between environments over the same plan" $
    tokenForEnvAndBuildPlan "/one/bin/ghc-pkg" onePackage
      `shouldNotBe` tokenForEnvAndBuildPlan "/another/bin/ghc-pkg" onePackage

  it "differs between plans in the same environment" $
    tokenForEnvAndBuildPlan here onePackage
      `shouldNotBe` tokenForEnvAndBuildPlan here noPackages

  it "is the same twice over for the same plan and environment" $
    tokenForEnvAndBuildPlan here onePackage
      `shouldBe` tokenForEnvAndBuildPlan here onePackage

  it "asks the environment it is actually going to read in" $ do
    asked <- tokenForBuildPlan onePackage
    environment <- compilerIdentity
    asked `shouldBe` tokenForEnvAndBuildPlan environment onePackage
  where
    here = "/somewhere/bin/ghc-pkg"
    noPackages = BuildPlan{bpCompiler = "ghc-9.10.3", bpPackages = []}
    onePackage =
      BuildPlan
        { bpCompiler = "ghc-9.10.3",
          bpPackages =
            [ PlanPackage
                { ppName = "containers",
                  ppVersion = "0.7",
                  ppSource = PreExisting,
                  ppFlags = mempty
                }
            ]
        }

-- | What a plan says about macros.
plannedMacros :: Spec
plannedMacros = describe "the macros a plan settles" $ do
  it "has those of other compilers undefined under a plan for GHC" $
    macroUndefined (macrosOf (planFor "ghc-9.10.3"))
      `shouldBe` Set.fromList ["__MHS__", "__HUGS__"]

  it "has nothing undefined under a plan for another compiler" $
    macroUndefined (macrosOf (planFor "mhs-0.15.4.0")) `shouldBe` Set.empty

  it "holds every package of the plan, as its version macros spell it" $
    macroPlannedPackages (macrosOf twoPackages)
      `shouldBe` Just (Set.fromList ["base", "data_default"])
  where
    planFor compiler = BuildPlan{bpCompiler = compiler, bpPackages = []}
    twoPackages =
      BuildPlan
        { bpCompiler = "ghc-9.10.3",
          bpPackages =
            [ PlanPackage
                { ppName = name,
                  ppVersion = "1.0",
                  ppSource = PreExisting,
                  ppFlags = mempty
                }
            | name <- ["base", "data-default"]
            ]
        }

-- | Chasing an operator a module passes on rather than declares.
--
-- No plan and no network here: the modules a name could have come from
-- answer out of a table written below, which is what makes it possible to
-- ask not merely whether an answer came back but which module it came from.
reexports :: Spec
reexports = describe "an operator a module passes on" $ do
  it "comes from the module the qualifier names" $
    chased
      "module M ((Disp.<+>)) where\nimport Control.Arrow (first)\nimport qualified Text.PrettyPrint as Disp\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "comes from an import that brings it in, not one that hides it" $
    chased
      "module M ((<+>)) where\nimport Control.Arrow hiding ((<+>))\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "comes from an import that brings it in, not one that never names it" $
    chased
      "module M ((<+>)) where\nimport Control.Arrow (first)\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "does not come from a qualified import when it is written plainly" $
    chased
      "module M ((<+>)) where\nimport Control.Arrow\nimport qualified Text.PrettyPrint as Disp\n"
      `shouldReturn` Just (Fixity RightAssoc 5)

  it "is the module's own where the module declares it" $
    chased
      "module M ((<+>)) where\nimport Control.Arrow\ninfixr 3 <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n"
      `shouldReturn` Just (Fixity RightAssoc 3)

  it "comes from the import its qualifier names, though the module declares one too" $
    chased
      "module M ((Disp.<+>)) where\nimport qualified Text.PrettyPrint as Disp\ninfixl 1 <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is the module's own where its qualifier is the module's name" $
    chased
      "module M ((M.<+>)) where\nimport qualified Text.PrettyPrint as Disp\ninfixl 1 <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n"
      `shouldReturn` Just (Fixity LeftAssoc 1)

  it "is not the module's own where the module does not export it" $
    chased
      "module M (parser) where\ninfixr 3 <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\nparser :: Int\nparser = 1 <+> 2\n"
      `shouldReturn` Nothing

  it "is the module's own for a constructor handed on with its type" $ do
    answer <-
      chasedModule "module M (T (..)) where\ndata T = Int :+ Int\ninfixl 6 :+\n"
    Map.lookup (InTerms, OpName ":+") (establishedFixities answer)
      `shouldBe` Just (Fixity LeftAssoc 6)

  it "is not the module's own for a constructor its type is handed on without" $ do
    answer <-
      chasedModule "module M (T) where\ndata T = Int :+ Int\ninfixl 6 :+\n"
    Map.lookup (InTerms, OpName ":+") (establishedFixities answer)
      `shouldBe` Nothing

  it "is not answered at all when the module it came from cannot be read" $
    chased "module M ((<+>)) where\nimport No.Such.Module\n"
      `shouldReturn` Nothing

  it "is not held up by an unread import under another qualifier" $
    chased
      "module M ((Disp.<+>)) where\nimport qualified No.Such.Module as Q\nimport qualified Text.PrettyPrint as Disp\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is not held up by an unread import that is qualified when it is written plainly" $
    chased
      "module M ((<+>)) where\nimport qualified No.Such.Module\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is not held up by an unread import whose list does not name it" $
    chased
      "module M ((<+>)) where\nimport No.Such.Module (first)\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is answered by an import that certainly brings it in, though an unread one could have supplied it" $
    chased
      "module M ((Disp.<+>)) where\nimport qualified No.Such.Module as Disp\nimport qualified Text.PrettyPrint as Disp\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "comes from a T(..) that certainly brings it in, though an unread import could have supplied it" $
    chased
      "module M ((Disp.<+>)) where\nimport qualified No.Such.Module as Disp\nimport qualified Text.PrettyPrint as Disp (Doc (..))\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is still not answered when an unread import could have supplied it and none brings it in for certain" $
    chased
      "module M ((Disp.<+>)) where\nimport qualified No.Such.Module as Disp\nimport qualified Text.PrettyPrint as Disp (Doc)\n"
      `shouldReturn` Nothing

  it "comes from the import that decides its type, though an unread one could have supplied the name" $
    chased
      "module M (Doc (..)) where\nimport No.Such.Module (T (..))\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is still not answered when the import its type comes from does not certainly bring it in" $
    chased
      "module M (Doc (..)) where\nimport No.Such.Module (T (..))\nimport Text.PrettyPrint (Doc)\n"
      `shouldReturn` Nothing

  it "is still not answered when the import its type comes from hides it" $
    chased
      "module M (Doc (..)) where\nimport No.Such.Module (T (..))\nimport Text.PrettyPrint hiding ((<+>))\n"
      `shouldReturn` Nothing

  it "leaves unsettled only what the unread import could have supplied" $ do
    answer <-
      chasedModule
        "module M ((<+>), (<?>)) where\nimport No.Such.Module ((<?>))\nimport Text.PrettyPrint\n"
    unsettledThrough answer (InTerms, OpName "<?>")
      `shouldBe` [["No.Such.Module"]]
    unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` []

  it "leaves the members of a type from an unread module unsettled, but not what it hands on besides" $ do
    answer <-
      chasedModule
        "module M (T (..), (<+>)) where\nimport No.Such.Module\nimport Text.PrettyPrint\n"
    unsettledThrough answer (InTerms, OpName "anything")
      `shouldBe` [["No.Such.Module"]]
    unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` []
    Map.lookup (InTerms, OpName "<+>") (establishedFixities answer)
      `shouldBe` Just (Fixity LeftAssoc 6)

  it "is unsettled where nothing but a splice could have declared it" $ do
    answer <-
      chasedModule
        "{-# LANGUAGE TemplateHaskell #-}\nmodule M ((<+>)) where\n$(pure [])\n"
    unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` [[]]

  it "is unsettled where it may be a member of a type only a splice declares" $ do
    answer <-
      chasedModule
        "{-# LANGUAGE TemplateHaskell #-}\nmodule M (C (..)) where\n$(pure [])\n"
    unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` [[]]

  it "is unsettled where a module with no export list holds a splice" $ do
    answer <-
      chasedModule
        "{-# LANGUAGE TemplateHaskell #-}\nmodule M where\n$(pure [])\n"
    unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` [[]]

  it "leaves no record field of a GADT or a pattern synonym unsettled" $ do
    answer <-
      chasedModule
        "{-# LANGUAGE PatternSynonyms #-}\nmodule M (T (..), size, pattern P, px) where\ndata T where\n  T :: {size :: Int} -> T\npattern P {px} = Just px\n"
    settlesEverything answer `shouldBe` True

  it "comes from a type handed on whole, of which it is a member" $
    chased "module M (Doc (..)) where\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "does not come from a type handed on by an import that hides it" $
    chased
      "module M (Doc (..)) where\nimport Text.PrettyPrint hiding (Doc (..))\nimport Control.Arrow\n"
      `shouldReturn` Nothing

  it "comes from a module handed on whole" $
    chased "module M (module Text.PrettyPrint) where\nimport Text.PrettyPrint\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "does not come from a module handed on whole by an import that hides it" $
    chased
      "module M (module Text.PrettyPrint) where\nimport Text.PrettyPrint hiding ((<+>))\n"
      `shouldReturn` Nothing

  it "does not come from a module handed on whole by an import that never names it" $
    chased
      "module M (module Text.PrettyPrint) where\nimport Text.PrettyPrint (Doc)\n"
      `shouldReturn` Nothing

  it "does not come from a module handed on whole by an import that hides a type it is a member of" $
    chased
      "module M (module Text.PrettyPrint) where\nimport Text.PrettyPrint hiding (Doc (..))\n"
      `shouldReturn` Nothing

  it "does not come from a module handed on whole that is imported qualified" $
    chased "module M (module P) where\nimport qualified Text.PrettyPrint as P\n"
      `shouldReturn` Nothing

  it "comes from a module handed on whole that is imported qualified and also unqualified" $
    chased
      "module M (module P) where\nimport Text.PrettyPrint\nimport qualified Text.PrettyPrint as P\n"
      `shouldReturn` Just (Fixity LeftAssoc 6)

  it "does not come from a module handed on whole that is imported qualified, where the unqualified import hides it" $
    chased
      "module M (module P) where\nimport Text.PrettyPrint hiding ((<+>))\nimport qualified Text.PrettyPrint as P\n"
      `shouldReturn` Nothing

  it "does not come from a module handed on whole whose qualified import never names it" $
    chased
      "module M (module P) where\nimport Text.PrettyPrint\nimport qualified Text.PrettyPrint as P (Doc)\n"
      `shouldReturn` Nothing

  it "comes from the import under the name handed on that brings it in" $
    chased
      "module M (module X) where\nimport Text.PrettyPrint as X hiding ((<+>))\nimport Control.Arrow as X\n"
      `shouldReturn` Just (Fixity RightAssoc 5)

  it "is not taken from a module handed on whole that hides it, further along"
    $ withFakeProject
      [ ("src/Persist.hs", "module Persist ((||.)) where\ninfixl 3 ||.\n(||.) :: Bool -> Bool -> Bool\na ||. b = a || b\n"),
        ("src/Facade.hs", "module Facade (module Persist) where\nimport Persist hiding ((||.))\n"),
        ("src/Internal.hs", "module Internal ((||.)) where\ninfixr 2 ||.\n(||.) :: Bool -> Bool -> Bool\na ||. b = a || b\n"),
        ("src/Top.hs", "module Top ((||.), module Facade) where\nimport Facade\nimport Internal\n")
      ]
    $ \rs -> do
      let orOf m = (Map.lookup (InTerms, OpName "||.") =<<) <$> fixitiesOf rs m
      orOf "Facade" `shouldReturn` Nothing
      orOf "Top" `shouldReturn` Just (Fixity RightAssoc 2)

  it
    "is settled where it is a type an import list names, handed on whole and then by name"
    $ withFakeProject
      [ ("src/List.hs", "{-# LANGUAGE TypeFamilies, TypeOperators #-}\nmodule List (type (.++)) where\ntype family a .++ b\n"),
        ("src/Context.hs", "{-# LANGUAGE TypeFamilies #-}\nmodule Context (module List) where\nimport List (type (.++))\n"),
        ("src/Server.hs", "{-# LANGUAGE TypeFamilies #-}\nmodule Server (type (.++)) where\nimport Context\n")
      ]
    $ \rs -> do
      server <- askModule rs Nothing (Nothing, "Server")
      unsettledThrough server (InTypes, OpName ".++") `shouldBe` []

  it
    "is settled where an import list names it from a module that does not tell it exports it"
    $ withFakeProject
      [ ("src/Cursed.hsc", cursed),
        ("src/Signals.hs", "module Signals (interrupt) where\nimport Cursed (interrupt)\n")
      ]
    $ \rs -> do
      signals <- askModule rs Nothing (Nothing, "Signals")
      settlesEverything signals `shouldBe` True

-- | What a module written for @hsc2hs@ amounts to, by either route to one.
--
-- The fixture is what @hsc2hs@ takes and no compiler does, and it writes a
-- fixity that the answer is expected to ignore: a module nothing can read
-- declares nothing, and an answer arrived at by reading the file would
-- hold the fixity.
hscModules :: Spec
hscModules = describe "a module written for hsc2hs" $ do
  it "declares nothing, where it is one of the project's own" $
    withFakeProject [("src/Cursed.hsc", cursed)] $
      \rs -> do
        askModule rs Nothing (Nothing, "Cursed") `shouldReturn` mempty

  it "declares nothing, where it comes out of a tarball" $
    withFakeArchive [("Cursed.hsc", cursed)] $
      \rs -> fixitiesOf rs "Cursed" `shouldReturn` Just Map.empty

literateModules :: Spec
literateModules = describe "a literate module" $ do
  it "declares what its code does, where it is one of the project's own" $
    withFakeProject [("src/Ops.lhs", literate)] $
      \rs -> fixitiesOf rs "Ops" `shouldReturn` Just plusPlus

  it "declares what its code does, where it comes out of a tarball" $
    withFakeArchive [("Ops.lhs", literate)] $
      \rs -> fixitiesOf rs "Ops" `shouldReturn` Just plusPlus
  where
    literate =
      T.unlines
        [ "Operators.",
          "",
          "> module Ops ((|+|)) where",
          "> infixl 6 |+|",
          "> (|+|) :: Int -> Int -> Int",
          "> (|+|) = (+)"
        ]
    plusPlus = Map.singleton (InTerms, OpName "|+|") (Fixity LeftAssoc 6)

includingModules :: Spec
includingModules = describe "a module that includes a file" $ do
  it "declares what the file does, where it is one of the project's own" $
    withFakeProject [("src/Ops.hs", including), ("src/Body.hs", body)] $
      \rs -> fixitiesOf rs "Ops" `shouldReturn` Just plusPlus

  it "declares what the file does, where it comes out of a tarball" $
    withFakeArchive [("Ops.hs", including), ("Body.hs", body)] $
      \rs -> fixitiesOf rs "Ops" `shouldReturn` Just plusPlus

  it "may declare anything, where it is one of the project's own" $
    withFakeProject [("src/Ops.hs", including)] $
      \rs -> unsettledIn rs "Ops" `shouldReturn` [[]]

  it "may declare anything, where it comes out of a tarball" $
    withFakeArchive [("Ops.hs", including)] $
      \rs -> unsettledIn rs "Ops" `shouldReturn` [[]]

  it "may declare anything, where the file is not Haskell"
    $ withFakeProject
      [ ("src/Ops.hs", "{-# LANGUAGE CPP #-}\n#include \"Body.inc\"\n"),
        ("src/Body.inc", body)
      ]
    $ \rs -> unsettledIn rs "Ops" `shouldReturn` [[]]

  it
    "declares what it shows, where the plan rules out the branch that includes it"
    $ withFakeProject
      [ ( "src/Ops.hs",
          "{-# LANGUAGE CPP #-}\nmodule Ops where\n#if 0\n#include \"Body.h\"\n#endif\n"
        )
      ]
    $ \rs -> unsettledIn rs "Ops" `shouldReturn` []
  where
    including = "{-# LANGUAGE CPP #-}\n#include \"Body.hs\"\n"
    body =
      T.unlines
        [ "module Ops ((|+|)) where",
          "infixr 5 |+|",
          "(|+|) :: Int -> Int -> Int",
          "(|+|) = (+)"
        ]
    plusPlus = Map.singleton (InTerms, OpName "|+|") (Fixity RightAssoc 5)
    unsettledIn rs modName =
      (`unsettledThrough` (InTerms, OpName "|+|"))
        <$> askModule rs Nothing (Nothing, modName)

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
      packageCacheRoot dir `shouldReturn` (dir </> "packages")

  describe "and where it is guessed, where no configuration names it" $ do
    it "is what CABAL_DIR says, above all else" $
      withSystemTempDirectory "tilia-cabal-dir" $ \dir ->
        withEnvironment [("CABAL_DIR", dir)] $
          guessedPackageCacheRoot `shouldReturn` (dir </> "packages")

    it "is the XDG cache where the index is there" $
      withLayouts $ \xdg _ -> do
        withIndexIn xdg
        guessedPackageCacheRoot `shouldReturn` xdg

    it "is still the old directory where the index is there instead" $
      withLayouts $ \_ legacy -> do
        withIndexIn legacy
        guessedPackageCacheRoot `shouldReturn` legacy

    it "is the platform's own default where there is no index anywhere" $
      withLayouts $
        \xdg _ -> guessedPackageCacheRoot `shouldReturn` xdg

-- | Fetching the sources a plan is short of.
fetching :: Spec
fetching = describe "fetching what a plan is short of" $ do
  it "fetches nothing where every dependency is installed" $ do
    installed <- installedPackages <$> readInstalledPackages
    case installed of
      [] -> expectationFailure "nothing installed where this runs"
      p : _ ->
        withFetching $ \fetchedFor ->
          fetchedFor [fromHackage (ipName p) (ipVersion p)] `shouldReturn` []

  it "fetches what is not installed" $
    withFetching $ \fetchedFor ->
      Data.List.sort
        <$> fetchedFor [unavailable, fromHackage "tilia-nowhere-either" "1.0"]
        `shouldReturn` ["tilia-nowhere-either", "tilia-nowhere-installed"]

  it "does not fetch again what fetching did not bring in" $
    withFetching $ \fetchedFor -> do
      fetchedFor [unavailable] `shouldReturn` ["tilia-nowhere-installed"]
      fetchedFor [unavailable] `shouldReturn` []
  where
    unavailable = fromHackage "tilia-nowhere-installed" "1.0"
    fromHackage name version =
      PlanPackage name version (RepoPackage Nothing) mempty

-- | Run something given a way to see which packages fetching what a plan
-- of the packages given is short of asks for, failing to bring them in,
-- with a package cache and a cache of its own.
withFetching :: (([PlanPackage] -> IO [Text]) -> Expectation) -> Expectation
withFetching act =
  withSystemTempDirectory "tilia-fetching" $ \dir ->
    withEnvironment
      [("CABAL_DIR", dir), ("XDG_CACHE_HOME", dir </> "cache")]
      (act (fetchedFor dir))
  where
    fetchedFor dir packages = do
      asked <- newIORef []
      let fetch p _ = False <$ modifyIORef' asked (ppName p :)
      fetchUninstalledWith
        fetch
        (Do #useCache)
        dir
        (BuildPlan "ghc-0.0" packages)
        noProgressReporting
      readIORef asked

-- | Run something against a home and an XDG cache directory of its own,
-- handing it both of the places a cache could then be in.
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
                  (cache </> "cabal" </> "packages")
                  (home </> ".cabal" </> "packages")
              )
          )

-- | Put a Hackage index where a cache directory would have one.
withIndexIn :: FilePath -> IO ()
withIndexIn root = do
  createDirectoryIfMissing True (root </> "hackage.haskell.org")
  writeUtf8File (root </> "hackage.haskell.org" </> "01-index.tar") ""

-- | A dependency that arrived as a @source-repository-package@.
--
-- @cabal@ clones one into the project's own @dist-newstyle@, so the whole
-- question is whether the clone is found. Once it is, it is a directory of
-- sources like any other and nothing below here is new.
gitDependencies :: Spec
gitDependencies = describe "a dependency that arrived as a git checkout" $ do
  it "is taken from where cabal unpacked it" $
    withFakeCheckout [("thing-2a9f", "1.0")] $ \dir ->
      sourcesOf dir
        `shouldReturn` [ CheckedOut
                           (dir </> "dist-newstyle" </> "src" </> "thing-2a9f")
                       ]

  it "is left out where cabal has not unpacked it" $
    withFakeCheckout [] $
      \dir -> sourcesOf dir `shouldReturn` []

  it "passes over a directory holding another package" $
    withFakeCheckout [("other-2a9f", "1.0")] $ \dir ->
      sourcesOf dir `shouldReturn` []

  it "reads a module out of it, fixity and all" $
    withFakeCheckout [("thing-2a9f", "1.0")] $ \dir -> do
      rs <- newResolver =<< solvedFor dir
      fixitiesOf rs "Private.Ops"
        >>= ( `shouldBe`
                Just
                  ( Map.singleton
                      (InTerms, OpName "<+>")
                      (Fixity RightAssoc 3)
                  )
            )

-- | Where the plan solved for a project in the directory given takes its
-- dependency @thing@ from.
sourcesOf :: FilePath -> IO [PackageSource]
sourcesOf dir = do
  plan <- solvedFor dir
  pure [ppSource p | p <- bpPackages plan, ppName p == "thing"]

-- | The plan solved for a project in the directory given.
solvedFor :: FilePath -> IO BuildPlan
solvedFor dir =
  solvePlan
    (Don't #useCache)
    (Don't #download)
    dir
    [dir </> "project.cabal"]
    noProgressReporting

-- | A project whose one dependency is a @source-repository-package@, with
-- the clones given unpacked where @cabal@ unpacks them, and no index to
-- take the dependency from instead.
--
-- Each clone is a directory name and the version its @.cabal@ file claims.
withFakeCheckout :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
withFakeCheckout clones act =
  withSystemTempDirectory "tilia-checkout" $ \dir -> do
    writeUtf8File (dir </> "project.cabal") dependingOnThing
    writeUtf8File (dir </> "cabal.project") . T.unlines $
      [ "packages: .",
        "source-repository-package",
        "  type: git",
        "  location: https://example.com/thing.git"
      ]
    traverse_ (unpack dir) clones
    withEnvironment
      [("XDG_CACHE_HOME", dir </> "cache"), ("CABAL_DIR", dir </> "cabal")]
      (act dir)
  where
    unpack dir (named, version) = do
      let at = dir </> "dist-newstyle" </> "src" </> named
          belongsTo = takeWhile (/= '-') named
      createDirectoryIfMissing True (at </> "src" </> "Private")
      writeUtf8File
        (at </> belongsTo <> ".cabal")
        (describing (T.pack belongsTo) version)
      writeUtf8File (at </> "src" </> "Private" </> "Ops.hs") privateOps
    describing named' version =
      T.unlines
        [ "cabal-version: 2.4",
          "name: " <> named',
          "version: " <> version,
          "library",
          "  exposed-modules: Private.Ops",
          "  hs-source-dirs: src",
          "  default-language: Haskell2010"
        ]

-- | A package depending on @thing@.
dependingOnThing :: Text
dependingOnThing =
  T.unlines
    [ "cabal-version: 2.4",
      "name: project",
      "version: 1.0",
      "library",
      "  build-depends: thing",
      "  default-language: Haskell2010"
    ]

-- | A module of that package, declaring something worth resolving.
privateOps :: Text
privateOps =
  T.unlines
    [ "module Private.Ops ((<+>)) where",
      "infixr 3 <+>",
      "(<+>) :: Int -> Int -> Int",
      "a <+> b = a + b"
    ]

-- | The modules @cabal@ writes, which no package carries a file for.
generatedModuleSpec :: Spec
generatedModuleSpec = describe "a module cabal generates" $ do
  it "declares nothing, rather than being one we could not read" $
    withFakeProject [("src/M.hs", "module M where\nimport Paths_fake\n")] $
      \rs -> fixitiesOf rs "Paths_fake" `shouldReturn` Just Map.empty

  it "answers for the newer one cabal writes beside it" $
    withFakeProject [("src/M.hs", "module M where\n")] $
      \rs -> fixitiesOf rs "PackageInfo_fake" `shouldReturn` Just Map.empty

  it "says nothing about a package the plan does not hold" $
    withFakeProject [("src/M.hs", "module M where\n")] $
      \rs -> fixitiesOf rs "Paths_not_a_package" `shouldReturn` Nothing

  it "lets a module that imports one be read"
    $ withFakeProject
      [ ( "src/Facade.hs",
          "module Facade ((<+>)) where\nimport Paths_fake\nimport Inner\n"
        ),
        ("src/Inner.hs", "module Inner ((<+>)) where\ninfixr 5 <+>\na <+> b = a\n")
      ]
    $ \rs ->
      fixitiesOf rs "Facade"
        >>= ( `shouldBe`
                Just
                  (Map.singleton (InTerms, OpName "<+>") (Fixity RightAssoc 5))
            )

  it "reads one somebody wrote by hand rather than assuming"
    $ withFakeProject
      [ ( "src/Paths_fake.hs",
          "module Paths_fake ((<+>)) where\ninfixr 5 <+>\na <+> b = a\n"
        )
      ]
    $ \rs ->
      fixitiesOf rs "Paths_fake"
        >>= ( `shouldBe`
                Just
                  (Map.singleton (InTerms, OpName "<+>") (Fixity RightAssoc 5))
            )

-- | Modules asked about from several threads at once.
askedAtOnce :: Spec
askedAtOnce = describe "modules asked about from several threads at once" $
  it "answers for every module of a ring that hands itself on" $
    withFakePlan [("src/" <> T.unpack (ringModule i) <> ".hs", ringSource i) | i <- [0 .. ringSize - 1]] $ \plan ->
      forM_ [1 :: Int .. 50] $ \_ -> do
        resolver <- routedResolver [FromInterface] plan
        answers <-
          timeout 30000000 $
            inParallel (fixitiesOf resolver . ringModule) [0 .. ringSize - 1]
        case answers of
          Nothing -> expectationFailure "the threads waited for one another"
          Just found ->
            forM_ (zip [0 ..] found) $ \(i, fixities) ->
              (Map.lookup (InTerms, ringOperator i) =<< fixities)
                `shouldBe` Just (Fixity RightAssoc (i `mod` 10))

-- | A resolver over interfaces handed to it, as an editor that has compiled
-- the project holds them.
givenInterfaces :: Spec
givenInterfaces = describe "a resolver over the interfaces it is given" $ do
  it "reads a module's own fixities" $ do
    resolver <- newResolverFrom given
    fixitiesOf resolver "Ops" `shouldReturn` Just plus

  it "reads a fixity a module passes on where it is declared" $ do
    resolver <- newResolverFrom given
    fixitiesOf resolver "Facade" `shouldReturn` Just plus

  it "says nothing about a module it is not given" $ do
    resolver <- newResolverFrom given
    fixitiesOf resolver "Nowhere" `shouldReturn` Nothing

  it "says nothing about a module given an interface of another" $ do
    resolver <- newResolverFrom (\_ -> given "Ops")
    fixitiesOf resolver "Facade" `shouldReturn` Nothing

  it "gives no fixity of a class to a module passing on its methods" $ do
    resolver <- newResolverFrom given
    fixitiesOf resolver "Methods" `shouldReturn` Just Map.empty

  it "copies a fixity passed on in the namespace it is passed on in" $ do
    resolver <- newResolverFrom given
    fixitiesOf resolver "Terms"
      `shouldReturn` Just
        (Map.singleton (InTerms, OpName "+++") (Fixity RightAssoc 5))
  where
    plus = Map.singleton (InTerms, OpName "<+>") (Fixity RightAssoc 5)
    given m = pure (Map.lookup m interfaces)
    interfaces =
      Map.fromList
        [ ( "Ops",
            HiFile
              { hiModule = "Ops",
                hiExports = [Avail (HiName "Ops" InTerms (OpName "<+>"))],
                hiFixities = [(InTerms, OpName "<+>", Fixity RightAssoc 5)]
              }
          ),
          ( "Facade",
            HiFile
              { hiModule = "Facade",
                hiExports = [Avail (HiName "Ops" InTerms (OpName "<+>"))],
                hiFixities = []
              }
          ),
          ( "Classes",
            HiFile
              { hiModule = "Classes",
                hiExports =
                  [ AvailTC
                      (inClasses InTypes ":<:")
                      [inClasses InTypes ":<:", inClasses InTerms "inj"]
                  ],
                hiFixities = [(InTypes, OpName ":<:", Fixity RightAssoc 4)]
              }
          ),
          ( "Methods",
            HiFile
              { hiModule = "Methods",
                hiExports =
                  [AvailTC (inClasses InTypes ":<:") [inClasses InTerms "inj"]],
                hiFixities = []
              }
          ),
          ( "Both",
            HiFile
              { hiModule = "Both",
                hiExports =
                  [ Avail (inBoth InTerms "+++"),
                    AvailTC (inBoth InTypes "+++") [inBoth InTypes "+++"]
                  ],
                hiFixities =
                  [ (InTerms, OpName "+++", Fixity RightAssoc 5),
                    (InTypes, OpName "+++", Fixity LeftAssoc 6)
                  ]
              }
          ),
          ( "Terms",
            HiFile
              { hiModule = "Terms",
                hiExports = [Avail (inBoth InTerms "+++")],
                hiFixities = []
              }
          )
        ]
    inClasses namespace = HiName "Classes" namespace . OpName
    inBoth namespace = HiName "Both" namespace . OpName

-- | A resolver over interfaces read off what @ghc --show-iface@ printed
-- under GHC 9.6, as every interface of GHC 9.8 and older is read.
shownInterfaces :: Spec
shownInterfaces = describe "a resolver over interfaces ghc --show-iface printed" $ do
  it "settles an operator handed on through an import that hides another" $ do
    resolver <- newResolverFrom (pure . shown)
    answer <-
      withReexports
        (askModule resolver Nothing)
        "M"
        ( summarize
            (Is #implicitPrelude)
            ( pmModule
                ( parsed
                    "module M ((<|>)) where\nimport Control.Applicative hiding (asum)\n"
                )
            )
        )
    unsettledThrough answer (InTerms, OpName "<|>") `shouldBe` []
    Map.lookup (InTerms, OpName "<|>") (establishedFixities answer)
      `shouldBe` Just (Fixity LeftAssoc 3)

  it "decides an operator of the Prelude over an import it cannot read" $ do
    resolver <- newResolverFrom (pure . shown)
    let m =
          parsed "module M where\nimport Unread\nx = mempty `mappend` mempty\n"
    scope <- scopeFor resolver Nothing (Is #implicitPrelude) (pure (pmModule m))
    lookupFixity scope InTerms Nothing (OpName "mappend")
      `shouldBe` Resolved defaultFixity ReportDefault
  where
    shown m = shownHiFile =<< Map.lookup m printed
    printed =
      Map.fromList
        [ ( "Control.Applicative",
            "interface Control.Applicative [family instance module] 9067\n\
            \exports:\n\
            \  Control.Applicative.optional{v r1}\n\
            \  Data.Foldable.asum{v r2}\n\
            \  GHC.Base.Alternative{tc rj}{GHC.Base.<|>{v rk} GHC.Base.empty{v rl} GHC.Base.many{v rm} GHC.Base.some{v rn}}\n"
          ),
          ( "GHC.Base",
            "interface GHC.Base [orphan module] 9067\n\
            \exports:\n\
            \  GHC.Base.Alternative{tc r1B}{GHC.Base.<|>{v r1C} GHC.Base.empty{v r1D} GHC.Base.many{v r1E} GHC.Base.some{v r1F}}\n\
            \  GHC.Base.Monoid{tc 2M}{GHC.Base.mappend{v 08Y} GHC.Base.mconcat{v 08Z} GHC.Base.mempty{v 08X}}\n\
            \fixities infixl 3 <|>{v}\n"
          ),
          ( "Prelude",
            "interface Prelude 9067\n\
            \exports:\n\
            \  GHC.Base.Monoid{tc 2M}{GHC.Base.mappend{v 08Y} GHC.Base.mconcat{v 08Z} GHC.Base.mempty{v 08X}}\n"
          )
        ]

-- | A module of the project's own, which an earlier run has read.
readBefore :: Spec
readBefore = describe "a module of the project's own, read by an earlier run" $ do
  it "is answered for as before while its text stays the same" $
    withFakePlan [("src/Ops.hs", declaring "infixl 6")] $ \plan -> do
      _ <- newResolver plan >>= (`fixitiesOf` "Ops")
      newResolver plan
        >>= (`fixitiesOf` "Ops")
        >>= ( `shouldBe`
                Just
                  (Map.singleton (InTerms, OpName "<+>") (Fixity LeftAssoc 6))
            )

  it "is read again once its text has changed" $
    withFakePlan [("src/Ops.hs", declaring "infixl 6")] $ \plan -> do
      _ <- newResolver plan >>= (`fixitiesOf` "Ops")
      for_ (localDirsOf plan) $ \dir ->
        writeUtf8File (dir </> "src" </> "Ops.hs") (declaring "infixr 2")
      newResolver plan
        >>= (`fixitiesOf` "Ops")
        >>= ( `shouldBe`
                Just
                  (Map.singleton (InTerms, OpName "<+>") (Fixity RightAssoc 2))
            )
  where
    declaring fixity =
      T.unlines
        [ "module Ops ((<+>)) where",
          fixity <> " <+>",
          "(<+>) :: Int -> Int -> Int",
          "a <+> b = a + b"
        ]
    localDirsOf plan =
      [dir | LocalPackage dir <- fmap ppSource (bpPackages plan)]

-- | A module another component of the package names alike, as GHC finds it
-- for each of them.
namedAlike :: Spec
namedAlike = describe "a module another component names alike" $ do
  it "is the one of the component importing it" $
    withFakePlan components $ \plan -> do
      fixityFrom plan ("tests" </> "Main.hs") "Utils" "<+>"
        `shouldReturn` Just (Fixity RightAssoc 5)
      fixityFrom plan "Lib.hs" "Utils" "<+>"
        `shouldReturn` Just (Fixity LeftAssoc 6)

  it "is a dependency's for a component that does not hold it" $
    withFakePlan components $ \plan ->
      fixityFrom plan "Lib.hs" "Data.Function" "&"
        `shouldReturn` Just (Fixity LeftAssoc 1)

  it "is the one of a component sharing the importer's directory" $
    withFakePlan components $ \plan ->
      fixityFrom plan ("app" </> "Other.hs") "Data.Function" "&"
        `shouldReturn` Just (Fixity RightAssoc 0)

  it "is the named package's, where the project holds one of its name" $
    withFakePlan wrapping $ \plan ->
      fixityFrom plan "Lib.hs" "Data.Function" "&"
        `shouldReturn` Just (Fixity LeftAssoc 1)

  it "is the one a name the component's mixins give stands for" $
    withFakePlan renaming $ \plan ->
      fixityFrom plan "Lib.hs" "Fn" "&"
        `shouldReturn` Just (Fixity LeftAssoc 1)

  it "is the project's own, where the mixins give its module a name" $
    withFakePlan renamingOwn $ \plan -> do
      fixityFrom plan "Lib.hs" "Prelude" "&"
        `shouldReturn` Just (Fixity RightAssoc 0)
      fixityFrom plan ("tests" </> "Main.hs") "Fn" "&"
        `shouldReturn` Just (Fixity RightAssoc 0)

  it "is not one only a branch the build leaves out declares" $
    withFakePlan branched $ \plan ->
      fixityFrom plan "Lib.hs" "Data.Function" "&"
        `shouldReturn` Just (Fixity LeftAssoc 1)

  it "is one a branch the build leaves out declares, for a file of it" $
    withFakePlan branched $ \plan ->
      fixityFrom plan ("old" </> "Compat.hs") "Data.Function" "&"
        `shouldReturn` Just (Fixity RightAssoc 0)
  where
    fixityFrom plan file modName op = do
      rs <- newResolver plan
      importer <-
        traverse
          canonicalizePath
          [dir </> file | LocalPackage dir <- fmap ppSource (bpPackages plan)]
      Map.lookup (InTerms, OpName op) . establishedFixities
        <$> askModule rs (listToMaybe importer) (Nothing, modName)
    components =
      [ ( "fake.cabal",
          T.unlines
            [ "cabal-version: 2.4",
              "name: fake",
              "version: 0.1.0.0",
              "library",
              "  exposed-modules: Lib, Utils",
              "  default-language: Haskell2010",
              "test-suite tests",
              "  type: exitcode-stdio-1.0",
              "  main-is: Main.hs",
              "  other-modules: Utils",
              "  hs-source-dirs: tests",
              "  default-language: Haskell2010",
              "executable other",
              "  main-is: Other.hs",
              "  hs-source-dirs: app",
              "  default-language: Haskell2010",
              "executable app",
              "  main-is: Main.hs",
              "  other-modules: Data.Function",
              "  hs-source-dirs: app",
              "  default-language: Haskell2010"
            ]
        ),
        ("Lib.hs", "module Lib () where\nimport Utils ()\n"),
        ("Utils.hs", utils "infixl 6"),
        ("tests/Main.hs", "module Main (main) where\nimport Utils ()\n"),
        ("tests/Utils.hs", utils "infixr 5"),
        ( "app/Data/Function.hs",
          "module Data.Function ((&)) where\ninfixr 0 &\n\
          \(&) :: a -> (a -> b) -> b\nx & f = f x\n"
        )
      ]
    wrapping =
      [ ( "fake.cabal",
          T.unlines
            [ "cabal-version: 2.4",
              "name: fake",
              "version: 0.1.0.0",
              "library",
              "  exposed-modules: Lib, Data.Function",
              "  default-language: Haskell2010"
            ]
        ),
        ("Lib.hs", "module Lib () where\nimport Data.Function ()\n"),
        ( "Data/Function.hs",
          "{-# LANGUAGE PackageImports #-}\n\
          \module Data.Function (module F) where\n\
          \import \"base\" Data.Function as F\n"
        )
      ]
    renaming =
      [ ( "fake.cabal",
          T.unlines
            [ "cabal-version: 2.4",
              "name: fake",
              "version: 0.1.0.0",
              "library",
              "  exposed-modules: Lib",
              "  build-depends: base",
              "  mixins: base (Data.Function as Fn), base",
              "  default-language: Haskell2010"
            ]
        ),
        ("Lib.hs", "module Lib () where\nimport Fn ()\n")
      ]
    renamingOwn =
      [ ( "fake.cabal",
          T.unlines
            [ "cabal-version: 3.4",
              "name: fake",
              "version: 0.1.0.0",
              "library pre",
              "  exposed-modules: Pre",
              "  hs-source-dirs: pre",
              "  default-language: Haskell2010",
              "library",
              "  exposed-modules: Lib",
              "  build-depends: base, fake:pre",
              "  mixins: base hiding (Prelude), fake:pre (Pre as Prelude)",
              "  default-language: Haskell2010",
              "test-suite tests",
              "  type: exitcode-stdio-1.0",
              "  main-is: Main.hs",
              "  build-depends: base, fake",
              "  mixins: base, fake (Lib as Fn)",
              "  hs-source-dirs: tests",
              "  default-language: Haskell2010"
            ]
        ),
        ("Lib.hs", "module Lib ((&)) where\nimport Prelude ((&))\n"),
        ( "pre/Pre.hs",
          "module Pre ((&)) where\ninfixr 0 &\n\
          \(&) :: a -> (a -> b) -> b\nx & f = f x\n"
        ),
        ("tests/Main.hs", "module Main (main) where\nimport Fn ()\n")
      ]
    branched =
      [ ( "fake.cabal",
          T.unlines
            [ "cabal-version: 2.4",
              "name: fake",
              "version: 0.1.0.0",
              "flag old",
              "  default: False",
              "  manual: True",
              "library",
              "  exposed-modules: Lib",
              "  default-language: Haskell2010",
              "  if flag(old)",
              "    hs-source-dirs: old",
              "    other-modules: Compat, Data.Function"
            ]
        ),
        ("Lib.hs", "module Lib () where\nimport Data.Function ()\n"),
        ("old/Compat.hs", "module Compat () where\nimport Data.Function ()\n"),
        ( "old/Data/Function.hs",
          "module Data.Function ((&)) where\ninfixr 0 &\n\
          \(&) :: a -> (a -> b) -> b\nx & f = f x\n"
        )
      ]
    utils fixity =
      T.unlines
        [ "module Utils ((<+>)) where",
          fixity <> " <+>",
          "(<+>) :: Int -> Int -> Int",
          "a <+> b = a + b"
        ]

-- | Modules an import finds among the packages of the plan.
heldByThePlan :: Spec
heldByThePlan = describe "a module of a package of the plan" $ do
  it "is base's Prelude for a dependency, where the project has its own"
    $ withPackages
      [ ("fake.cabal", library "fake" "0.1.0.0" ["M"] ["Prelude"]),
        ("M.hs", "module M where\nimport Dep ((<$>))\n"),
        ( "Prelude.hs",
          "{-# LANGUAGE PackageImports #-}\n\
          \module Prelude (module P) where\n\
          \import \"base\" Prelude as P hiding ((<$>))\n"
        )
      ]
      [ ( "dep",
          "1.0",
          [ ("dep.cabal", library "dep" "1.0" ["Dep"] []),
            ("Dep.hs", "module Dep ((<$>)) where\n")
          ]
        )
      ]
    $ \rs project ->
      fixityIn rs (project </> "M.hs") "Dep" "<$>"
        `shouldReturn` Just (Fixity LeftAssoc 4)

  it "is the project's own, for a dependency's import no other package holds"
    $ withPackages
      [ ("fake.cabal", library "fake" "0.1.0.0" ["M", "Ops"] []),
        ("M.hs", "module M where\nimport Dep ((<+>))\n"),
        ( "Ops.hs",
          "module Ops ((<+>)) where\ninfixl 3 <+>\n\
          \(<+>) :: Int -> Int -> Int\na <+> _ = a\n"
        )
      ]
      [ ( "dep",
          "1.0",
          [ ("dep.cabal", library "dep" "1.0" ["Dep"] []),
            ("Dep.hs", "module Dep ((<+>)) where\nimport Ops\n")
          ]
        )
      ]
    $ \rs project ->
      fixityIn rs (project </> "M.hs") "Dep" "<+>"
        `shouldReturn` Just (Fixity LeftAssoc 3)

  it "is the plan's package, for a dependency's import the project holds too"
    $ withPackages
      [ ("fake.cabal", library "fake" "0.1.0.0" ["M", "Ops"] []),
        ("M.hs", "module M where\nimport Dep ((<+>))\n"),
        ( "Ops.hs",
          "module Ops ((<+>)) where\ninfixl 3 <+>\n\
          \(<+>) :: Int -> Int -> Int\na <+> _ = a\n"
        )
      ]
      [ ( "dep",
          "1.0",
          [ ("dep.cabal", library "dep" "1.0" ["Dep"] []),
            ("Dep.hs", "module Dep ((<+>)) where\nimport Ops\n")
          ]
        ),
        ( "ops",
          "1.0",
          [ ("ops.cabal", library "ops" "1.0" ["Ops"] []),
            ( "Ops.hs",
              "module Ops ((<+>)) where\ninfixr 7 <+>\n\
              \(<+>) :: Int -> Int -> Int\na <+> _ = a\n"
            )
          ]
        )
      ]
    $ \rs project ->
      fixityIn rs (project </> "M.hs") "Dep" "<+>"
        `shouldReturn` Just (Fixity RightAssoc 7)

  it
    "is the project's own, where a package reaches another through a dependency"
    $ withProject
      [ ( "ops",
          "ops",
          "1.0",
          [ ("ops.cabal", library "ops" "1.0" ["Ops"] []),
            ( "Ops.hs",
              "module Ops ((<+>)) where\ninfixl 3 <+>\n\
              \(<+>) :: Int -> Int -> Int\na <+> _ = a\n"
            )
          ]
        ),
        ( "ops-tests",
          "ops-tests",
          "1.0",
          [ ("ops-tests.cabal", suite "ops-tests" "1.0"),
            ("tests/Main.hs", "module Main (main) where\nimport Dep ((<+>))\n")
          ]
        )
      ]
      [ ( "dep",
          "1.0",
          [ ("dep.cabal", library "dep" "1.0" ["Dep"] []),
            ("Dep.hs", "module Dep ((<+>)) where\nimport Ops\n")
          ]
        )
      ]
    $ \rs project ->
      fixityIn
        rs
        (project </> "ops-tests" </> "tests" </> "Main.hs")
        "Dep"
        "<+>"
        `shouldReturn` Just (Fixity LeftAssoc 3)

  it "is the plan's version of a package, where another is installed"
    $ withPackages
      [ ("fake.cabal", library "fake" "0.1.0.0" ["M"] []),
        ("M.hs", "module M where\nimport Data.Map ((!))\n")
      ]
      [ ( "containers",
          "1.0",
          [ ("containers.cabal", library "containers" "1.0" ["Data.Map"] []),
            ( "Data/Map.hs",
              "module Data.Map ((!)) where\ninfixr 0 !\n\
              \(!) :: Int -> Int -> Int\na ! _ = a\n"
            )
          ]
        )
      ]
    $ \rs project ->
      fixityIn rs (project </> "M.hs") "Data.Map" "!"
        `shouldReturn` Just (Fixity RightAssoc 0)

  it "is not one of a package the plan does not have" $ do
    installed <- installedPackages <$> readInstalledPackages
    withSystemTempDirectory "tilia-decoy" $ \dir -> do
      let decoy =
            InstalledPackage
              { ipName = "decoy",
                ipVersion = "1.0",
                ipId = "decoy-1.0",
                ipDepends = [],
                ipModules = ["Data.Function"],
                ipReexports = [],
                ipImportDirs = [dir]
              }
          plan =
            BuildPlan
              { bpCompiler = "ghc-0.0",
                bpPackages =
                  [ PlanPackage (ipName i) (ipVersion i) PreExisting mempty
                  | i <- installed
                  ]
              }
      packageReader <- newPackageReader Nothing Map.empty []
      cache <- openCache (Don't #useCache) (PlanToken "")
      rs <-
        newResolverWith
          [FromInterface]
          cache
          (decoy : installed)
          []
          packageReader
          plan
      Map.lookup (InTerms, OpName "&") . establishedFixities
        <$> askModule rs Nothing (Nothing, "Data.Function")
        `shouldReturn` Just (Fixity LeftAssoc 1)
  where
    fixityIn rs file modName op =
      Map.lookup (InTerms, OpName op) . establishedFixities
        <$> askModule rs (Just file) (Nothing, modName)
    library name version exposed hidden =
      T.unlines $
        [ "cabal-version: 2.4",
          "name: " <> name,
          "version: " <> version,
          "library",
          "  exposed-modules: " <> T.intercalate ", " exposed,
          "  default-language: Haskell2010"
        ]
          <> [ "  other-modules: " <> T.intercalate ", " hidden
             | not (null hidden)
             ]
    suite name version =
      T.unlines
        [ "cabal-version: 2.4",
          "name: " <> name,
          "version: " <> version,
          "test-suite tests",
          "  type: exitcode-stdio-1.0",
          "  main-is: Main.hs",
          "  hs-source-dirs: tests",
          "  default-language: Haskell2010"
        ]

-- | A project of one package, @fake@, whose files are given, and of
-- packages from Hackage, each with its tarball where @cabal@ would have put
-- it, with a plan of them and of every other package the compiler can see.
withPackages ::
  -- | The files of @fake@, by their paths in it.
  [(FilePath, Text)] ->
  -- | The packages from Hackage, each by its name and version, with its
  -- files.
  [(Text, Text, [(FilePath, Text)])] ->
  -- | Given a resolver for the plan and the project's directory.
  (Resolver -> FilePath -> IO a) ->
  IO a
withPackages files = withProject [(".", "fake", "0.1.0.0", files)]

-- | 'withPackages' for a project of the packages given, each in its own
-- directory, which its @cabal.project@ lists.
withProject ::
  -- | The project's packages, each by its directory, name and version,
  -- with its files.
  [(FilePath, Text, Text, [(FilePath, Text)])] ->
  -- | The packages from Hackage, each by its name and version, with its
  -- files.
  [(Text, Text, [(FilePath, Text)])] ->
  -- | Given a resolver for the plan and the project's directory.
  (Resolver -> FilePath -> IO a) ->
  IO a
withProject own fetched act =
  withSystemTempDirectory "tilia-packages" $ \dir -> do
    root <- canonicalizePath dir
    let project = root </> "project"
    for_ own $ \(sub, _, _, files) ->
      for_ files $ \(path, text) -> do
        let file = project </> sub </> path
        createDirectoryIfMissing True (takeDirectory file)
        writeUtf8File file text
    writeUtf8File (project </> "cabal.project") $
      "packages: " <> T.unwords [T.pack sub | (sub, _, _, _) <- own] <> "\n"
    placed <-
      traverse
        ( \(sub, name, version, _) ->
            (name,version,) <$> canonicalizePath (project </> sub)
        )
        own
    for_ fetched $ \(name, version, inside) -> do
      let held = T.unpack (name <> "-" <> version)
          tarball =
            root
              </> "packages"
              </> "hackage.haskell.org"
              </> T.unpack name
              </> T.unpack version
              </> held
                <> ".tar.gz"
      createDirectoryIfMissing True (takeDirectory tarball)
      writeTarball tarball [(held </> path, text) | (path, text) <- inside]
    installed <- installedPlanned [name | (name, _, _) <- fetched]
    let plan =
          BuildPlan "ghc-0.0" $
            [ PlanPackage name version (LocalPackage path) mempty
            | (name, version, path) <- placed
            ]
              <> [ PlanPackage name version (RepoPackage Nothing) mempty
                 | (name, version, _) <- fetched
                 ]
              <> installed
    withEnvironment
      [("CABAL_DIR", root), ("XDG_CACHE_HOME", root </> "cache")]
      (newResolver plan >>= (`act` project))

-- | How many modules the ring has.
ringSize :: Int
ringSize = 8

-- | The name of a module of the ring.
ringModule :: Int -> Text
ringModule i = "Ring" <> T.pack (show i)

-- | The operator a module of the ring declares.
ringOperator :: Int -> OpName
ringOperator i = OpName ("%" <> T.replicate (i + 1) "|")

-- | A module of the ring, which declares an operator and hands on the next
-- module, the last handing on the first.
ringSource :: Int -> Text
ringSource i =
  T.unlines
    [ "module " <> ringModule i <> " ((" <> op <> "), module " <> next <> ") where",
      "import " <> next,
      "infixr " <> T.pack (show (i `mod` 10)) <> " " <> op,
      "(" <> op <> ") :: Int -> Int -> Int",
      "a " <> op <> " _ = a"
    ]
  where
    OpName op = ringOperator i
    next = ringModule ((i + 1) `mod` ringSize)

-- | What a module exports, where reading it settles every name.
fixitiesOf :: Resolver -> Text -> IO (Maybe Fixities)
fixitiesOf resolver modName =
  settled <$> askModule resolver Nothing (Nothing, modName)
  where
    settled established
      | settlesEverything established = Just (establishedFixities established)
      | otherwise = Nothing

-- | The members of each of a module's names, whatever their namespaces.
membersIn :: Resolver -> Text -> IO (Map.Map OpName (Set.Set OpName))
membersIn resolver modName =
  Map.map (Set.map snd) . establishedMembers
    <$> askModule resolver Nothing (Nothing, modName)

-- | Every name a module certainly brings in.
certainNamesOf :: Resolver -> Text -> IO (Set.Set (Namespace, OpName))
certainNamesOf resolver modName =
  certainNames . establishedCertain
    <$> askModule resolver Nothing (Nothing, modName)

-- | A module of the kind @hsc2hs@ takes, declaring an operator nothing can
-- get at.
cursed :: Text
cursed =
  T.unlines
    [ "#include <signal.h>",
      "module Cursed (interrupt, (<+>)) where",
      "infixr 5 <+>",
      "(<+>) :: Int -> Int -> Int",
      "a <+> b = a + b",
      "interrupt :: Int",
      "interrupt = #const SIGINT"
    ]

-- | What the chase makes of one module's @<+>@, against a world of modules
-- that disagree about it, where it settles it.
chased :: Text -> IO (Maybe Fixity)
chased source = do
  answer <- chasedModule source
  pure $
    if null (unsettledThrough answer plus)
      then Map.lookup plus (establishedFixities answer)
      else Nothing
  where
    plus = (InTerms, OpName "<+>")

-- | What the chase makes of one module against that world.
chasedModule :: Text -> IO Established
chasedModule source =
  withReexports
    reach
    "M"
    (summarize (Is #implicitPrelude) (pmModule (parsed source)))
  where
    reach (_, m) =
      pure $ case m of
        "Control.Arrow" -> bringing (Fixity RightAssoc 5)
        "Text.PrettyPrint" ->
          (bringing (Fixity LeftAssoc 6))
            { establishedCertain =
                Certain
                  (Set.fromList [plus, doc])
                  (Map.singleton (OpName "Doc") (Set.singleton plus)),
              establishedMembers =
                Map.singleton (OpName "Doc") (Set.singleton plus)
            }
        "Prelude" -> mempty
        _ -> unreadable
    bringing fixity =
      mempty
        { establishedFixities = Map.singleton plus fixity,
          establishedCertain = Certain (Set.singleton plus) Map.empty
        }
    plus = (InTerms, OpName "<+>")
    doc = (InTypes, OpName "Doc")

withPlan :: BuildPlan -> Spec
withPlan plan = do
  resolver <- runIO (newResolver plan)
  let resolve = fixitiesOf resolver

  describe "the plan itself" $ do
    it "names the compiler" $
      T.unpack (bpCompiler plan) `shouldSatisfy` isInfixOf "ghc-"

    it "has the dependencies a real project has" $
      length (bpPackages plan) `shouldSatisfy` (> 20)

    it "gives every fetchable package a source hash to check against" $ do
      let fetchable = filter isFetchable (bpPackages plan)
      filter (null . sourceHashOf) fetchable `shouldBe` []

    it "gives the project the flags its cabal.project sets, and no more" $
      plannedFlags plan
        `shouldBe` Map.singleton "tilia" (mkFlagAssignment [("dev", True)])

    it "does not mark the project itself as fetchable" $ do
      let locals = filter (\p -> ppName p == "tilia") (bpPackages plan)
      filter isFetchable locals `shouldBe` []

    it "records the project as a local directory, with its path" $ do
      let locals =
            [ s'
            | p <- bpPackages plan,
              ppName p == "tilia",
              let s' = ppSource p
            ]
      locals
        `shouldSatisfy` all
          (\s' -> case s' of LocalPackage path -> not (null path); _ -> False)

    it "puts every package in exactly one of the three kinds" $ do
      let kinds p =
            length (filter id [isPreExisting p, isFetchable p, isLocal p])
          isPreExisting p = ppSource p == PreExisting
          isLocal p = case ppSource p of LocalPackage _ -> True; _ -> False
      filter ((/= 1) . kinds) (bpPackages plan) `shouldBe` []

  describe "resolving a module that declares its own operators" $ do
    it "finds <+> in prettyprinter, with the right fixity" $
      needs resolve "Prettyprinter.Internal" $ \fixities ->
        Map.lookup (InTerms, OpName "<+>") fixities
          `shouldBe` Just (Fixity RightAssoc 6)

    it "resolves the same module twice to the same answer" $
      needs resolve "Prettyprinter.Internal" $ \first' -> do
        again <- resolve "Prettyprinter.Internal"
        again `shouldBe` Just first'

  describe "re-exports" $
    it "finds an operator a module exports but does not declare" $
      needs resolve "Prettyprinter" $ \fixities ->
        Map.lookup (InTerms, OpName "<+>") fixities
          `shouldBe` Just (Fixity RightAssoc 6)

  describe "boot packages" $ do
    it "answers for Prelude from its interface" $
      needs resolve "Prelude" $ \fixities -> do
        Map.lookup (InTerms, OpName "$") fixities
          `shouldBe` Just (Fixity RightAssoc 0)
        Map.lookup (InTerms, OpName ">>=") fixities
          `shouldBe` Just (Fixity LeftAssoc 1)
        Map.lookup (InTerms, OpName ".") fixities
          `shouldBe` Just (Fixity RightAssoc 9)

    it "answers for the primitive operations, which have no interface" $
      needs resolve "GHC.Exts" $ \fixities -> do
        Map.lookup (InTerms, OpName "+#") fixities
          `shouldBe` Just (Fixity LeftAssoc 6)
        Map.lookup (InTerms, OpName "seq") fixities
          `shouldBe` Just (Fixity RightAssoc 0)

    it "answers for a module a package exposes but another one holds" $
      needs resolve "GHC.Num.Integer" (\_ -> pure ())

    it "answers for Control.Applicative" $
      needs resolve "Control.Applicative" $ \fixities ->
        Map.lookup (InTerms, OpName "<|>") fixities
          `shouldBe` Just (Fixity LeftAssoc 3)

    it "covers the containers and text modules a project actually imports" $ do
      let expected =
            [ ("Data.Map", "!", Fixity LeftAssoc 9),
              ("Data.Map", "\\\\", Fixity LeftAssoc 9),
              ("Data.Set", "\\\\", Fixity LeftAssoc 9),
              ("Data.Sequence", "|>", Fixity LeftAssoc 5),
              ("Data.Sequence", "<|", Fixity RightAssoc 5),
              ("Data.Bits", ".&.", Fixity LeftAssoc 7),
              ("Data.Ratio", "%", Fixity LeftAssoc 7),
              ("Data.Functor", "<&>", Fixity LeftAssoc 1),
              ("Control.Monad", ">=>", Fixity RightAssoc 1),
              ("Data.Semigroup", "<>", Fixity RightAssoc 6)
            ]
      wrong <- traverse (check resolve) expected
      concat wrong `shouldBe` []

    it "carries re-exports already resolved" $ do
      p <- resolve "Prelude"
      m <- resolve "Data.Map"
      ( Map.lookup (InTerms, OpName "$") =<< p,
        Map.lookup (InTerms, OpName "!") =<< m
        )
        `shouldBe` (Just (Fixity RightAssoc 0), Just (Fixity LeftAssoc 9))

    it "gives the same operator different fixities in different modules" $ do
      inList <- resolve "Data.List"
      inMap <- resolve "Data.Map"
      ( Map.lookup (InTerms, OpName "\\\\") =<< inList,
        Map.lookup (InTerms, OpName "\\\\") =<< inMap
        )
        `shouldBe` (Just (Fixity NoAssoc 5), Just (Fixity LeftAssoc 9))

  describe "modules it cannot answer for" $ do
    it "says so rather than claiming no operators" $
      resolve "Not.A.Real.Module.At.All" `shouldReturn` Nothing

    it "says so for a module no package exposes" $
      resolve "Some.Package.That.Does.Not.Exist" `shouldReturn` Nothing

    it "distinguishes a boot module with no operators from an unknown one" $ do
      quiet <- resolve "Data.Char"
      quiet `shouldBe` Just Map.empty

  describe "a module that leans on its package's extensions" $ do
    it "reads it, given what the .cabal puts in force" $
      withFakeProject [("fake.cabal", package ["LambdaCase"]), ("src/Fancy.hs", fancy)] $
        \rs ->
          fixitiesOf rs "Fancy"
            >>= ( `shouldBe`
                    Just
                      ( Map.singleton
                          (InTerms, OpName "<+>")
                          (Fixity RightAssoc 5)
                      )
                )

    it "cannot read it when the .cabal puts nothing in force" $
      withFakeProject [("fake.cabal", package []), ("src/Fancy.hs", fancy)] $
        \rs -> fixitiesOf rs "Fancy" `shouldReturn` Nothing

    it "takes an extension the .cabal turns off into account"
      $ withFakeProject
        [ ("fake.cabal", package ["LambdaCase", "NoLambdaCase"]),
          ("src/Fancy.hs", fancy)
        ]
      $ \rs -> fixitiesOf rs "Fancy" `shouldReturn` Nothing

  describe "modules whose source defeats us" $ do
    it "answers for Test.QuickCheck.Property, which cannot be parsed" $
      needs resolve "Test.QuickCheck.Property" $ \fixities -> do
        Map.lookup (InTerms, OpName "===") fixities
          `shouldBe` Just (Fixity NoAssoc 4)
        Map.lookup (InTerms, OpName ".&&.") fixities
          `shouldBe` Just (Fixity RightAssoc 1)
        Map.lookup (InTerms, OpName "==>") fixities
          `shouldBe` Just (Fixity RightAssoc 0)

    it "carries that through the re-export chain to Test.QuickCheck" $
      needs resolve "Test.QuickCheck" $ \fixities ->
        Map.lookup (InTerms, OpName "===") fixities
          `shouldBe` Just (Fixity NoAssoc 4)

  describe "a module with more than one configuration" $ do
    -- Built in a temporary directory with a build plan written by hand, so
    -- that the shapes below can be exactly the shapes worth testing. These
    -- are the ones criterion's dependencies turned out to be written in.
    it "answers from the configurations it can read"
      $ withFakeProject
        [ ( "src/Platform.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Platform (sort, (<+>)) where",
                "#ifdef WINDOWS",
                "import No.Such.Module.At.All",
                "#endif",
                "import Data.List (sort)",
                "infixl 6 <+>",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = a + b"
              ]
          )
        ]
      $ \rs ->
        -- The WINDOWS branch imports a module nothing has, which is what
        -- System.IO.CodePage does with System.Win32.CodePage. That branch
        -- is passed over rather than taken as a reason to say nothing.
        fixitiesOf rs "Platform"
          >>= ( `shouldBe`
                  Just
                    (Map.singleton (InTerms, OpName "<+>") (Fixity LeftAssoc 6))
              )

    it "answers from the configurations that are Haskell at all"
      $ withFakeProject
        [ ( "src/Guarded.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Guarded ((<+>)) where",
                "infixl 6 <+>",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = a + b",
                "#ifdef ANCIENT",
                "f x = case",
                "#endif"
              ]
          )
        ]
      $ \rs ->
        fixitiesOf rs "Guarded"
          >>= ( `shouldBe`
                  Just
                    (Map.singleton (InTerms, OpName "<+>") (Fixity LeftAssoc 6))
              )

    it "leaves what the configurations it can read disagree about unsettled"
      $ withFakeProject
        [ ( "src/Disagree.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Disagree (sort, (<+>)) where",
                "import Data.List (sort)",
                "#ifdef FAST",
                "infixl 6 <+>",
                "#else",
                "infixr 7 <+>",
                "#endif",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = a + b"
              ]
          )
        ]
      $ \rs -> do
        answer <- askModule rs Nothing (Nothing, "Disagree")
        unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` [[]]
        unsettledThrough answer (InTerms, OpName "sort") `shouldBe` []

    it "reads it as cpp expands the macros it defines"
      $ withFakeProject
        [ ( "src/Expanded.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Expanded ((<+>)) where",
                "#define PRECEDENCE 6",
                "infixl PRECEDENCE <+>",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = a + b"
              ]
          )
        ]
      $ \rs ->
        fixitiesOf rs "Expanded"
          `shouldReturn` Just
            (Map.singleton (InTerms, OpName "<+>") (Fixity LeftAssoc 6))

    it "reads one without CPP as it is written, string gaps and all"
      $ withFakeProject
        [ ( "src/Gapped.hs",
            T.unlines
              [ "module Gapped ((<+>)) where",
                "infixl 6 <+>",
                "(<+>) :: String -> String -> String",
                "a <+> b = a ++ \"\\",
                "  \\\" ++ b"
              ]
          )
        ]
      $ \rs ->
        fixitiesOf rs "Gapped"
          `shouldReturn` Just
            (Map.singleton (InTerms, OpName "<+>") (Fixity LeftAssoc 6))

    it "takes the branches the cpp-options of the build settle"
      $ withFakeProject
        [ ( "fake.cabal",
            T.unlines
              [ "cabal-version: 2.4",
                "name: fake",
                "version: 0.1.0.0",
                "flag fast",
                "  default: True",
                "flag slow",
                "  default: False",
                "library",
                "  exposed-modules: Settled",
                "  hs-source-dirs: src",
                "  default-language: Haskell2010",
                "  if flag(fast)",
                "    cpp-options: -DFAST",
                "  if flag(slow)",
                "    cpp-options: -DSLOW"
              ]
          ),
          ( "src/Settled.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Settled ((<+>), (<->)) where",
                "#ifdef FAST",
                "infixl 6 <+>",
                "#else",
                "infixr 7 <+>",
                "#endif",
                "#ifdef SLOW",
                "infixr 7 <->",
                "#else",
                "infixl 6 <->",
                "#endif",
                "(<+>), (<->) :: Int -> Int -> Int",
                "a <+> b = a + b",
                "a <-> b = a - b"
              ]
          )
        ]
      $ \rs ->
        fixitiesOf rs "Settled"
          `shouldReturn` Just
            ( Map.fromList
                [ ((InTerms, OpName "<+>"), Fixity LeftAssoc 6),
                  ((InTerms, OpName "<->"), Fixity LeftAssoc 6)
                ]
            )

    it "leaves unsettled what one configuration declares and another does not"
      $ withFakeProject
        [ ( "src/Partly.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Partly ((<+>)) where",
                "#ifdef FAST",
                "infixr 5 <+>",
                "#endif",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = a + b"
              ]
          )
        ]
      $ \rs -> do
        answer <- askModule rs Nothing (Nothing, "Partly")
        unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` [[]]

    it "reads a branch at a time where the first ones do not parse together"
      $ withFakeProject
        [ ( "src/Apart.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Apart ((<+>)) where",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = c",
                "#ifdef FAST",
                "  where c = a + b",
                "#endif",
                "#ifdef SLOW",
                "  where c = b + a",
                "#else",
                "infixr 5 <+>",
                "#endif"
              ]
          )
        ]
      $ \rs -> do
        answer <- askModule rs Nothing (Nothing, "Apart")
        unsettledThrough answer (InTerms, OpName "<+>") `shouldBe` [[]]

    it "keeps the fixity of a name only one configuration exports"
      $ withFakeProject
        [ ( "src/Partly.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "#ifdef FAST",
                "module Partly ((<+>), f) where",
                "#else",
                "module Partly (f) where",
                "#endif",
                "infixr 5 <+>",
                "(<+>) :: Int -> Int -> Int",
                "a <+> b = a + b",
                "f :: Int",
                "f = 1"
              ]
          )
        ]
      $ \rs ->
        fixitiesOf rs "Partly"
          `shouldReturn` Just
            (Map.singleton (InTerms, OpName "<+>") (Fixity RightAssoc 5))

    it
      "settles what an import it can read decides, though no configuration reads every import"
      $ withFakeProject
        [ ( "src/Bothbad.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Bothbad (sort) where",
                "#ifdef WINDOWS",
                "import No.Such.One",
                "#else",
                "import No.Such.Two",
                "#endif",
                "import Data.List (sort)"
              ]
          )
        ]
      $ \rs ->
        -- Not a guess: @sort@ is the one Data.List brings in, whatever the
        -- other import is.
        fixitiesOf rs "Bothbad" `shouldReturn` Just Map.empty

  describe "modules that re-export one another" $
    it "answers for one whose re-exports are mutually entangled" $ do
      answer <- resolve "GHC.Hs"
      answer `shouldSatisfy` (/= Nothing)

  describe "what a package module brings in" $
    it "names what it hands on" $ do
      answer <- askModule resolver Nothing (Nothing, "Prettyprinter")
      certainNames (establishedCertain answer)
        `shouldSatisfy` Set.member (InTerms, OpName "<+>")

  describe "the members of each of a module's names" $ do
    it "reads them out of a package's interface" $ do
      members <- membersIn resolver "Data.List.NonEmpty"
      Map.lookup (OpName "NonEmpty") members
        `shouldSatisfy` maybe False (Set.member (OpName ":|"))

    it "has nothing to say about a module it cannot find" $
      membersIn resolver "No.Such.Module" `shouldReturn` Map.empty

    it "reads them out of a local module's source"
      $ withFakeProject
        [ ( "src/Members.hs",
            "module Members (T (..)) where\ndata T = A | Int :| Int\n"
          )
        ]
      $ \rs -> do
        members <- membersIn rs "Members"
        Map.lookup (OpName "T") members
          `shouldBe` Just (Set.fromList [OpName "A", OpName ":|"])

    it "reads none for a type a local module exports without them"
      $ withFakeProject
        [ ( "src/Members.hs",
            "module Members (T) where\ndata T = A | Int :| Int\n"
          )
        ]
      $ \rs -> do
        members <- membersIn rs "Members"
        Map.lookup (OpName "T") members `shouldBe` Just Set.empty

    it "follows a type to the module that declares it"
      $ withFakeProject
        [ ("src/Facade.hs", "module Facade (T (..)) where\nimport Inner\n"),
          ("src/Inner.hs", "module Inner (T (..)) where\ninfixr 5 :|\ndata T = A | Int :| Int\n")
        ]
      $ \rs -> do
        members <- membersIn rs "Facade"
        Map.lookup (OpName "T") members
          `shouldBe` Just (Set.fromList [OpName "A", OpName ":|"])

    it "carries the fixity along with it, so the name can be looked up"
      $ withFakeProject
        [ ("src/Facade.hs", "module Facade (T (..)) where\nimport Inner\n"),
          ("src/Inner.hs", "module Inner (T (..)) where\ninfixr 5 :|\ndata T = A | Int :| Int\n")
        ]
      $ \rs -> do
        fixities <- fixitiesOf rs "Facade"
        (Map.lookup (InTerms, OpName ":|") =<< fixities)
          `shouldBe` Just (Fixity RightAssoc 5)

    it "settles an operator that arrives through a façade"
      $ withFakeProject
        [ ("src/Facade.hs", "module Facade (T (..)) where\nimport Inner\n"),
          ("src/Inner.hs", "module Inner (T (..)) where\ninfixr 5 :|\ndata T = A | Int :| Int\n")
        ]
      $ \rs -> do
        let m = parsed "module M where\nimport Facade (T (..))\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName ":|")
          `shouldBe` Resolved (Fixity RightAssoc 5) (DeclaredIn "Facade")

    it "follows a whole module handed on"
      $ withFakeProject
        [ ("src/Facade.hs", "module Facade (module Inner) where\nimport Inner\n"),
          ("src/Inner.hs", "module Inner (T (..)) where\ninfixr 5 :|\ndata T = A | Int :| Int\n")
        ]
      $ \rs -> do
        members <- membersIn rs "Facade"
        Map.lookup (OpName "T") members
          `shouldBe` Just (Set.fromList [OpName "A", OpName ":|"])

    it "comes back from two modules that hand each other on"
      $ withFakeProject
        [ ("src/Ping.hs", "module Ping (T (..)) where\nimport Pong\n"),
          ("src/Pong.hs", "module Pong (T (..)) where\nimport Ping\n")
        ]
      $ \rs -> membersIn rs "Ping" `shouldReturn` Map.empty

    it "brings in an associated type with its class, not a term of its name"
      $ withFakeProject
        [ ( "src/A.hs",
            T.unlines
              [ "{-# LANGUAGE TypeFamilies #-}",
                "module A where",
                "import Data.Kind (Type)",
                "infixl 8 **",
                "class Tensor k where",
                "  type (a :: k) ** (b :: k) :: k",
                "class Pair (p :: Type -> Type) where",
                "  (**) :: p a -> p b -> p (a, b)"
              ]
          ),
          ("src/B.hs", "module B where\ninfixl 7 **\n(**) :: Int -> Int -> Int\n(**) = (+)\n")
        ]
      $ \rs -> do
        let m =
              parsed
                "module M where\nimport A (Tensor (..))\nimport B ((**))\n\
                \import Prelude hiding ((**))\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "**")
          `shouldBe` Resolved (Fixity LeftAssoc 7) (DeclaredIn "B")
        disagreement scope InTerms Nothing (OpName "**") `shouldBe` Nothing
        lookupFixity scope InTypes Nothing (OpName "**")
          `shouldBe` Resolved (Fixity LeftAssoc 8) (DeclaredIn "A")

    it "keeps those of a configuration passed over for leaving a name unsettled"
      $ withFakeProject
        [ ( "src/Facade.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Facade",
                "  ( (.&.),",
                "#ifndef NO_CLASS",
                "    C (..),",
                "    unseen,",
                "#endif",
                "  )",
                "where",
                "import Inner",
                "#ifndef NO_CLASS",
                "import No.Such.Module",
                "#endif"
              ]
          ),
          ( "src/Inner.hs",
            T.unlines
              [ "module Inner where",
                "infixr 1 .&.",
                "(.&.) :: Bool -> Bool -> Bool",
                "(.&.) = (&&)",
                "class C a where",
                "  m :: a -> a"
              ]
          )
        ]
      $ \rs -> do
        let m =
              parsed
                "module M where\nimport Data.Bits ((.&.))\nimport Facade (C (..))\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName ".&.")
          `shouldBe` Resolved (Fixity LeftAssoc 7) (DeclaredIn "Data.Bits")
        disagreement scope InTerms Nothing (OpName ".&.") `shouldBe` Nothing

    it "keeps to what a local module's export list hands on"
      $ withFakeProject
        [ ( "src/Members.hs",
            "module Members (T (A)) where\ndata T = A | Int :| Int\n"
          )
        ]
      $ \rs -> do
        members <- membersIn rs "Members"
        Map.lookup (OpName "T") members
          `shouldBe` Just (Set.singleton (OpName "A"))

  describe "what a module leaves unsettled" $ do
    it "is what it hands on from where reading gave up" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs -> do
          answer <- askModule rs Nothing (Nothing, "Opaque")
          establishedUnsettled answer
            `shouldBe` Map.singleton
              ["No.Such.Module"]
              (Set.singleton (InTerms, OpName "<+>"))
          establishedUntold answer `shouldBe` Set.empty

    it
      "is nothing for a module that hands on a whole module it can read, whatever else it imports"
      $ withFakeProject
        [ ( "src/Wide.hs",
            T.unlines
              [ "module Wide (module Data.List) where",
                "import Data.List",
                "import No.Such.Module"
              ]
          )
        ]
      $ \rs ->
        settlesEverything <$> askModule rs Nothing (Nothing, "Wide")
          `shouldReturn` True

    it "is everything for a module it cannot find at all" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs ->
          askModule rs Nothing (Nothing, "No.Such.Module")
            `shouldReturn` unreadable

    it
      "is everything it does not certainly bring in, when what it hands on whole cannot be read"
      $ withFakeProject
        [ ( "src/Facade.hs",
            "module Facade (module No.Such.Module) where\nimport No.Such.Module\n"
          )
        ]
      $ \rs -> do
        answer <- askModule rs Nothing (Nothing, "Facade")
        establishedUntold answer `shouldBe` Set.singleton ["No.Such.Module"]

    it "is the type and its members, when a type it hands on is beyond us"
      $ withFakeProject
        [ ( "src/Facade.hs",
            "module Facade (T (..)) where\nimport No.Such.Module\n"
          )
        ]
      $ \rs -> do
        answer <- askModule rs Nothing (Nothing, "Facade")
        unsettledThrough answer (InTypes, OpName "T")
          `shouldBe` [["No.Such.Module"]]
        unsettledThrough answer (InTerms, OpName ":|")
          `shouldBe` [["No.Such.Module"]]

    it "comes back from two modules that hand each other on"
      $ withFakeProject
        [ ("src/Ping.hs", "module Ping (module Pong) where\nimport Pong\n"),
          ("src/Pong.hs", "module Pong (module Ping) where\nimport Ping\n")
        ]
      $ \rs -> askModule rs Nothing (Nothing, "Ping") `shouldReturn` mempty

    it "is everything for a module whose source will not parse" $
      withFakeProject [("src/Bad.hs", "module Bad ((<+>)) where\nf = (((\n")] $
        \rs -> askModule rs Nothing (Nothing, "Bad") `shouldReturn` unreadable

    it
      "is what any configuration leaves unsettled, where none settles every name"
      $ withFakeProject
        [ ( "src/Both.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "#ifdef WINDOWS",
                "module Both ((<+>)) where",
                "#else",
                "module Both ((<?>)) where",
                "#endif",
                "import No.Such.Module"
              ]
          )
        ]
      $ \rs -> do
        answer <- askModule rs Nothing (Nothing, "Both")
        establishedUnsettled answer
          `shouldBe` Map.singleton
            ["No.Such.Module"]
            (Set.fromList [(InTerms, OpName "<+>"), (InTerms, OpName "<?>")])

    it "settles an operator no unread module in scope could have declared" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs -> do
          let m = parsed "module M where\nimport Opaque\n"
          scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
          lookupFixity scope InTerms Nothing (OpName "<??>")
            `shouldBe` Resolved defaultFixity ReportDefault

    it "leaves one alone that the unread module's list does name" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs -> do
          let m = parsed "module M where\nimport Opaque\n"
          scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
          lookupFixity scope InTerms Nothing (OpName "<+>")
            `shouldBe` Unresolved
              (ModuleChain ("Opaque" :| ["No.Such.Module"]) :| [])

    it "names the module that stopped it rather than the import above it" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs ->
          Map.keys . establishedUnsettled
            <$> askModule rs Nothing (Nothing, "Opaque")
            `shouldReturn` [["No.Such.Module"]]

    it "follows the reasons down more than one module"
      $ withFakeProject
        [ ("src/Near.hs", "module Near ((<+>)) where\nimport Middle\n"),
          ("src/Middle.hs", "module Middle ((<+>)) where\nimport No.Such.Module\n")
        ]
      $ \rs ->
        Map.keys . establishedUnsettled
          <$> askModule rs Nothing (Nothing, "Near")
          `shouldReturn` [["Middle", "No.Such.Module"]]

    it "has nothing to say about a module that could be read" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs ->
          settlesEverything <$> askModule rs Nothing (Nothing, "Prelude")
            `shouldReturn` True

  describe "what a module brings in" $ do
    it "is every name its interface exports" $ do
      certain <- certainNamesOf resolver "Data.List"
      Set.member (InTerms, OpName "isPrefixOf") certain `shouldBe` True

    it "is what one of the project's own modules exports, read from its source" $
      withFakeProject [("src/Opaque.hs", opaqueSource)] $
        \rs ->
          certainNamesOf rs "Opaque"
            `shouldReturn` ( Set.fromList
                               [(InTerms, OpName "<+>"), (InTerms, OpName "f")]
                           )

    it "is what a module in a tarball exports, read from its source" $
      withFakeArchive [("Lib.hs", "module Lib (T (..), f) where\ndata T = C\nf :: Int\nf = 1\n")] $
        \rs ->
          certainNamesOf rs "Lib"
            `shouldReturn` ( Set.fromList
                               [ (InTypes, OpName "T"),
                                 (InTerms, OpName "C"),
                                 (InTerms, OpName "f")
                               ]
                           )

    it "is everything a module with no export list defines, in its namespaces"
      $ withFakeProject
        [ ( "src/Own.hs",
            T.unlines
              [ "module Own where",
                "data T = C | Int :+ Int",
                "class K a where",
                "  type F a",
                "  method :: a",
                "f :: Int",
                "f = 1"
              ]
          )
        ]
      $ \rs ->
        certainNamesOf rs "Own"
          `shouldReturn` ( Set.fromList
                             [ (InTypes, OpName "T"),
                               (InTerms, OpName "C"),
                               (InTerms, OpName ":+"),
                               (InTypes, OpName "K"),
                               (InTypes, OpName "F"),
                               (InTerms, OpName "method"),
                               (InTerms, OpName "f")
                             ]
                         )

    it "takes the members of a type it exports from the type's declaration" $
      withFakeProject [("src/Own.hs", "module Own (T (..)) where\ndata T = C | D\n")] $
        \rs ->
          certainNamesOf rs "Own"
            `shouldReturn` ( Set.fromList
                               [ (InTypes, OpName "T"),
                                 (InTerms, OpName "C"),
                                 (InTerms, OpName "D")
                               ]
                           )

    it "keeps to the members its export list writes out beside a type" $
      withFakeProject [("src/Own.hs", "module Own (T (C)) where\ndata T = C | D\n")] $
        \rs ->
          certainNamesOf rs "Own"
            `shouldReturn` ( Set.fromList
                               [(InTypes, OpName "T"), (InTerms, OpName "C")]
                           )

    it "keeps the fixity of a data instance's constructor, with its family"
      $ withFakeProject
        [ ( "src/Own.hs",
            T.unlines
              [ "{-# LANGUAGE TypeFamilies #-}",
                "module Own (F (..)) where",
                "data family F a",
                "infixr 5 :+",
                "data instance F Int = Int :+ Int"
              ]
          )
        ]
      $ \rs ->
        fixitiesOf rs "Own"
          `shouldReturn` Just
            (Map.singleton (InTerms, OpName ":+") (Fixity RightAssoc 5))

    it "keeps the fixity of a pattern synonym it bundles with a type" $
      withFakeProject [("src/Own.hs", bundling "T (E, (:<))")] $
        \rs ->
          fixitiesOf rs "Own"
            `shouldReturn` Just
              (Map.singleton (InTerms, OpName ":<") (Fixity RightAssoc 5))

    it "keeps the constructors of a type exported as T (.., P)" $
      withFakeProject [("src/Own.hs", bundling "T (.., (:<))")] $
        \rs ->
          fixitiesOf rs "Own"
            `shouldReturn` Just
              ( Map.fromList
                  [ ((InTerms, OpName ":+"), Fixity RightAssoc 4),
                    ((InTerms, OpName ":<"), Fixity RightAssoc 5)
                  ]
              )

    it
      "takes the members of a type it hands on from the module the type came from"
      $ withFakeProject
        [ ("src/Inner.hs", "module Inner where\ndata T = C | D\n"),
          ("src/Outer.hs", "module Outer (T (..)) where\nimport Inner\n")
        ]
      $ \rs ->
        certainNamesOf rs "Outer"
          `shouldReturn` ( Set.fromList
                             [ (InTypes, OpName "T"),
                               (InTerms, OpName "C"),
                               (InTerms, OpName "D")
                             ]
                         )

    it "takes what a whole module it hands on brings in"
      $ withFakeProject
        [ ("src/Inner.hs", "module Inner where\ndata T = C\nf :: Int\nf = 1\n"),
          ("src/Outer.hs", "module Outer (module Inner) where\nimport Inner\n")
        ]
      $ \rs ->
        certainNamesOf rs "Outer"
          `shouldReturn` ( Set.fromList
                             [ (InTypes, OpName "T"),
                               (InTerms, OpName "C"),
                               (InTerms, OpName "f")
                             ]
                         )

    it
      "keeps to what the import list of a whole module it hands on certainly brings in"
      $ withFakeProject
        [ ("src/Inner.hs", "module Inner where\ndata T = C\nf :: Int\nf = 1\n"),
          ("src/Outer.hs", "module Outer (module Inner) where\nimport Inner (f)\n")
        ]
      $ \rs ->
        certainNamesOf rs "Outer"
          `shouldReturn` (Set.fromList [(InTerms, OpName "f")])

    it "keeps to what every configuration of a module brings in"
      $ withFakeProject
        [ ( "src/Own.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module Own",
                "  ( g,",
                "#ifdef A",
                "    f,",
                "#endif",
                "  )",
                "where",
                "f :: Int",
                "f = 1",
                "g :: Int",
                "g = 2"
              ]
          )
        ]
      $ \rs ->
        certainNamesOf rs "Own"
          `shouldReturn` (Set.fromList [(InTerms, OpName "g")])

    it
      "settles a name one of the project's own modules brings in, despite an unreadable import"
      $ withFakeProject
        [ ("src/A.hs", "module A where\ny = = 1\n"),
          ("src/B.hs", "module B (clampTo) where\nclampTo :: Int -> Int -> Int\nclampTo = min\n")
        ]
      $ \rs -> do
        let m =
              parsed
                "module C (w) where\nimport A\nimport B\nw :: Int\nw = 1 `clampTo` 2\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "clampTo")
          `shouldBe` Resolved defaultFixity ReportDefault

    it
      "settles a name an import list shows, though reading its module does not tell that it exports it"
      $ withFakeProject
        [ ("src/A.hs", "module A where\ny = = 1\n"),
          ("src/Cursed.hsc", cursed),
          ( "src/B.hs",
            T.unlines
              [ "{-# LANGUAGE CPP #-}",
                "module B",
                "  ( g,",
                "#ifdef A",
                "    clampTo,",
                "#endif",
                "  )",
                "where",
                "clampTo :: Int -> Int -> Int",
                "clampTo = min",
                "g :: Int",
                "g = 2"
              ]
          )
        ]
      $ \rs -> do
        let m =
              parsed
                "module C (w) where\nimport A\nimport B (clampTo)\n\
                \import Cursed (interrupt)\nw = 1 `clampTo` 2 `interrupt` 3\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "clampTo")
          `shouldBe` Resolved defaultFixity ReportDefault
        lookupFixity scope InTerms Nothing (OpName "interrupt")
          `shouldBe` Resolved defaultFixity ReportDefault

    it
      "settles a name an import brings in that hides a type synonym with (..), despite an unreadable import"
      $ withFakeProject
        [ ("src/A.hs", "module A where\ny = = 1\n"),
          ( "src/Output.hs",
            "module Output where\ntype Type = Int\n(\\/) :: Bool -> Bool -> Bool\n(\\/) = (||)\n"
          )
        ]
      $ \rs -> do
        let m =
              parsed
                "module C (w) where\nimport A\nimport Output hiding (Type (..))\n\
                \w = True \\/ False\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "\\/")
          `shouldBe` Resolved defaultFixity ReportDefault

    it
      "does not take a type it brings in for a constructor spelled the same way"
      $ withFakeProject
        [ ("src/A.hs", "module A where\ny = = 1\n"),
          ("src/B.hs", "{-# LANGUAGE TypeOperators #-}\nmodule B ((:+:)) where\ndata a :+: b = a :+: b\n")
        ]
      $ \rs -> do
        let m = parsed "module C (w) where\nimport A\nimport B\nw = 1 :+: 2\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName ":+:")
          `shouldBe` Unresolved (unreadOnly "A")

    it
      "settles a constructor a T(..) brings in, despite an unreadable module another re-exports"
      $ withFakeProject
        [ ("src/A.hs", "module A where\ny = = 1\n"),
          ("src/Core.hs", "module Core (module A) where\nimport A\n"),
          ("src/Tree.hs", "module Tree (Tree (..)) where\ndata Tree = Leaf | Node Tree Tree\n")
        ]
      $ \rs -> do
        let m =
              parsed
                "module C (w) where\nimport Core\nimport Tree (Tree (..))\nw = Leaf `Node` Leaf `Node` Leaf\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "Node")
          `shouldBe` Resolved defaultFixity ReportDefault

    it
      "leaves a constructor of a type imported on its own to that unreadable module"
      $ withFakeProject
        [ ("src/A.hs", "module A where\ny = = 1\n"),
          ("src/Core.hs", "module Core (module A) where\nimport A\n"),
          ("src/Tree.hs", "module Tree (Tree (..)) where\ndata Tree = Leaf | Node Tree Tree\n")
        ]
      $ \rs -> do
        let m =
              parsed
                "module C (w) where\nimport Core\nimport Tree (Tree)\nw = Leaf `Node` Leaf `Node` Leaf\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "Node")
          `shouldBe` Unresolved (ModuleChain ("Core" :| ["A"]) :| [])

    it "brings in no operator with a type exported without its members"
      $ withFakeProject
        [ ("src/Ops.hs", "module Ops (T, (<+>)) where\ninfixr 1 <+>\ndata T = T\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n"),
          ("src/Other.hs", "module Other ((<+>)) where\ninfixl 6 <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a - b\n")
        ]
      $ \rs -> do
        let m =
              parsed
                "module C (w) where\nimport Ops (T (..))\nimport Other\nw = 1 <+> 2\n"
        scope <- scopeFor rs Nothing (Is #implicitPrelude) (pure (pmModule m))
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved (Fixity LeftAssoc 6) (DeclaredIn "Other")

  describe "the whole pipeline, from source text to a fixity" $ do
    it "resolves an operator through a real import" $
      endToEnd resolver "module M where\nimport Prettyprinter\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved (Fixity RightAssoc 6) (DeclaredIn "Prettyprinter")

    it "prefers the module's own declaration to an imported one" $
      endToEnd resolver "module M where\nimport Prettyprinter\ninfixl 2 <+>\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved (Fixity LeftAssoc 2) DeclaredHere

    it "honours a qualified import" $
      endToEnd resolver "module M where\nimport qualified Prettyprinter as P\n" $ \scope -> do
        lookupFixity scope InTerms (Just "P") (OpName "<+>")
          `shouldBe` Resolved (Fixity RightAssoc 6) (DeclaredIn "Prettyprinter")
        -- Qualified-only, so nothing arrives unqualified.
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "honours an explicit import list" $
      endToEnd resolver "module M where\nimport Prettyprinter ((<+>))\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved (Fixity RightAssoc 6) (DeclaredIn "Prettyprinter")

    it "brings in only the methods of a class an import list names with (..)" $
      endToEnd resolver "module M where\nimport Text.ParserCombinators.ReadP\nimport Text.Read (Read (..))\n" $ \scope -> do
        lookupFixity scope InTerms Nothing (OpName "+++")
          `shouldBe` Resolved
            (Fixity RightAssoc 5)
            (DeclaredIn "Text.ParserCombinators.ReadP")
        Map.keys (reachAmbiguous (reachIn InTerms scope)) `shouldBe` []

    it "honours a hiding list" $
      endToEnd resolver "module M where\nimport Prettyprinter hiding ((<+>))\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "concludes the Report default when everything in scope was read" $
      endToEnd resolver "module M where\nimport Prettyprinter\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<!@#>")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "refuses to conclude anything when an import could not be read" $
      endToEnd resolver "module M where\nimport No.Such.Module\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<!@#>")
          `shouldBe` Unresolved (unreadOnly "No.Such.Module")

    it "settles a name a boot import brings in, despite an unreadable import" $
      endToEnd resolver "module M where\nimport Data.List\nimport No.Such.Module\n" $ \scope -> do
        lookupFixity scope InTerms Nothing (OpName "min")
          `shouldBe` Resolved defaultFixity ReportDefault
        lookupFixity scope InTerms Nothing (OpName "isPrefixOf")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "settles a constructor a T(..) brings in, despite an unreadable import"
      $ endToEnd
        resolver
        "module M where\nimport Data.Ord (Down (..))\nimport No.Such.Module\n"
      $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "Down")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "settles one written out beside its type, despite an unreadable import"
      $ endToEnd
        resolver
        "module M where\nimport Data.Ord (Down (Down))\nimport No.Such.Module\n"
      $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "Down")
          `shouldBe` Resolved defaultFixity ReportDefault

    it
      "leaves a constructor of a type imported on its own to the unreadable import"
      $ endToEnd
        resolver
        "module M where\nimport Data.Ord (Down)\nimport No.Such.Module\n"
      $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "Down")
          `shouldBe` Unresolved (unreadOnly "No.Such.Module")

    it "still answers for what it did find, despite an unreadable import" $
      endToEnd resolver "module M where\nimport Prettyprinter\nimport No.Such.Module\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<+>")
          `shouldBe` Resolved (Fixity RightAssoc 6) (DeclaredIn "Prettyprinter")

    it "concludes the default through a boot import that exports no operators" $
      endToEnd resolver "module M where\nimport Data.Char\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "<!@#>")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "resolves an operator imported from a boot package" $
      endToEnd resolver "module M where\nimport Data.Map\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName "!")
          `shouldBe` Resolved (Fixity LeftAssoc 9) (DeclaredIn "Data.Map")

    it "resolves an operator that arrives under a type's own name" $
      endToEnd resolver "module M where\nimport Data.List.NonEmpty (NonEmpty (..))\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName ":|")
          `shouldBe` Resolved
            (Fixity RightAssoc 5)
            (DeclaredIn "Data.List.NonEmpty")

    it "resolves one written out beside its type" $
      endToEnd resolver "module M where\nimport Data.List.NonEmpty (NonEmpty ((:|)))\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName ":|")
          `shouldBe` Resolved
            (Fixity RightAssoc 5)
            (DeclaredIn "Data.List.NonEmpty")

    it "leaves out an operator no item of the list brings in" $
      endToEnd resolver "module M where\nimport Data.List.NonEmpty (toList)\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName ":|")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "hides one hidden along with its type" $
      endToEnd resolver "module M where\nimport Data.List.NonEmpty hiding (NonEmpty (..))\n" $ \scope ->
        lookupFixity scope InTerms Nothing (OpName ":|")
          `shouldBe` Resolved defaultFixity ReportDefault

    it "brings one in under the qualifier it was imported with" $
      endToEnd resolver "module M where\nimport qualified Data.List.NonEmpty as NE (NonEmpty (..))\n" $ \scope ->
        lookupFixity scope InTerms (Just "NE") (OpName ":|")
          `shouldBe` Resolved
            (Fixity RightAssoc 5)
            (DeclaredIn "Data.List.NonEmpty")

    it "reports no ambiguity for a module that compiles" $
      endToEnd resolver "module M where\nimport Prettyprinter\n" $ \scope ->
        reachAmbiguous (scopeInTerms scope) `shouldBe` Map.empty

----------------------------------------------------------------------------
-- Helpers

-- | Run an assertion on a module's fixities, failing where the module could
-- not be resolved at all.
needs ::
  (Text -> IO (Maybe (Fixities))) ->
  Text ->
  (Fixities -> Expectation) ->
  Expectation
needs resolve modName assertion =
  resolve modName >>= \case
    Nothing -> expectationFailure ("could not resolve " <> T.unpack modName)
    Just fixities -> assertion fixities

-- | Parse a module, resolve its imports for real, and hand over the scope.
endToEnd ::
  Resolver ->
  Text ->
  (Scope -> Expectation) ->
  Expectation
endToEnd resolver source assertion =
  scopeFor
    resolver
    Nothing
    (Is #implicitPrelude)
    (pure (pmModule (parsed source)))
    >>= assertion

-- | Check one expected fixity, returning a description of any mismatch.
check ::
  (Text -> IO (Maybe (Fixities))) ->
  (Text, Text, Fixity) ->
  IO [String]
check resolve (modName, op, expected) = do
  got <- resolve modName
  let actual = Map.lookup (InTerms, OpName op) =<< got
  pure
    [ T.unpack modName
        <> "."
        <> T.unpack op
        <> ": expected "
        <> show expected
        <> " but got "
        <> show actual
    | actual /= Just expected
    ]

-- | A module that needs @LambdaCase@ to parse, and declares a fixity worth
-- finding once it does.
fancy :: Text
fancy =
  T.unlines
    [ "module Fancy where",
      "infixr 5 <+>",
      "(<+>) :: Int -> Int -> Int",
      "a <+> b = a + b",
      "describe :: Int -> Int",
      "describe = \\case",
      "  0 -> 1",
      "  _ -> 2"
    ]

-- | A @.cabal@ for the fake project, putting the named extensions in force.
package :: [Text] -> Text
package extensions =
  T.unlines $
    [ "cabal-version: 2.4",
      "name: fake",
      "version: 0.1.0.0",
      "library",
      "  exposed-modules: Fancy",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010"
    ]
      <> [ "  default-extensions: " <> T.intercalate ", " extensions
         | not (null extensions)
         ]

-- | A module that is perfectly readable and still cannot be resolved: the
-- operator it exports comes from somewhere nothing can be read from.
opaqueSource :: Text
opaqueSource =
  T.unlines
    [ "module Opaque ((<+>), f) where",
      "import No.Such.Module",
      "f :: Int",
      "f = 1"
    ]

-- | A module bundling the pattern synonym @:<@ with its type @T@, which has
-- the constructor @:+@, in the export given.
bundling :: Text -> Text
bundling export =
  T.unlines
    [ "{-# LANGUAGE PatternSynonyms #-}",
      "module Own (" <> export <> ") where",
      "infixr 4 :+",
      "data T = E | Int :+ T",
      "infixr 5 :<",
      "pattern (:<) :: Int -> T -> T",
      "pattern x :< xs = x :+ xs"
    ]

-- | A project of made-up modules, with a build plan written by hand.
--
-- The plan names one local package and nothing else, which is enough for a
-- resolver: local modules are read straight off disk, and everything they
-- import here is either a boot module or does not exist.
withFakeProject :: [(FilePath, Text)] -> (Resolver -> IO a) -> IO a
withFakeProject sources act =
  withFakePlan sources (\plan -> newResolver plan >>= act)

withFakePlan :: [(FilePath, Text)] -> (BuildPlan -> IO a) -> IO a
withFakePlan sources act =
  withSystemTempDirectory "tilia-plan" $ \dir -> do
    createDirectoryIfMissing True (dir </> "src")
    if any ((".cabal" `Data.List.isSuffixOf`) . fst) sources
      then pure ()
      else
        writeUtf8File (dir </> "fake.cabal") $
          T.unlines
            [ "cabal-version: 2.4",
              "name: fake",
              "version: 0.1.0.0",
              "library",
              "  exposed-modules: " <> T.intercalate ", " (fmap named (haskellIn sources)),
              "  hs-source-dirs: src",
              "  default-language: Haskell2010"
            ]
    for_ sources $ \(path, text) -> do
      createDirectoryIfMissing True (takeDirectory (dir </> path))
      writeUtf8File (dir </> path) text
    installed <- installedPlanned []
    withEnvironment [("XDG_CACHE_HOME", dir </> "cache")] . act $
      BuildPlan
        "ghc-0.0"
        (PlanPackage "fake" "0.1.0.0" (LocalPackage dir) mempty : installed)
  where
    haskellIn = filter (isModule . fst)
    isModule path = any (`Data.List.isSuffixOf` path) [".hs", ".lhs", ".hsc"]
    named (path, _) = T.pack (takeBaseName path)

-- | A project whose one dependency is a package off Hackage, with the
-- tarball @cabal@ would have fetched written where it would have put it.
--
-- Nothing here is local: this is the other route to a module, the one that
-- opens an archive. @CABAL_DIR@ says where the package cache is and
-- @XDG_CACHE_HOME@ where what is read gets remembered, so the run reaches
-- the tarball below and no further, and leaves nothing behind.
withFakeArchive :: [(FilePath, Text)] -> (Resolver -> IO a) -> IO a
withFakeArchive sources act =
  withSystemTempDirectory "tilia-archive" $ \dir -> do
    let held = T.unpack (name <> "-" <> version)
        tarball =
          dir
            </> "packages"
            </> "hackage.haskell.org"
            </> T.unpack name
            </> T.unpack version
            </> held
              <> ".tar.gz"
    createDirectoryIfMissing True (takeDirectory tarball)
    writeTarball tarball $
      (held </> T.unpack name <> ".cabal", cabal)
        : [(held </> path, text) | (path, text) <- sources]
    installed <- installedPlanned []
    withEnvironment [("CABAL_DIR", dir), ("XDG_CACHE_HOME", dir </> "cache")] $
      newResolver
        ( BuildPlan
            "ghc-0.0"
            (PlanPackage name version (RepoPackage Nothing) mempty : installed)
        )
        >>= act
  where
    name = "tilia-hsc-fixture"
    version = "1.0"
    cabal =
      T.unlines
        [ "cabal-version: 2.4",
          "name: " <> name,
          "version: " <> version,
          "library",
          "  exposed-modules: " <> T.intercalate ", " (fmap moduleIn sources),
          "  hs-source-dirs: .",
          "  default-language: Haskell2010"
        ]
    moduleIn (path, _) = T.replace "/" "." (T.pack (dropExtension path))

-- | Write the named files as a gzipped tarball.
writeTarball :: FilePath -> [(FilePath, Text)] -> IO ()
writeTarball path entries =
  BL.writeFile path . GZip.compress . Tar.write =<< traverse entry entries
  where
    entry (inside, text) = case Tar.toTarPath False inside of
      Left why -> error why
      Right tarPath ->
        pure (Tar.fileEntry tarPath (BL.fromStrict (T.encodeUtf8 text)))
