{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The on-disk cache of what was read out of a package.
module Tilia.Fixity.CacheSpec (spec) where

import Control.Exception (Exception, throwIO, try)
import Control.Monad (void)
import Data.Choice (pattern Do, pattern Don't)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import System.Directory
  ( getModificationTime,
    listDirectory,
    setModificationTime,
  )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cache
import Tilia.Fixity
import Tilia.Fixity.Cache
import Tilia.Fixity.Source
import Tilia.PackageDb (Installed (..), InstalledPackage (..))
import Tilia.TestUtils (otherModule, underAsciiLocale, withEnvironment)

spec :: Spec
spec = do
  tokens
  database
  describe "a cache not to be used" $
    it "remembers nothing, and nothing is made on disk for it" $
      withSystemTempDirectory "tilia-cache" $ \dir -> do
        cache <-
          withEnvironment [("XDG_CACHE_HOME", dir)] $
            openCache (Don't #useCache)
        storeModules cache "thing-1.0" ["A"]
        recallModules cache "thing-1.0" `shouldReturn` Nothing
        listDirectory dir `shouldReturn` []
  around withIsolatedCache $ do
    describe "modules" $ do
      it "remembers a package's module list" $ \cache -> do
        storeModules cache "thing-1.0-abc" ["A.B", "C"]
        recallModules cache "thing-1.0-abc" `shouldReturn` Just ["A.B", "C"]

      it "knows nothing about a package it was never told about" $ \cache ->
        recallModules cache "absent-1.0" `shouldReturn` Nothing

      it "remembers an empty list as a fact, not as absence" $ \cache -> do
        storeModules cache "empty-1.0" []
        recallModules cache "empty-1.0" `shouldReturn` Just []

    describe "what a module exports" $ do
      it "round-trips every direction" $ \cache -> do
        let exports =
              declaring
                [ ((InTerms, OpName "<+>"), Fixity LeftAssoc 6),
                  ((InTerms, OpName ">>="), Fixity RightAssoc 1),
                  ((InTerms, OpName "==="), Fixity NoAssoc 4)
                ]
        storeExports cache "thing-1.0" "A.B" exports
        recallExports cache "thing-1.0" "A.B"
          `shouldReturn` Just exports

      it "round-trips the extremes of precedence" $ \cache -> do
        let exports =
              declaring
                [ ((InTerms, OpName "!"), Fixity LeftAssoc 0),
                  ((InTerms, OpName "?"), Fixity LeftAssoc 9),
                  ((InTerms, OpName "->"), Fixity RightAssoc (-1))
                ]
        storeExports cache "thing-1.0" "Edges" exports
        recallExports cache "thing-1.0" "Edges"
          `shouldReturn` Just exports

      it "round-trips a name that is not ASCII under any locale" $ \cache -> do
        let exports =
              declaring [((InTerms, OpName "∘"), Fixity RightAssoc 9)]
        underAsciiLocale $ do
          storeExports cache "thing-1.0" "Compose" exports
          recallExports cache "thing-1.0" "Compose"
            `shouldReturn` Just exports

      it "remembers that a module declares nothing" $ \cache -> do
        storeExports cache "thing-1.0" "Quiet" mempty
        recallExports cache "thing-1.0" "Quiet" `shouldReturn` Just mempty

      it "remembers that a module could not be read" $ \cache -> do
        storeExports cache "thing-1.0" "Opaque" unreadable
        recallExports cache "thing-1.0" "Opaque"
          `shouldReturn` Just unreadable

      it "remembers the way down to where reading gave up" $ \cache -> do
        storeExports
          cache
          "thing-1.0"
          "Opaque"
          (stoppedAt (otherModule "Middle" ["Deep.Down"]))
        recallExports cache "thing-1.0" "Opaque"
          `shouldReturn` Just (stoppedAt (otherModule "Middle" ["Deep.Down"]))

      it "tells one stopped below it from one stopped on its own account"
        $ \cache -> do
          storeExports
            cache
            "thing-1.0"
            "Blamed"
            (stoppedAt (otherModule "Deep.Down" []))
          storeExports cache "thing-1.0" "Itself" unreadable
          blamed <- recallExports cache "thing-1.0" "Blamed"
          itself <- recallExports cache "thing-1.0" "Itself"
          (blamed, itself)
            `shouldBe` ( Just (stoppedAt (otherModule "Deep.Down" [])),
                         Just unreadable
                       )

      it "round-trips the names it leaves unsettled, by namespace and way down"
        $ \cache -> do
          let exports =
                mempty
                  { exportsUnknownFixities =
                      Map.fromList
                        [ (otherModule "Deep.Down" [], Set.fromList [(InTypes, OpName ":+:"), (InTerms, OpName "===")]),
                          (ThisModule, Set.fromList [(InTerms, OpName "<+>"), (InTerms, OpName "v")])
                        ]
                  }
          storeExports cache "thing-1.0" "M" exports
          recallExports cache "thing-1.0" "M" `shouldReturn` Just exports

      it "tells an unread module from one it was never told about"
        $ \cache -> do
          storeExports cache "thing-1.0" "Opaque" unreadable
          unread <- recallExports cache "thing-1.0" "Opaque"
          never <- recallExports cache "thing-1.0" "Absent"
          (unread, never) `shouldBe` (Just unreadable, Nothing)

      it "tells an unread module from one that declares nothing" $ \cache -> do
        storeExports cache "thing-1.0" "Opaque" unreadable
        storeExports cache "thing-1.0" "Quiet" mempty
        opaque <- recallExports cache "thing-1.0" "Opaque"
        quiet <- recallExports cache "thing-1.0" "Quiet"
        (opaque, quiet) `shouldBe` (Just unreadable, Just mempty)

      it "knows nothing about a module it was never told about" $ \cache ->
        recallExports cache "thing-1.0" "Absent" `shouldReturn` Nothing

      it "keeps packages apart" $ \cache -> do
        let ops = declaring [((InTerms, OpName "<>"), Fixity RightAssoc 6)]
        storeExports cache "a-1.0" "M" ops
        storeExports cache "b-1.0" "M" mempty
        a <- recallExports cache "a-1.0" "M"
        b <- recallExports cache "b-1.0" "M"
        (a, b) `shouldBe` (Just ops, Just mempty)

      it "treats a different hash in the key as a different package"
        $ \cache -> do
          storeExports
            cache
            "thing-1.0-aaaa"
            "M"
            (declaring [((InTerms, OpName "!"), Fixity LeftAssoc 9)])
          recallExports cache "thing-1.0-bbbb" "M" `shouldReturn` Nothing

      it
        "round-trips the members of each name, a name without members among them"
        $ \cache -> do
          let exports =
                mempty
                  { exportsMembers =
                      Map.fromList
                        [ (OpName "Empty", Set.empty),
                          (OpName "NonEmpty", Set.fromList [(InTerms, OpName ":|")]),
                          ( OpName "Seq",
                            Set.fromList [(InTerms, OpName ":<|"), (InTerms, OpName ":|>")]
                          ),
                          (OpName "Tensor", Set.fromList [(InTypes, OpName "**")])
                        ]
                  }
          storeExports cache "thing-1.0" "M" exports
          recallExports cache "thing-1.0" "M" `shouldReturn` Just exports

      it
        "round-trips what it certainly brings in and the members of its types, by namespace"
        $ \cache -> do
          let exports =
                mempty
                  { exportsCertainNames =
                      Set.fromList
                        [ (InTypes, OpName "T"),
                          (InTerms, OpName "T"),
                          (InTerms, OpName ":|"),
                          (InTypes, OpName "Empty")
                        ],
                    exportsCertainMembers =
                      Map.fromList
                        [ (OpName "T", Set.fromList [(InTerms, OpName "T"), (InTypes, OpName "F")]),
                          (OpName "Empty", Set.empty)
                        ],
                    exportsMembers =
                      Map.fromList
                        [ (OpName "T", Set.fromList [(InTerms, OpName "T"), (InTypes, OpName "F")]),
                          (OpName "Empty", Set.empty)
                        ]
                  }
          storeExports cache "thing-1.0" "M" exports
          recallExports cache "thing-1.0" "M" `shouldReturn` Just exports

      it "round-trips the members of a name beyond its certain members"
        $ \cache -> do
          let exports =
                mempty
                  { exportsCertainNames =
                      Set.fromList
                        [(InTypes, OpName "T"), (InTerms, OpName "A")],
                    exportsCertainMembers =
                      Map.singleton
                        (OpName "T")
                        (Set.singleton (InTerms, OpName "A")),
                    exportsMembers =
                      Map.fromList
                        [ (OpName "T", Set.fromList [(InTerms, OpName "A"), (InTerms, OpName "B")]),
                          (OpName "U", Set.empty)
                        ]
                  }
          storeExports cache "thing-1.0" "M" exports
          recallExports cache "thing-1.0" "M" `shouldReturn` Just exports

      it "round-trips all of it at once" $ \cache -> do
        let exports =
              Exports
                { exportsFixities =
                    Map.singleton (InTerms, OpName "<+>") (Fixity LeftAssoc 6),
                  exportsUnknownFixities =
                    Map.singleton
                      (otherModule "Below" [])
                      (Set.singleton (InTerms, OpName "==>")),
                  exportsUnknownNames =
                    Set.fromList
                      [otherModule "Below" [], otherModule "Other" ["Further"]],
                  exportsCertainNames =
                    Set.fromList
                      [(InTerms, OpName "<+>"), (InTerms, OpName "==>")],
                  exportsCertainMembers = Map.empty,
                  exportsMembers =
                    Map.singleton
                      (OpName "T")
                      (Set.singleton (InTerms, OpName "A"))
                }
        storeExports cache "thing-1.0" "M" exports
        recallExports cache "thing-1.0" "M" `shouldReturn` Just exports

    describe "what the project's own modules say" $ do
      it "round-trips every kind of thing a summary holds" $ \cache -> do
        let summaries = Just (crowded :| [bare, unlisted])
        storeSummaries cache "m" "stamp" summaries
        recallSummaries cache "m" "stamp" `shouldReturn` Just summaries

      it "remembers a module none of whose configurations parsed" $ \cache -> do
        storeSummaries cache "m" "stamp" Nothing
        recallSummaries cache "m" "stamp" `shouldReturn` Just Nothing

      it "gives back nothing for what it was not read from" $ \cache -> do
        storeSummaries cache "m" "before" (Just (crowded :| []))
        recallSummaries cache "m" "after" `shouldReturn` Nothing

      it "keeps only what the latest text of a module said" $ \cache -> do
        storeSummaries cache "m" "before" (Just (crowded :| []))
        storeSummaries cache "m" "after" (Just (bare :| []))
        recallSummaries cache "m" "before" `shouldReturn` Nothing
        recallSummaries cache "m" "after"
          `shouldReturn` Just (Just (bare :| []))

      it "keeps modules apart" $ \cache -> do
        storeSummaries cache "m" "stamp" (Just (crowded :| []))
        recallSummaries cache "n" "stamp" `shouldReturn` Nothing

    describe "module names with dots" $
      it "files a deeply qualified module without confusion" $ \cache -> do
        storeExports
          cache
          "thing-1.0"
          "A.B.C.D"
          (declaring [((InTerms, OpName "%"), Fixity NoAssoc 5)])
        recallExports cache "thing-1.0" "A.B.C.D"
          `shouldReturn` Just
            (declaring [((InTerms, OpName "%"), Fixity NoAssoc 5)])

-- | A summary with something of every kind in it.
crowded :: ModuleSummary
crowded =
  ModuleSummary
    { summaryName = Just "M.N",
      summaryExports =
        Just
          [ ExportName InTerms Nothing (OpName "<+>"),
            ExportName InTerms Nothing (OpName "-"),
            ExportName InTerms (Just "Q") (OpName "<->"),
            ExportName InTypes Nothing (OpName ":|:"),
            ExportAll Nothing (OpName "T"),
            ExportAll (Just "Q") (OpName "U"),
            ExportSome Nothing (OpName "C") [OpName "method", OpName "F"],
            ExportSome (Just "Q") (OpName "V") [],
            ExportModule "Data.List"
          ],
      summaryImports =
        [ Import "Prelude" Nothing False "Prelude" Nothing,
          Import "Data.List" (Just "base") True "Q" Nothing,
          Import
            "Data.Map"
            Nothing
            False
            "Data.Map"
            ( Just
                ( False,
                  [ ImportedName InTerms (OpName "!"),
                    ImportedAll (OpName "Map"),
                    ImportedSome (OpName "NonEmpty") [OpName ":|", OpName "toList"]
                  ]
                )
            ),
          Import
            "Data.Set"
            (Just "this")
            False
            "S"
            ( Just
                ( True,
                  [ ImportedName InTerms (OpName "\\\\"),
                    ImportedName InTypes (OpName "Set")
                  ]
                )
            ),
          Import "Data.Void" Nothing False "Data.Void" (Just (False, []))
        ],
      summaryFixities =
        Map.fromList
          [ ((InTerms, OpName "<+>"), Fixity LeftAssoc 6),
            ((InTypes, OpName ":|:"), Fixity RightAssoc 5),
            ((InTerms, OpName "div"), Fixity NoAssoc 7)
          ],
      summaryNames =
        Set.fromList
          [ (InTerms, OpName "<+>"),
            (InTypes, OpName "T"),
            (InTerms, OpName "T"),
            (InTypes, OpName ":|:")
          ],
      summaryDeclaredMembers =
        Map.fromList
          [ (OpName "T", Set.fromList [(InTerms, OpName "A"), (InTerms, OpName ":|:")]),
            (OpName "C", Set.fromList [(InTerms, OpName "method"), (InTypes, OpName "F")]),
            (OpName "Empty", Set.empty)
          ],
      summaryListedMembers =
        Map.fromList
          [ (OpName "T", Set.singleton (InTerms, OpName "A")),
            (OpName "C", Set.fromList [(InTypes, OpName "**"), (InTerms, OpName "**")])
          ],
      summarySpliced = True
    }

-- | A summary with nothing in it, not even a name.
bare :: ModuleSummary
bare =
  ModuleSummary Nothing Nothing [] Map.empty Set.empty Map.empty Map.empty False

-- | One whose export list lists nothing, which is not the same as having
-- no export list.
unlisted :: ModuleSummary
unlisted = bare{summaryName = Just "M", summaryExports = Just []}

-- | What the compiler can see, and what it takes to stop believing it.
--
-- The database stands in for @ghc-pkg@ here: what is under test is that a
-- change to it is noticed, not what @ghc-pkg@ would have said about it.
database :: Spec
database = around withIsolatedCache $ do
  it "gives back what it was told, while the database sits still" $ \cache ->
    withDatabase $ \db -> do
      storeDatabases cache "ghc" (Installed [containers] [db])
      recallDatabases cache "ghc"
        `shouldReturn` Just (Installed [containers] [db])

  it "gives back nothing once a package has been registered" $ \cache ->
    withDatabase $ \db -> do
      storeDatabases cache "ghc" (Installed [containers] [db])
      writeFile (db </> "new-1.0.conf") ""
      recallDatabases cache "ghc" `shouldReturn` Nothing

  it "gives back nothing once the database is gone" $ \cache -> do
    db <- withDatabase pure
    storeDatabases cache "ghc" (Installed [containers] [db])
    recallDatabases cache "ghc" `shouldReturn` Nothing

  it "remembers nothing it has no way to stop believing" $ \cache -> do
    storeDatabases cache "ghc" (Installed [containers] [])
    recallDatabases cache "ghc" `shouldReturn` Nothing

  it "gives back nothing for a compiler it was not written for" $ \cache ->
    withDatabase $ \db -> do
      storeDatabases cache "one" (Installed [containers] [db])
      recallDatabases cache "two" `shouldReturn` Nothing

  it "gives it back under another plan's token" $ \_ ->
    withSystemTempDirectory "tilia-cache" $ \dir ->
      withDatabase $ \db -> do
        before' <- open dir (PlanToken "one")
        storeDatabases before' "ghc" (Installed [containers] [db])
        after' <- open dir (PlanToken "two")
        recallDatabases after' "ghc"
          `shouldReturn` Just (Installed [containers] [db])

  it "keeps one compiler's answer when another writes its own" $ \cache ->
    withDatabase $ \db -> do
      storeDatabases cache "one" (Installed [containers] [db])
      storeDatabases cache "two" (Installed [quiet] [db])
      recallDatabases cache "one"
        `shouldReturn` Just (Installed [containers] [db])
      recallDatabases cache "two" `shouldReturn` Just (Installed [quiet] [db])

  it "carries a package that exposes nothing" $ \cache ->
    withDatabase $ \db -> do
      storeDatabases cache "ghc" (Installed [containers, quiet] [db])
      recallDatabases cache "ghc"
        `shouldReturn` Just (Installed [containers, quiet] [db])

  it "carries what a package exposes that another one holds" $ \cache ->
    withDatabase $ \db -> do
      storeDatabases cache "ghc" (Installed [prim] [db])
      recallDatabases cache "ghc" `shouldReturn` Just (Installed [prim] [db])

  it "keeps the spaces in a path" $ \cache ->
    withSystemTempDirectory "tilia  db" $ \db -> do
      setModificationTime db =<< getModificationTime "/"
      let spaced = containers{ipImportDirs = ["/no where/containers  0.7"]}
      storeDatabases cache "ghc" (Installed [spaced] [db])
      recallDatabases cache "ghc" `shouldReturn` Just (Installed [spaced] [db])
  where
    containers =
      InstalledPackage
        { ipName = "containers",
          ipVersion = "0.7",
          ipId = "containers-0.7",
          ipDepends = ["base-4.21.0.0", "deepseq-1.5.0.0"],
          ipModules = ["Data.Map", "Data.Map.Strict", "Data.Set"],
          ipReexports = [],
          ipImportDirs = ["/nowhere/containers-0.7"]
        }
    prim =
      InstalledPackage
        { ipName = "ghc-prim",
          ipVersion = "0.13.1",
          ipId = "ghc-prim-0.13.1",
          ipDepends = ["ghc-internal-9.1201.0"],
          ipModules = [],
          ipReexports =
            [ ("GHC.Prim", "GHC.Internal.Prim"),
              ("GHC.Types", "GHC.Internal.Types")
            ],
          ipImportDirs = ["/nowhere/ghc-prim-0.13.1"]
        }
    quiet =
      InstalledPackage
        { ipName = "rts",
          ipVersion = "1.0",
          ipId = "",
          ipDepends = [],
          ipModules = [],
          ipReexports = [],
          ipImportDirs = []
        }

-- | A directory standing in for a package database, with a timestamp that
-- can be set rather than waited for.
withDatabase :: (FilePath -> IO a) -> IO a
withDatabase action =
  withSystemTempDirectory "tilia-db" $ \db -> do
    -- Something long ago, so that anything happening to the directory
    -- afterwards is a change whatever the clock's resolution.
    setModificationTime db =<< getModificationTime "/"
    action db

-- | What an answer that leaves names unsettled is tied to, and what it is
-- not.
tokens :: Spec
tokens = around (withSystemTempDirectory "tilia-cache") $ do
  it "does not offer an unread answer written under another token" $ \dir -> do
    before' <- open dir (PlanToken "one")
    storeExports before' "thing-1.0" "M" unreadable
    after' <- open dir (PlanToken "two")
    recallExports after' "thing-1.0" "M" `shouldReturn` Nothing

  it "does not offer one that names what it leaves unsettled either"
    $ \dir -> do
      before' <- open dir (PlanToken "one")
      storeExports
        before'
        "thing-1.0"
        "M"
        mempty
          { exportsUnknownFixities =
              Map.singleton
                (otherModule "Below" [])
                (Set.singleton (InTerms, OpName "==>"))
          }
      after' <- open dir (PlanToken "two")
      recallExports after' "thing-1.0" "M" `shouldReturn` Nothing

  it "replaces an unread answer once another plan reads the module" $ \dir -> do
    let read' = declaring [((InTerms, OpName "!"), Fixity LeftAssoc 9)]
    before' <- open dir (PlanToken "one")
    storeExports before' "thing-1.0" "M" unreadable
    after' <- open dir (PlanToken "two")
    storeExports after' "thing-1.0" "M" read'
    recallExports after' "thing-1.0" "M" `shouldReturn` Just read'

  it "still offers one written under the same token" $ \dir -> do
    before' <- open dir (PlanToken "one")
    storeExports before' "thing-1.0" "M" unreadable
    again <- open dir (PlanToken "one")
    recallExports again "thing-1.0" "M" `shouldReturn` Just unreadable

  it "keeps an answer that settles everything, whatever the token" $ \dir -> do
    let exports = declaring [((InTerms, OpName "<+>"), Fixity RightAssoc 6)]
    before' <- open dir (PlanToken "one")
    storeExports before' "thing-1.0" "M" exports
    after' <- open dir (PlanToken "two")
    recallExports after' "thing-1.0" "M" `shouldReturn` Just exports

-- | What a module that settles every name and declares these fixities
-- exports.
declaring :: [((Namespace, OpName), Fixity)] -> Exports
declaring fixities = mempty{exportsFixities = Map.fromList fixities}

-- | What a module exports where reading it gave up on the way down given.
stoppedAt :: ModuleChain -> Exports
stoppedAt chain = mempty{exportsUnknownNames = Set.singleton chain}

-- | Remember which modules a package holds, unless the cache gives back
-- something for it already.
storeModules ::
  -- | The cache.
  Cache t ->
  -- | The package.
  Text ->
  -- | Its modules.
  [Text] ->
  IO ()
storeModules cache package =
  void . withCachedModules cache package . pure . Just

-- | The modules the cache gives back for a package, if any.
recallModules ::
  -- | The cache.
  Cache t ->
  -- | The package.
  Text ->
  IO (Maybe [Text])
recallModules cache package = withCachedModules cache package (pure Nothing)

-- | Remember what a module exports, unless the cache gives back something
-- for it already.
storeExports ::
  -- | The cache.
  Cache 'WithPlanToken ->
  -- | The package the module belongs to.
  Text ->
  -- | The module.
  Text ->
  -- | What it exports.
  Exports ->
  IO ()
storeExports cache package modName =
  void . withCachedExports cache package modName . pure . Just

-- | What the cache gives back for what a module exports, if anything.
recallExports ::
  -- | The cache.
  Cache 'WithPlanToken ->
  -- | The package the module belongs to.
  Text ->
  -- | The module.
  Text ->
  IO (Maybe Exports)
recallExports cache package modName =
  withCachedExports cache package modName (pure Nothing)

-- | Remember what a project module's configurations say, unless the cache
-- gives back something for it already.
storeSummaries ::
  -- | The cache.
  Cache t ->
  -- | Which module.
  Text ->
  -- | What it was read from.
  Text ->
  -- | What its configurations say.
  Maybe (NonEmpty ModuleSummary) ->
  IO ()
storeSummaries cache key stamp =
  void . withCachedSummaries cache key stamp . pure

-- | What the cache gives back for what a project module's configurations
-- say, if anything.
recallSummaries ::
  -- | The cache.
  Cache t ->
  -- | Which module.
  Text ->
  -- | What it was read from.
  Text ->
  IO (Maybe (Maybe (NonEmpty ModuleSummary)))
recallSummaries cache key stamp = recalled (withCachedSummaries cache key stamp)

-- | Remember what a compiler can see, unless the cache gives back something
-- for it already.
storeDatabases ::
  -- | The cache.
  Cache t ->
  -- | The compiler.
  Text ->
  -- | What it can see.
  Installed ->
  IO ()
storeDatabases cache compiler = void . withCachedDatabases cache compiler . pure

-- | What the cache gives back for what a compiler can see, if anything.
recallDatabases ::
  -- | The cache.
  Cache t ->
  -- | The compiler.
  Text ->
  IO (Maybe Installed)
recallDatabases cache compiler = recalled (withCachedDatabases cache compiler)

-- | What a function that remembers what work gives back gives back without
-- the work, or 'Nothing' where it has nothing, in which case it remembers
-- nothing.
recalled :: (IO a -> IO a) -> IO (Maybe a)
recalled through =
  either (\Missed -> Nothing) Just <$> try (through (throwIO Missed))

-- | Raised by work a test wants the cache to answer for instead.
data Missed = Missed
  deriving (Show)

instance Exception Missed

-- | Give each test its own cache directory, so nothing leaks between them
-- or into the developer's real cache.
withIsolatedCache :: (Cache 'WithPlanToken -> IO ()) -> IO ()
withIsolatedCache action =
  withSystemTempDirectory
    "tilia-cache"
    (\dir -> open dir (PlanToken "plan") >>= action)

-- | Open a cache in a given directory, under a given token.
open :: FilePath -> PlanToken -> IO (Cache 'WithPlanToken)
open dir token =
  withEnvironment
    [("XDG_CACHE_HOME", dir)]
    (openCacheWithPlanToken (Do #useCache) token)
