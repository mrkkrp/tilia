{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | "Tilia.Fixity" resolves a module's operators exactly, given a function
-- that says what each imported module exports. This is that function, built
-- from what the project itself is compiled against.
module Tilia.Fixity.Plan
  ( Route (..),
    Resolver (..),
    newResolver,
    newResolverVia,
    newResolverWith,
    newResolverFrom,
    withReexports,
    scopeFor,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent (MVar, getNumCapabilities)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.DeepSeq (force)
import Control.Exception (bracket_, evaluate)
import Control.Monad (filterM, guard, join, mfilter)
import Data.Choice (Choice, fromBool, isTrue, pattern Do)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (asum, toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
  ( catMaybes,
    fromMaybe,
    isJust,
    isNothing,
    listToMaybe,
    mapMaybe,
  )
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (for)
import GHC.Hs (HsModule)
import GHC.Hs.Extension (GhcPs)
import GHC.LanguageExtensions.Type (Extension (Cpp, ImplicitPrelude))
import System.Directory (canonicalizePath, doesFileExist)
import System.FilePath (takeDirectory, (</>))

import Tilia.Cabal.Package
  ( BranchSections (..),
    ComponentSection (..),
    Kind (Lib),
    PackageReader,
    conditionValues,
    declaredModules,
    moduleExtensions,
    modulesOf,
    newPackageReader,
    packageComponents,
    packageOf,
    readPackageDescription,
    renamedModules,
    sourceDirsOf,
  )
import Tilia.Cabal.Plan
import Tilia.Cabal.Project (cabalFilesIn)
import Tilia.Cpp.Directives
  ( branchLeaves,
    coveringLeaves,
    includes,
    withIncluded,
    withoutRuledOut,
  )
import Tilia.Cpp.Expansion (cppExpansion)
import Tilia.Cpp.Macros (Macros (..))
import Tilia.Fixity
import Tilia.Fixity.Archive
  ( Archive (..),
    InArchive (..),
    haskellIn,
    moduleEndings,
    moduleIn,
    pathOfModule,
    readArchive,
    writtenForHsc,
  )
import Tilia.Fixity.Cabal (packageModules)
import Tilia.Fixity.Cache
import Tilia.Fixity.HiFile (HiFile, primopFixities)
import Tilia.Fixity.Interface
import Tilia.Fixity.PackageDb
import Tilia.Memo (Flights, memoized, newFlights, newMemo)
import Tilia.Parser
import Tilia.Pragma (Defaults (..), effectiveExtensions)
import Tilia.Utils
  ( byteOrderMark,
    inParallel,
    pathUnder,
    quietly,
    readUtf8File,
    sha256Of,
    sha256OfFile,
    tshow,
  )

----------------------------------------------------------------------------
-- Resolving

-- | Where a module's fixities can be read from.
data Route
  = -- | The compiled interface the global or user package database points
    -- at. Cheap, and authoritative where it exists, since it is the
    -- compiler's own account of what it settled on.
    FromInterface
  | -- | The module's source, out of the package's tarball in Cabal's
    -- package cache. Slower, and the only route for a package outside
    -- those databases, such as every one Cabal builds into its store.
    FromSource
  deriving (Eq, Show)

-- | What can be asked about a module, once a plan says where to look.
newtype Resolver = Resolver
  { -- | What reading a module established about the names it exports, as
    -- the file at the canonical path given, where it is one of the
    -- project's own, imports it with the package and module 'importedFrom'
    -- gives.
    askModule :: Maybe FilePath -> (Maybe Text, Text) -> IO Established
  }

-- | Where the module an import names is read from.
data Whereabouts
  = -- | One of the project's own modules, by its name, in the file given.
    Home Text FilePath
  | -- | A module of a package the project depends on, of the package
    -- given, or of the first to hold a module of its name where none is
    -- given, by its name.
    Elsewhere (Maybe Text) Text

-- | Build a new 'Resolver' for the project in the current directory.
--
-- Answers are remembered on disk between runs by "Tilia.Fixity.Cache", so a
-- package is decompressed and parsed once per machine rather than once per
-- file.
newResolver :: BuildPlan -> IO Resolver
newResolver plan = do
  packageReader <-
    newPackageReader (plannedCompiler plan) (plannedFlags plan) []
  newResolverVia
    (Do #useCache)
    [FromInterface, FromSource]
    packageReader
    "."
    plan

-- | 'newResolver', restricted to the routes given.
newResolverVia ::
  -- | Whether to use the cache.
  Choice "useCache" ->
  -- | Which readings to try, in order.
  [Route] ->
  -- | What the package of each of the project's own modules puts in force.
  PackageReader ->
  -- | The project the plan is for.
  FilePath ->
  -- | The build plan to use.
  BuildPlan ->
  IO Resolver
newResolverVia caching routes packageReader projectDir plan = do
  cache <- openCache caching =<< tokenForBuildPlan plan
  tarballs <-
    if FromSource `elem` routes
      then plannedTarballs projectDir plan
      else pure []
  installed <- getInstalledPackages cache
  newResolverWith routes cache installed tarballs packageReader plan

-- | 'newResolverVia', given what it would find out from the machine.
newResolverWith ::
  -- | Which readings to try, in order.
  [Route] ->
  -- | Where to remember answers between runs.
  Cache ->
  -- | Every package the compiler can see.
  [InstalledPackage] ->
  -- | Every planned package that might have a tarball, and where it would
  -- be.
  [(PlanPackage, FilePath)] ->
  -- | What the package of each of the project's own modules puts in force.
  PackageReader ->
  -- | The build plan to use.
  BuildPlan ->
  IO Resolver
newResolverWith routes cache everything tarballs packageReader plan = do
  let planned = Set.fromList [(ppName p, ppVersion p) | p <- bpPackages plan]
      installed =
        [i | i <- everything, Set.member (ipName i, ipVersion i) planned]
  index <- buildModuleIndex cache installed tarballs
  let interfaces = interfaceIndex installed
      holding = Map.unionWith (<>) interfaces index
      reexported =
        Map.fromListWith
          (flip (<>))
          [ (visible, [(ipName i, original)])
          | i <- installed,
            (visible, original) <- ipReexports i
          ]
      inPlan (package, modName) =
        isJust (heldBy package modName holding)
          || isJust (heldBy package modName reexported)
  importable <- localModules inPlan plan
  flights <- newFlights
  answersRead <- newMemo
  extensionsRead <- newMemo
  archivesRead <- newMemo
  reading <- newQSem =<< getNumCapabilities
  interfaceOf <- interfaceMemo flights $ \(package, modName) ->
    case heldBy package modName interfaces of
      Nothing -> pure Nothing
      Just (_, (_, path)) ->
        bracket_ (waitQSem reading) (signalQSem reading) $
          readInterface modName path
  let generated = generatedModules plan
      holder modName = fst <$> heldBy Nothing modName holding
      -- The stand-in is what 'withReexports' makes of a module it is in the
      -- middle of reading.
      reach visiting local target
        | key `Set.member` visiting = pure mempty
        | otherwise =
            memoized flights answersRead mempty key $
              resolveModule (Set.insert key visiting) found
        where
          -- The first package to hold a module is named, so that the
          -- module is read once however it is reached. A module no package
          -- of the plan holds is one of the project's own libraries, which
          -- the plan builds its dependencies against.
          found = case local target of
            Elsewhere package modName
              | not (inPlan (package, modName)) ->
                  importable Nothing (package, modName)
            Elsewhere Nothing modName -> Elsewhere (holder modName) modName
            whereabouts -> whereabouts
          key = case found of
            Home _ path -> T.pack path
            Elsewhere package modName -> keyOf package modName
      resolveModule visiting = \case
        Home modName path
          | writtenForHsc path -> pure mempty
          | otherwise ->
              readUtf8File path >>= \case
                Nothing -> pure unreadable
                Just source -> do
                  (text, unread) <-
                    withIncluded
                      nextTo
                      path
                      (haskellIn path (snd (byteOrderMark source)))
                  fromSummaries
                    (reach visiting (importable (Just path)))
                    modName
                    =<< summariesOf (Left path) modName unread text
        Elsewhere package modName
          | Just (owner, original) <- heldBy package modName reexported,
            isNothing (heldBy package modName interfaces) ->
              reach visiting (fromDependency owner) (Nothing, original)
          | otherwise -> answered <$> firstAnswer (fmap taking routes)
          where
            -- A dependency's import is of its own package's module where
            -- it has one, and never of the project's.
            fromDependency owner (named, imported) =
              Elsewhere
                ( mfilter (/= "this") named
                    <|> (owner <$ heldBy (Just owner) imported holding)
                )
                imported

            taking = \case
              FromInterface -> viaInterface
              FromSource -> viaArchive

            -- A route that read some of the module is kept in case no later
            -- one reads all of it.
            firstAnswer = go Nothing
              where
                go partial [] = pure (fromMaybe unreadable partial)
                go partial (route : rest) =
                  route >>= \case
                    Just established
                      | settlesEverything established -> pure established
                      | established /= unreadable ->
                          go (partial <|> Just established) rest
                    _ -> go partial rest

            viaInterface = case heldBy package modName interfaces of
              Nothing -> pure Nothing
              Just (_, (key, _)) ->
                throughCache key $
                  Just <$> fromInterface interfaceOf (package, modName)

            viaArchive = case heldBy package modName index of
              Nothing -> pure Nothing
              Just (owner, held@(key, tarball)) ->
                throughCache key $
                  fromSource
                    moduleInArchive
                    (summariesOf (Right held))
                    (reach visiting (fromDependency owner))
                    tarball
                    modName

            answered established
              | settlesEverything established = established
              | Set.member modName generated =
                  established
                    { establishedFixities = Map.empty,
                      establishedUnsettled = Map.empty,
                      establishedUntold = Set.empty
                    }
              | otherwise = established
            throughCache key =
              recalled
                (cachedEstablished cache key modName)
                (storeEstablished cache key modName)
      summariesOf found modName unread text =
        extensionsOf found modName >>= \case
          Nothing -> pure Nothing
          Just extensions -> do
            let summarized =
                  evaluate . force $
                    configurationsOf
                      (macrosOf plan)
                      extensions
                      modName
                      unread
                      text
                stamp =
                  digestOf . T.intercalate "\n" $
                    [tshow extensions, macrosRead, text]
            case found of
              Right _ -> summarized
              Left path -> do
                let key = digestOf (T.pack path)
                join
                  <$> recalled
                    (cachedSummaries cache key stamp)
                    (storeSummaries cache key stamp)
                    (Just <$> summarized)
      macrosRead = tshow (macrosOf plan)
      extensionsOf found modName = case found of
        Left path -> either (const Nothing) Just <$> packageReader path
        Right (key, tarball) ->
          fmap ($ modName)
            <$> memoized
              flights
              extensionsRead
              Nothing
              key
              ( fmap moduleExtensions . (archiveCabal =<<)
                  <$> archiveOf tarball
              )
      archiveOf tarball =
        memoized
          flights
          archivesRead
          Nothing
          (T.pack tarball)
          (readArchive tarball)
      moduleInArchive tarball modName =
        (moduleIn modName =<<) <$> archiveOf tarball
  pure Resolver{askModule = reach Set.empty . importable}

-- | The file a name stands for next to the file given, by its canonical
-- path, and what it holds, where there is one.
nextTo ::
  -- | The file.
  FilePath ->
  -- | The name.
  FilePath ->
  IO (Maybe (FilePath, Text))
nextTo including name =
  readUtf8File file >>= \case
    Nothing -> pure Nothing
    Just text -> Just . (,text) <$> canonicalizePath file
  where
    file = takeDirectory including </> name

-- | A module's interface, read once, with the primops' fixities standing
-- in for that of @GHC.Prim@, which has no file.
interfaceMemo ::
  -- | Who is working out what, across the resolver's tables.
  MVar Flights ->
  -- | How to read the interface of a module, given as 'importedFrom' gives
  -- it.
  ((Maybe Text, Text) -> IO (Maybe Interface)) ->
  IO ((Maybe Text, Text) -> IO (Maybe Interface))
interfaceMemo flights read' = do
  interfacesRead <- newMemo
  pure $ \target@(package, modName) ->
    memoized flights interfacesRead Nothing (keyOf package modName) $
      case Map.lookup modName primopFixities of
        Just declared -> pure (Just (asInterface declared))
        Nothing -> read' target

-- | The key a module of a package, or of whichever package holds one of
-- its name where none is given, is remembered under.
keyOf ::
  -- | The package.
  Maybe Text ->
  -- | The module.
  Text ->
  Text
keyOf package modName = maybe modName (<> ":" <> modName) package

-- | What the package given holds under a module's name, or the first
-- package to hold one where none is given, with the package.
heldBy ::
  -- | The package.
  Maybe Text ->
  -- | The module.
  Text ->
  -- | What each package holds under each name, by name, the packages in
  -- the order they are taken in.
  Map Text [(Text, a)] ->
  Maybe (Text, a)
heldBy package modName held = do
  holders <- Map.lookup modName held
  maybe (listToMaybe holders) (\p -> (p,) <$> lookup p holders) package

-- | A 'Resolver' that reads every module out of the interface given for it,
-- for a program that has compiled the project and holds its interfaces.
newResolverFrom :: (Text -> IO (Maybe HiFile)) -> IO Resolver
newResolverFrom given = do
  flights <- newFlights
  answersRead <- newMemo
  interfaceOf <- interfaceMemo flights $ \(_, modName) ->
    (either (const Nothing) Just . fromHiFile modName =<<) <$> given modName
  pure
    Resolver
      { askModule = \_ (_, modName) ->
          memoized flights answersRead unreadable modName $
            fromInterface interfaceOf (Nothing, modName)
      }

-- | Work out what a module can see, using a resolver to reach its imports.
--
-- This is the join between the pure half of "Tilia.Fixity" and the half
-- that touches the disk: the imports are resolved first, and the scope is
-- then computed from the answers. Note that a name an import leaves
-- unsettled stays unsettled, which is what lets 'Tilia.Fixity.lookupFixity'
-- distinguish a conclusion from a guess.
scopeFor ::
  -- | What can be asked about the modules it imports.
  Resolver ->
  -- | The canonical path of the module, where it is one of the project's
  -- own.
  Maybe FilePath ->
  -- | Whether @ImplicitPrelude@ is on, which the module's own pragmas
  -- and its package's @default-extensions@ decide between them.
  Choice "implicitPrelude" ->
  -- | The configurations of the module whose scope is wanted, already
  -- parsed.
  NonEmpty (HsModule GhcPs) ->
  -- | Everything that module can see, and what it could not find out.
  IO Scope
scopeFor resolver importer implicitPrelude configurations = do
  let imports = moduleImports implicitPrelude configurations
      asked = askModule resolver importer
  answers <-
    inParallel
      (\m -> (m,) <$> asked m)
      (fmap importedFrom imports)
  let table = Map.fromList answers
  pure $
    resolveScope
      implicitPrelude
      (\m -> Map.findWithDefault unreadable m table)
      configurations

-- | Which packages and tarballs hold each module.
buildModuleIndex ::
  -- | Where to remember each package's module list.
  Cache ->
  -- | What the compiler says is installed. Empty if @ghc-pkg@ could not be
  -- run, in which case every package falls back to its @.cabal@ file.
  [InstalledPackage] ->
  -- | Every package that might have a tarball, and where it would be.
  [(PlanPackage, FilePath)] ->
  -- | For each module, each package that holds it, in the order given, by
  -- name, with the package as a cache key and the tarball holding its
  -- source.
  IO (Map Text [(Text, (Text, FilePath))])
buildModuleIndex cache installed tarballs =
  Map.fromListWith (flip (<>)) . concat <$> traverse one tarballs
  where
    byNameVersion =
      Map.fromList [((ipName i, ipVersion i), ipModules i) | i <- installed]
    one (p, tarball) = do
      let key = cacheKey p
      let exposed = Map.lookup (ppName p, ppVersion p) byNameVersion
      held <- fromCabalFile cache tarball p
      pure
        [ (m, [(ppName p, (key, tarball))])
        | m <- concat (catMaybes [exposed, held])
        ]

-- | Where each installed module's compiled interface is, for each package
-- that holds one, by name, with a cache key for the directory it is in.
interfaceIndex :: [InstalledPackage] -> Map Text [(Text, (Text, FilePath))]
interfaceIndex installed =
  Map.fromListWith
    (flip (<>))
    [ (m, [(ipName i, (key, dir </> pathOfModule m <> ".hi"))])
    | i <- installed,
      dir <- ipImportDirs i,
      -- Bound out here so that the directory is hashed once rather than
      -- once for each of the modules found in it.
      let key = keyFor dir,
      m <- ipModules i
    ]
  where
    keyFor dir = "interface-" <> digestOf (T.pack dir)

-- | A name for some text, short enough to file something under.
digestOf :: Text -> Text
digestOf = T.take 24 . sha256Of

-- | Present a fixity map as an 'Interface'.
asInterface :: Fixities -> Interface
asInterface fixities =
  Interface
    { interfaceDeclares = fixities,
      interfaceReexports = [],
      interfaceMembers = Map.empty,
      interfaceExports = Nothing
    }

-- | What a compiled interface says a module exports, with the fixities of
-- what it passes on read from where each is declared.
fromInterface ::
  -- | A module's interface, if it has one, given as 'importedFrom' gives
  -- the module.
  ((Maybe Text, Text) -> IO (Maybe Interface)) ->
  -- | The module to read, as 'importedFrom' gives it.
  (Maybe Text, Text) ->
  IO Established
fromInterface interfaceOf target =
  interfaceOf target >>= \case
    Nothing -> pure unreadable
    Just iface -> do
      declarers <-
        inParallel
          asked
          (distinct [m | (m, _, _) <- interfaceReexports iface])
      let declarer m = join (lookup m declarers)
      pure
        Established
          { establishedFixities =
              Map.union (interfaceDeclares iface) . Map.fromList $
                [ ((namespace, op), fixity)
                | (m, namespace, op) <- interfaceReexports iface,
                  Just declared <- [declarer m],
                  Just fixity <-
                    [Map.lookup (namespace, op) (interfaceDeclares declared)]
                ],
            establishedUnsettled =
              Map.fromListWith
                Set.union
                [ ([m], Set.singleton (namespace, op))
                | (m, namespace, op) <- interfaceReexports iface,
                  Nothing <- [declarer m]
                ],
            establishedUntold = Set.empty,
            establishedCertain = fromMaybe mempty (interfaceExports iface),
            establishedMembers = interfaceMembers iface
          }
  where
    asked m = do
      interface <- interfaceOf (Nothing, m)
      pure (m, interface)
    distinct = Map.keys . Map.fromList . fmap (,())

-- | A package's module list from the @.cabal@ file in its tarball.
fromCabalFile ::
  -- | Where to remember the answer.
  Cache ->
  -- | The tarball to read the @.cabal@ file out of.
  FilePath ->
  -- | The package it belongs to, consulted for the hash to verify against.
  PlanPackage ->
  -- | The modules it holds, or 'Nothing' if the tarball is absent, fails
  -- verification, or holds no @.cabal@ file.
  IO (Maybe [Text])
fromCabalFile cache tarball p =
  recalled (cachedModules cache key) (storeModules cache key) $
    verified p tarball >>= \case
      False -> pure Nothing
      True -> packageModules tarball
  where
    key = cacheKey p

-- | Does the tarball hash to what the plan says it should?
verified :: PlanPackage -> FilePath -> IO Bool
verified p tarball = case sourceHashOf p of
  Nothing -> pure True
  Just expected ->
    quietly False $ do
      actual <- sha256OfFile tarball
      pure (actual == T.toLower expected)

-- | Read what a module exports out of a tarball, following re-exports.
fromSource ::
  -- | What a tarball holds for a module.
  (FilePath -> Text -> IO (Maybe InArchive)) ->
  -- | What each configuration of a module says, given its name, whether
  -- it includes a file that was not read, and its text.
  ( Text ->
    Choice "includesUnread" ->
    Text ->
    IO (Maybe (NonEmpty ModuleSummary))
  ) ->
  -- | How to reach another module, given as 'importedFrom' gives it, for
  -- chasing re-exports. This is the resolver tied back on itself, with the
  -- visiting set already extended.
  ((Maybe Text, Text) -> IO Established) ->
  -- | The tarball holding this module's source.
  FilePath ->
  -- | The module to read.
  Text ->
  -- | What reading it established, or 'Nothing' if there is no archive to
  -- read it from.
  IO (Maybe Established)
fromSource moduleInArchive summariesOf reach tarball modName =
  doesFileExist tarball >>= \case
    False -> pure Nothing
    True ->
      fmap Just $
        moduleInArchive tarball modName >>= \case
          Nothing -> pure unreadable
          Just ForHsc -> pure mempty
          Just (Haskell source unread) ->
            fromSummaries reach modName =<< summariesOf modName unread source

-- | What a module exports, out of what each of its configurations says.
fromSummaries ::
  -- | How to reach another module, given as 'importedFrom' gives it, for
  -- chasing re-exports. This is the resolver tied back on itself, with the
  -- visiting set already extended.
  ((Maybe Text, Text) -> IO Established) ->
  -- | The name the module was looked up under.
  Text ->
  -- | What each configuration of it says, or 'Nothing' where none of them
  -- parses.
  Maybe (NonEmpty ModuleSummary) ->
  IO Established
fromSummaries reach modName = \case
  Nothing -> pure unreadable
  Just summaries ->
    agreeing <$> traverse (withReexports reach modName) summaries

-- | One answer from every configuration of a module that counts.
--
-- A module may declare a fixity in one configuration and a different one, or
-- none, which is infixl 9, in another. Which of them holds depends on how the
-- module is compiled, which is not ours to decide, so disagreement leaves
-- the name unsettled.
-- Agreement across the ones that count is an answer, and a stronger one
-- than the blanked text could give.
--
-- A configuration that leaves names unsettled is passed over where another
-- settles every name, because almost every one of those is a branch meant
-- for a different platform. Where none does, every configuration counts,
-- and a name any of them leaves unsettled stays unsettled. The members of a
-- name are those any configuration gives it, passed over or not, as they
-- bound what a @T(..)@ may bring in.
agreeing :: NonEmpty Established -> Established
agreeing answers =
  settledOnly
    Established
      { establishedFixities = Map.mapMaybe sole declared,
        establishedUnsettled =
          Map.unionsWith
            Set.union
            ( maybe
                Map.empty
                (Map.singleton [])
                disagreed
                : fmap establishedUnsettled (toList counted)
            ),
        establishedUntold = foldMap establishedUntold counted,
        establishedCertain = foldr1 inEvery (fmap establishedCertain counted),
        establishedMembers =
          Map.unionsWith Set.union (fmap establishedMembers answers)
      }
  where
    counted =
      fromMaybe answers $
        NE.nonEmpty (NE.filter settlesEverything answers)
    declared =
      Map.unionsWith
        (<>)
        [ Map.map pure (Map.union (establishedFixities a) (defaulted a))
        | a <- toList counted
        ]
    defaulted a =
      Map.fromSet
        (const defaultFixity)
        ( Set.filter
            (null . unsettledThrough a)
            (Set.intersection fixed (certainNames (establishedCertain a)))
        )
    fixed = foldMap (Map.keysSet . establishedFixities) counted
    sole (fixity :| rest) =
      if all (== fixity) rest then Just fixity else Nothing
    disagreed = inhabited (Map.keysSet (Map.filter (isNothing . sole) declared))
    inEvery a b =
      Certain
        { certainNames = Set.intersection (certainNames a) (certainNames b),
          certainMembers =
            Map.intersectionWith
              Set.intersection
              (certainMembers a)
              (certainMembers b)
        }

-- | Where each module the file at the canonical path given, where it is one
-- of the project's own, imports is, given as 'importedFrom' gives it.
--
-- A module of the component with the source directory nearest above the
-- file comes before any library's, as GHC looks in a component's own
-- source directories before the packages it depends on. Components whose
-- directories are as near count together, and a name their @mixins@ give
-- a library's module stands for that module, the project's own libraries
-- included. Each component is taken as a build on this machine configures
-- it, unless only a build elsewhere compiles the file, which takes it with
-- what every branch declares, as does a module no package of the plan
-- holds. An import naming a package other than the project's own leaves
-- them all out.
localModules ::
  -- | Whether a package of the plan holds a module, given as 'importedFrom'
  -- gives it.
  ((Maybe Text, Text) -> Bool) ->
  -- | The plan.
  BuildPlan ->
  IO (Maybe FilePath -> (Maybe Text, Text) -> Whereabouts)
localModules inPlan plan = do
  (declared, built, named) <-
    mconcat
      <$> traverse forPackage (nubOrd (concatMap directoryOf (bpPackages plan)))
  let elsewhere = Set.difference (filesOf declared) (filesOf built)
      filesOf components =
        Set.fromList
          [path | (_, _, modules) <- components, (_, Home _ path) <- modules]
      viewOf components =
        let libraries =
              firstOf
                [ held
                | (Lib, _, modules) <- components,
                  held@(_, Home _ _) <- modules
                ]
            renamed = \case
              Elsewhere (Just package) original
                | Set.member package own,
                  Just found <- Map.lookup original libraries ->
                    found
              whereabouts -> whereabouts
         in ( [ (kind, dirs, renamed <$> firstOf modules)
              | (kind, dirs, modules) <- components
              ],
              libraries
            )
      firstOf = Map.fromListWith (\_ first' -> first')
      ofBuild = viewOf built
      ofEvery = viewOf declared
      own = Set.fromList ("this" : named)
  pure $ \importer ->
    let within (components, libraries) =
          let covering =
                [ (length rest, modules)
                | Just file <- [importer],
                  (_, dirs, modules) <- components,
                  Just rest <- fmap (`pathUnder` file) dirs
                ]
              holding =
                [ modules
                | (n, modules) <- covering,
                  all ((n <=) . fst) covering
                ]
           in \modName ->
                asum (fmap (Map.lookup modName) holding)
                  <|> Map.lookup modName libraries
        inBuild = within ofBuild
        inEvery = within ofEvery
        found target@(_, modName)
          | any (`Set.member` elsewhere) importer = inEvery modName
          | otherwise =
              inBuild modName
                <|> (inEvery modName <* guard (not (inPlan target)))
     in \target@(package, modName) ->
          case found target of
            Just whereabouts | all (`Set.member` own) package -> whereabouts
            _ -> Elsewhere (mfilter (/= "this") package) modName
  where
    directoryOf p = case ppSource p of
      LocalPackage dir -> [dir]
      CheckedOut dir -> [dir]
      _ -> []
    forPackage dir = quietly mempty $ do
      cabalFilesIn dir >>= \case
        [] -> pure mempty
        (cabalFile : _) ->
          readPackageDescription cabalFile >>= \case
            Left _ -> pure mempty
            Right described -> do
              valueOf <-
                conditionValues
                  (pure (plannedCompiler plan))
                  ( Map.findWithDefault
                      mempty
                      (packageOf described)
                      (plannedFlags plan)
                  )
                  described
              let components = packageComponents described
              (,,)
                <$> for
                  components
                  ( \(kind, _, branches) ->
                      component
                        dir
                        kind
                        (declaredModules branches)
                        ( concatMap
                            (renamedModules . sectionInfo . ownSection)
                            branches
                        )
                  )
                <*> for
                  [ (kind, builtSection b valueOf)
                  | (kind, _, b : _) <- components
                  ]
                  ( \(kind, section) ->
                      component
                        dir
                        kind
                        [ (d, modulesOf section)
                        | d <- sourceDirsOf (sectionInfo section)
                        ]
                        (renamedModules (sectionInfo section))
                  )
                <*> pure [packageOf described]
    component dir kind sources renamed = do
      placed <- for sources $ \(d, modules) -> do
        root <- canonicalizePath (dir </> d)
        (root,) . concat <$> traverse (locate root) modules
      pure
        ( kind,
          fmap fst placed,
          concatMap snd placed
            <> [ (m, Elsewhere (Just package) original)
               | (m, (package, original)) <- renamed
               ]
        )
    locate root (m, unwritten) = do
      found <-
        filterM doesFileExist [root </> unwritten <> e | e <- moduleEndings]
      pure [(m, Home m path) | path <- take 1 found]

-- | What a module exports, out of what it declares and what its imports
-- bring in.
withReexports ::
  -- | How to reach another module, given as 'importedFrom' gives it, for
  -- names this one only passes on.
  ((Maybe Text, Text) -> IO Established) ->
  -- | The name this module was looked up under.
  Text ->
  -- | The module.
  ModuleSummary ->
  IO Established
withReexports reach modName summary =
  case summaryExports summary of
    Nothing -> pure own
    Just items -> do
      listed <-
        reached $ \i ->
          any (suppliedBy i) (concatMap named items)
            || importAlias i `elem` [m | ExportModule m <- items]
      let reexported =
            Map.fromList
              [ ((qualifier, parent), membersFrom listed qualifier parent)
              | ExportAll qualifier parent <- items,
                not (ownQualifier qualifier && Map.member parent declared)
              ]
          members =
            [ (qualifier, kid)
            | ((qualifier, _), Just kids) <- Map.toList reexported,
              kid <- Set.toList kids,
              not (local qualifier (snd kid))
            ]
      more <- reached $ \i ->
        Map.notMember (importedFrom i) listed && any (suppliedBy i) members
      let answers = Map.union listed more
          parts = fmap (exported answers reexported) items
      pure . together $
        mempty
          { establishedFixities =
              Map.restrictKeys
                (summaryFixities summary)
                ( foldMap
                    (certainNames . establishedCertain . snd)
                    ( filter
                        (ownQualifier . writtenUnder . fst)
                        (zip items parts)
                    )
                ),
            establishedMembers = summaryListedMembers summary
          }
          : parts
  where
    imports = summaryImports summary
    declared = summaryDeclaredMembers summary
    defined =
      Set.map snd (summaryNames summary)
        <> Set.map snd (Map.keysSet (summaryFixities summary))
    ownQualifier = all (`elem` (modName : toList (summaryName summary)))
    local qualifier op = ownQualifier qualifier && Set.member op defined
    writtenUnder = \case
      ExportName _ qualifier _ -> qualifier
      ExportAll qualifier _ -> qualifier
      ExportSome qualifier _ _ -> qualifier
      ExportModule m -> Just m
    own =
      mempty
        { establishedFixities = summaryFixities summary,
          establishedUntold = Set.fromList [[] | summarySpliced summary],
          establishedCertain = Certain (summaryNames summary) declared,
          establishedMembers = declared
        }
    reached wanted =
      Map.fromList
        <$> traverse
          (\m -> (m,) <$> reach m)
          (Set.toList (Set.fromList [importedFrom i | i <- imports, wanted i]))
    suppliedBy i (qualifier, name) = maySupply Map.empty qualifier name i
    named = \case
      ExportName namespace qualifier op ->
        [(qualifier, (namespace, op)) | not (local qualifier op)]
      ExportAll qualifier parent ->
        [(qualifier, (InTypes, parent)) | not (local qualifier parent)]
      ExportSome qualifier parent kids ->
        [(qualifier, (InTypes, parent)) | not (local qualifier parent)]
          <> [ (qualifier, (namespace, kid))
             | kid <- kids,
               not (local qualifier kid),
               namespace <- [InTypes, InTerms]
             ]
      ExportModule _ -> []

    exported answers reexported = \case
      ExportName namespace qualifier op ->
        settled answers True qualifier (namespace, op)
          <> mempty
            { establishedUnsettled =
                Map.fromList
                  [ ([], Set.singleton (namespace, op))
                  | unseen answers qualifier (namespace, op)
                  ]
            }
          <> certainly (Set.singleton (namespace, op)) Map.empty
      ExportAll qualifier parent
        | ownQualifier qualifier,
          Just kids <- Map.lookup parent declared ->
            withMembers parent kids
        | otherwise ->
            let found = settled answers True qualifier (InTypes, parent)
                kids =
                  Map.findWithDefault Nothing (qualifier, parent) reexported
             in found
                  <> mempty
                    { establishedUntold =
                        Map.keysSet (establishedUnsettled found)
                    }
                  <> untoldIf (unseen answers qualifier (InTypes, parent))
                  <> foldMap
                    (member answers qualifier parent)
                    (foldMap (Set.toList . Set.map snd) kids)
                  <> case kids of
                    Nothing ->
                      certainly (Set.singleton (InTypes, parent)) Map.empty
                    Just known ->
                      withMembers
                        parent
                        (certainMembersOf answers qualifier parent)
                        <> mempty
                          { establishedMembers = Map.singleton parent known
                          }
      ExportSome qualifier parent kids ->
        settled answers True qualifier (InTypes, parent)
          <> untoldIf (unseen answers qualifier (InTypes, parent))
          <> foldMap (member answers qualifier parent) kids
          <> withMembers
            parent
            ( Set.filter
                ((`elem` kids) . snd)
                ( fromMaybe
                    (certainMembersOf answers qualifier parent)
                    ( guard (ownQualifier qualifier)
                        *> Map.lookup parent declared
                    )
                )
                <> Set.fromList
                  [ (InTerms, kid)
                  | ownQualifier qualifier,
                    kid <- kids,
                    Set.member (InTerms, kid) (summaryNames summary)
                  ]
            )
      ExportModule m ->
        (if Just m == summaryName summary || m == modName then own else mempty)
          <> foldMap
            (uncurry (whole answers m))
            ( [ (i, Nothing)
              | i <- imports,
                not (importQualified i),
                importAlias i == m
              ]
                <> [ (i, Just j)
                   | j <- imports,
                     importQualified j,
                     importAlias j == m,
                     i <- imports,
                     not (importQualified i),
                     importedFrom i == importedFrom j
                   ]
            )

    unseen answers qualifier name@(_, op) =
      not (local qualifier op)
        && and
          [ not (certainlyExports established name i)
              && null (unsettledThrough established name)
          | (i, established) <- candidates answers qualifier name
          ]
    untoldIf b = mempty{establishedUntold = Set.fromList [[] | b]}

    certainly names members = mempty{establishedCertain = Certain names members}
    withMembers parent kids =
      certainly (Set.insert (InTypes, parent) kids) (Map.singleton parent kids)
    member answers qualifier parent kid
      | local qualifier kid = mempty
      | otherwise =
          case [ (i, established, certainKids)
               | (i, established) <-
                   candidates answers qualifier (InTypes, parent),
                 decides established (InTypes, parent) i,
                 let certainKids =
                       Set.filter
                         ( \name ->
                             snd name == kid
                               && certainlyBrings
                                 (establishedMembers established)
                                 name
                                 i
                         )
                         ( Map.findWithDefault
                             Set.empty
                             parent
                             (certainMembers (establishedCertain established))
                         ),
                 not (Set.null certainKids)
               ] of
            (i, established, certainKids) : _ ->
              foldMap (from [(i, established)]) certainKids
            [] ->
              foldMap
                ( \namespace ->
                    settled answers False qualifier (namespace, kid)
                )
                [InTypes, InTerms]

    candidates answers qualifier name =
      [ (i, established)
      | i <- imports,
        Just established <- [Map.lookup (importedFrom i) answers],
        maySupply (establishedMembers established) qualifier name i
      ]

    settled answers certain qualifier name@(_, op)
      | local qualifier op = mempty
      | otherwise = case [ (i, established)
                         | certain,
                           (i, established) <- found,
                           decides established name i
                         ] of
          decider : _ -> from [decider] name
          [] -> from found name
      where
        found = candidates answers qualifier name

    from imported name =
      case [ importModule i : chain
           | (i, established) <- imported,
             chain <- unsettledThrough established name
           ] of
        [] ->
          mempty
            { establishedFixities =
                Map.fromList
                  ( take
                      1
                      [ (name, fixity)
                      | (_, a) <- imported,
                        Just fixity <- [Map.lookup name (establishedFixities a)]
                      ]
                  )
            }
        chains ->
          mempty
            { establishedUnsettled =
                Map.fromList [(chain, Set.singleton name) | chain <- chains]
            }

    membersFrom answers qualifier parent =
      case mapMaybe
        (Map.lookup parent . establishedMembers . snd)
        (candidates answers qualifier (InTypes, parent)) of
        [] -> Nothing
        kids -> Just (Set.unions kids)

    certainMembersOf answers qualifier parent =
      Set.unions
        [ Set.filter
            (\kid -> certainlyBrings (establishedMembers established) kid i)
            kids
        | (i, established) <- candidates answers qualifier (InTypes, parent),
          let certain = establishedCertain established,
          Set.member (InTypes, parent) (certainNames certain),
          Just kids <- [Map.lookup parent (certainMembers certain)]
        ]

    whole answers m i j =
      Established
        { establishedFixities =
            Map.filterWithKey
              (\name _ -> admitted name)
              (establishedFixities established),
          establishedUnsettled =
            Map.mapKeys
              (importModule i :)
              ( Map.mapMaybe
                  (inhabited . Set.filter admitted)
                  (establishedUnsettled established)
              ),
          establishedUntold =
            Set.map
              (importModule i :)
              (establishedUntold established),
          establishedCertain =
            Certain
              { certainNames = Set.filter included (certainNames certain),
                certainMembers =
                  Map.map
                    (Set.filter included)
                    ( Map.filterWithKey
                        (\parent _ -> included (InTypes, parent))
                        (certainMembers certain)
                    )
              },
          establishedMembers = establishedMembers established
        }
      where
        established = Map.findWithDefault mempty (importedFrom i) answers
        certain = establishedCertain established
        admitted name =
          maySupply (establishedMembers established) Nothing name i
            && all (maySupply (establishedMembers established) (Just m) name) j
        included name =
          certainlyBrings (establishedMembers established) name i
            && all (certainlyBrings (establishedMembers established) name) j

-- | The parts of what a module exports, together.
--
-- A name one part certainly exports with a settled fixity is the one every
-- other part exports under that name too, or the module would not compile,
-- so no part leaves it unsettled.
together :: [Established] -> Established
together parts =
  settledOnly
    combined
      { establishedUnsettled =
          Map.mapMaybe
            (inhabited . (`Set.difference` certain))
            (establishedUnsettled combined)
      }
  where
    combined = mconcat parts
    certain =
      Set.unions
        [ Set.filter
            (null . unsettledThrough part)
            (certainNames (establishedCertain part))
        | part <- parts
        ]

-- | An answer without the fixities of the names it leaves unsettled.
settledOnly :: Established -> Established
settledOnly established
  | settlesEverything established = established
  | otherwise =
      established
        { establishedFixities =
            Map.filterWithKey
              (\name _ -> null (unsettledThrough established name))
              (establishedFixities established)
        }

-- | A set, unless it is empty.
inhabited :: Set a -> Maybe (Set a)
inhabited names
  | Set.null names = Nothing
  | otherwise = Just names

-- | Configurations of a module's text that between them take every branch
-- the preprocessor allows, parsed and summarized, as cpp hands them to GHC
-- where CPP is on.
--
-- Where one of the few that 'coveringLeaves' gives is not Haskell, it is
-- one configuration per branch instead, so that only the branch at fault
-- goes unread. Where a branch the plan does not rule out includes a file
-- that was not read, each may declare more than it shows.
configurationsOf ::
  -- | What the plan settles about the questions its conditionals ask.
  Macros ->
  -- | What the module's package puts in force.
  Defaults ->
  -- | The module's name, for the parser to put in its errors.
  Text ->
  -- | Whether it includes a file that was not read, in any branch.
  Choice "includesUnread" ->
  -- | Its text.
  Text ->
  Maybe (NonEmpty ModuleSummary)
configurationsOf macros extensions modName unread text =
  NE.nonEmpty
    =<< (traverse parsed =<< covering) <|> (mapMaybe parsed <$> each)
  where
    covering = whatParsed (coveringLeaves readable settled)
    each = whatParsed (branchLeaves readable settled)
    readable
      | Set.member Cpp (effectiveExtensions extensions text) = cppExpansion
      | otherwise = id
    settled = withoutRuledOut (macros <> defaultsMacros extensions) text
    parsed leaf =
      including . summarize (hasImplicitPrelude extensions leaf) . pmModule
        <$> whatParsed (parseModule (ParserConfig extensions) named leaf)
    including summary =
      summary{summarySpliced = summarySpliced summary || unreadTaken}
    unreadTaken = isTrue unread && not (null (includes settled))
    whatParsed = either (const Nothing) Just
    named = T.unpack modName

-- | Does this module see the Prelude without importing it?
hasImplicitPrelude :: Defaults -> Text -> Choice "implicitPrelude"
hasImplicitPrelude extensions source =
  fromBool (Set.member ImplicitPrelude (effectiveExtensions extensions source))
