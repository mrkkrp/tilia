{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | This project, prepared the way the specs that read it need it.
module Tilia.WithProjectPlan
  ( -- * The plan
    withProjectPlan,

    -- * Dependencies
    Dependency (..),
    dependenciesOf,
    testsFor,
  )
where

import Control.Monad (filterM, unless)
import Data.Choice (pattern Do)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec (Spec)

import Tilia.Cabal.Fetch (fetchTarball)
import Tilia.Cabal.PackageCache (hackageRepository)
import Tilia.Cabal.Plan
  ( BuildPlan (..),
    PackageSource (..),
    PlanPackage (..),
    getInstalledPackages,
    plannedTarballs,
  )
import Tilia.Cabal.Project
  ( MalformedProject (..),
    Project (..),
    findProject,
  )
import Tilia.Cabal.Solve (solvePlan)
import Tilia.Cabal.Target (describeProjectProblem, packageFilesOf)
import Tilia.Cache (openCache)
import Tilia.PackageDb
  ( Installed (..),
    InstalledPackage (..),
    readInstalledPackages,
  )
import Tilia.Terminal.Progress (noProgressReporting)
import Tilia.Utils (inParallel)

----------------------------------------------------------------------------
-- The plan

-- | Build a spec around the build plan of this very project, with the
-- package sources that spec reads alongside it already fetched.
withProjectPlan :: (BuildPlan -> Spec) -> Spec
withProjectPlan use = either refuse use prepared
  where
    refuse why = error ("this project will not prepare: " <> T.unpack why)

-- | The answer 'withProjectPlan' hands out, worked out at most once.
prepared :: Either Text BuildPlan
prepared = unsafePerformIO prepare
{-# NOINLINE prepared #-}

-- | Find the project, solve its plan, and fetch the sources the specs read.
prepare :: IO (Either Text BuildPlan)
prepare =
  findProject "." >>= \case
    Nothing ->
      pure (Left "no cabal.project or .cabal file above this directory")
    Just (Left (MalformedProject _ file why)) ->
      pure (Left (T.pack file <> " does not parse: " <> why))
    Just (Right root) ->
      packageFilesOf root >>= \case
        Left problem -> pure (Left (describeProjectProblem problem))
        Right packages -> do
          installed <- getInstalledPackages =<< openCache (Do #useCache)
          repo <- hackageRepository (projectConfigFiles root)
          plan <-
            solvePlan
              (Do #useCache)
              (Do #download)
              installed
              repo
              root
              packages
              noProgressReporting
          Right plan <$ fetchMissingSources repo plan

-- | Fetch the source of every planned package the specs read that is not
-- already here, installed ones included.
fetchMissingSources ::
  -- | The repository's directory in the package cache.
  FilePath ->
  -- | The plan.
  BuildPlan ->
  IO ()
fetchMissingSources repo plan = do
  installed <- readInstalledPackages
  let unread = modulelessIn installed
  absent <-
    filterM (fmap not . doesFileExist . snd)
      . filter (not . (`Set.member` unread) . ppName . fst)
      $ plannedTarballs repo plan
  unless (null absent) $ do
    putStrLn
      ("fetching the source of " <> show (length absent) <> " package(s)")
    _ <- inParallel (uncurry fetchTarball) absent
    unfetched <- filterM (fmap not . doesFileExist . snd) absent
    unless (null unfetched) $
      putStrLn
        ("no source on Hackage for " <> unwords (fmap (named . fst) unfetched))
  where
    named p = T.unpack (ppName p <> "-" <> ppVersion p)

-- | Packages none of whose libraries holds a module, such as the runtime
-- system.
--
-- A library holding none can be one whose modules are all in another
-- library of its package, as tar's are in tar-internal.
modulelessIn :: Installed -> Set Text
modulelessIn installed =
  Set.difference (named (const True)) (named (not . null . ipModules))
  where
    named wanted =
      Set.fromList [ipName p | p <- installedPackages installed, wanted p]

----------------------------------------------------------------------------
-- Dependencies

-- | A package this project is built against, as the compiler holds it.
data Dependency = Dependency
  { -- | The package's name.
    depPackage :: Text,
    -- | Each module the package holds, with the interface file the compiler
    -- wrote for it.
    depModules :: [(Text, FilePath)]
  }

-- | The modules of every package in the plan that the compiler can also
-- see at the version the plan has, keeping the ones the predicate wants.
dependenciesOf ::
  -- | Which modules to keep, by name.
  (Text -> Bool) ->
  -- | The plan.
  BuildPlan ->
  -- | What the compiler holds.
  Installed ->
  IO [Dependency]
dependenciesOf wanted plan installed =
  filter (not . null . depModules) <$> traverse ofPackage candidates
  where
    candidates =
      [ (package, dir)
      | package <- installedPackages installed,
        Set.member (ipName package, ipVersion package) planned,
        dir <- take 1 (ipImportDirs package)
      ]
    ofPackage (package, dir) =
      Dependency (ipName package)
        <$> filterM
          (doesFileExist . snd)
          [ (m, dir </> T.unpack (T.replace "." "/" m) <> ".hi")
          | m <- ipModules package,
            wanted m
          ]
    planned =
      Set.fromList
        [(ppName p, ppVersion p) | p <- bpPackages plan, not (isLocal p)]
    isLocal p = case ppSource p of
      LocalPackage _ -> True
      _ -> False

-- | One test per package, splitting the large ones up.
testsFor :: Dependency -> [(String, [(Text, FilePath)])]
testsFor dependency = case chunksOf 32 (depModules dependency) of
  [whole] -> [(name, whole)]
  pieces ->
    [ (name <> " (" <> show i <> " of " <> show (length pieces) <> ")", piece)
    | (i, piece) <- zip [1 :: Int ..] pieces
    ]
  where
    name = T.unpack (depPackage dependency)

-- | A list cut into pieces of the given length, the last perhaps shorter.
chunksOf :: Int -> [a] -> [[a]]
chunksOf n = \case
  [] -> []
  xs -> let (chunk, rest) = splitAt n xs in chunk : chunksOf n rest
