-- | The component that compiles a module and the flags it compiles it with,
-- read from the package's @.cabal@ file with Cabal's own parser, its
-- conditionals settled for the formatters' compiler on x86_64 Linux, and
-- the default flags.
module Oracle.Cabal
  ( Package,
    Component (..),
    readPackage,
    componentOf,
    componentFlags,
  )
where

import Control.Applicative ((<|>))
import Data.ByteString qualified as BS
import Data.List (find, isSuffixOf, nub)
import Data.Maybe (fromMaybe, mapMaybe)
import Distribution.Compiler
  ( AbiTag (..),
    CompilerFlavor (..),
    CompilerId (..),
    unknownCompilerInfo,
  )
import Distribution.ModuleName (toFilePath)
import Distribution.PackageDescription
import Distribution.PackageDescription.Configuration
  ( finalizePD,
    flattenPackageDescription,
  )
import Distribution.PackageDescription.Parsec
  ( parseGenericPackageDescriptionMaybe,
  )
import Distribution.Pretty (prettyShow)
import Distribution.System (Arch (..), OS (..), Platform (..))
import Distribution.Types.ComponentRequestedSpec (ComponentRequestedSpec (..))
import Distribution.Types.DependencySatisfaction (DependencySatisfaction (..))
import Distribution.Utils.Path (getSymbolicPath)
import Distribution.Version (Version)
import Language.Haskell.Extension (Extension (..), Language (..))
import System.Directory (listDirectory)
import System.FilePath (normalise, (<.>), (</>))

-- | A package's components with its conditionals settled, and with every
-- branch of them taken, for the modules only a branch not taken here
-- claims.
data Package = Package [Component] [Component]

-- | What a component compiles and how.
data Component = Component
  { -- | Its source files.
    sourcesOf :: [FilePath],
    -- | Its main module's file, if it has one.
    mainsOf :: [FilePath],
    -- | Where its modules are.
    directoriesOf :: [FilePath],
    -- | Its edition.
    languageOf :: String,
    -- | The extensions it switches, in order.
    extensionsOf :: [String],
    -- | The packages it depends on.
    dependsOf :: [String]
  }

-- | Read the @.cabal@ file in a package's directory, or an empty package
-- where there is none that parses.
readPackage ::
  -- | The version of the compiler to settle conditionals for.
  Version ->
  -- | The package's directory.
  FilePath ->
  IO Package
readPackage ghc dir = do
  entries <- listDirectory dir
  case filter (".cabal" `isSuffixOf`) entries of
    file : _ -> do
      bytes <- BS.readFile (dir </> file)
      pure $ case parseGenericPackageDescriptionMaybe bytes of
        Nothing -> Package [] []
        Just gpd ->
          Package
            (components (settled ghc gpd))
            (components (flattenPackageDescription gpd))
    [] -> pure (Package [] [])

-- | A package description with its conditionals settled, or with every
-- branch taken where they cannot be.
settled ::
  -- | The version of the compiler.
  Version ->
  -- | The package description.
  GenericPackageDescription ->
  PackageDescription
settled ghc gpd =
  either (const (flattenPackageDescription gpd)) fst $
    finalizePD
      (mkFlagAssignment [])
      ComponentRequestedSpec{testsRequested = True, benchmarksRequested = True}
      (const Satisfied)
      (Platform X86_64 Linux)
      (unknownCompilerInfo (CompilerId GHC ghc) NoAbiTag)
      []
      gpd

-- | The component that compiles a file, if one does.
componentOf :: Package -> FilePath -> Maybe Component
componentOf (Package cs every) file =
  find claims cs <|> find claims every
  where
    claims = elem (normalise file) . sourcesOf

-- | The flags of the component that compiles a file, and whether one does.
-- A file no component claims gets GHC's defaults.
componentFlags :: Package -> FilePath -> ([String], Bool)
componentFlags package file = case componentOf package file of
  Nothing -> ([], False)
  Just c -> (("-X" <> languageOf c) : fmap ("-X" <>) (extensionsOf c), True)

components :: PackageDescription -> [Component]
components pd =
  [ component
      (libBuildInfo l)
      (fmap toFilePath (exposedModules l <> signatures l))
      []
  | l <- maybe [] pure (library pd) <> subLibraries pd
  ]
    <> [ component (buildInfo e) [] [getSymbolicPath (modulePath e)]
       | e <- executables pd
       ]
    <> [ component (testBuildInfo t) modules mains
       | t <- testSuites pd,
         let (modules, mains) = case testInterface t of
               TestSuiteExeV10 _ p -> ([], [getSymbolicPath p])
               TestSuiteLibV09 _ m -> ([toFilePath m], [])
               _ -> ([], [])
       ]
    <> [ component (benchmarkBuildInfo b) [] mains
       | b <- benchmarks pd,
         let mains = case benchmarkInterface b of
               BenchmarkExeV10 _ p -> [getSymbolicPath p]
               _ -> []
       ]
    <> [component (foreignLibBuildInfo f) [] [] | f <- foreignLibs pd]

component :: BuildInfo -> [FilePath] -> [FilePath] -> Component
component bi modules mains =
  Component
    { sourcesOf =
        [ normalise (d </> f)
        | d <- dirs,
          f <-
            fmap (<.> "hs") (modules <> fmap toFilePath (otherModules bi))
              <> mains
        ],
      mainsOf = [normalise (d </> m) | d <- dirs, m <- mains],
      directoriesOf = dirs,
      languageOf = prettyShow (fromMaybe Haskell98 (defaultLanguage bi)),
      extensionsOf =
        mapMaybe extension (defaultExtensions bi <> oldExtensions bi),
      dependsOf =
        nub (fmap (unPackageName . depPkgName) (targetBuildDepends bi))
    }
  where
    dirs = case fmap getSymbolicPath (hsSourceDirs bi) of
      [] -> ["."]
      ds -> ds
    extension = \case
      UnknownExtension _ -> Nothing
      e -> Just (prettyShow e)
