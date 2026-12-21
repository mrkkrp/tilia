{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A package's source tarball, the modules its @.cabal@ file declares and
-- the files a module could be read out of, and what a module's file holds.
module Tilia.Cabal.Tarball
  ( -- * Package descriptions
    packageModules,

    -- * Tarballs
    Tarball (..),
    readTarball,
    moduleIn,

    -- * Module files
    ModuleText (..),
    moduleText,
    pathOfModule,
    moduleExtensions,
  )
where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Applicative ((<|>))
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Choice (Choice)
import Data.Functor.Identity (Identity (..))
import Data.List (isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.PackageDescription (GenericPackageDescription)
import GHC.Generics (Generic)
import System.FilePath.Posix qualified as Posix

import Tilia.Cabal.Package
  ( Kind (Lib),
    declaredModules,
    packageComponents,
    packageSourceDirs,
    parsePackageDescription,
  )
import Tilia.Cpp.Directives (withIncluded)
import Tilia.Utils (byteOrderMark, withFallback)

----------------------------------------------------------------------------
-- Package descriptions

-- | The modules a package's libraries hold, read from the @.cabal@ file in
-- its source tarball.
--
-- 'Nothing' if the tarball cannot be read or holds no @.cabal@ file.
packageModules :: FilePath -> IO (Maybe [Text])
packageModules tarball = withFallback Nothing $ do
  bytes <- BL.readFile tarball
  evaluate . force . fmap libraryModules $
    cabalFileInTarball (Tar.read (GZip.decompress bytes))
  where
    libraryModules described =
      fmap fst . concatMap snd . declaredModules $
        [b | (Lib, _, bs) <- packageComponents described, b <- bs]

-- | The first @.cabal@ file at the top level of a tarball.
--
-- Stops as soon as it finds one. The tarball is decompressed lazily, so a
-- @.cabal@ near the front costs a fraction of the whole file.
cabalFileInTarball :: Tar.Entries e -> Maybe GenericPackageDescription
cabalFileInTarball = \case
  Tar.Next entry rest -> ownCabalFile entry <|> cabalFileInTarball rest
  Tar.Done -> Nothing
  Tar.Fail _ -> Nothing

-- | What a tarball's entry describes if it is the package's own @.cabal@
-- file and parses.
ownCabalFile :: Tar.Entry -> Maybe GenericPackageDescription
ownCabalFile entry
  | cabalFileAtTop path,
    Tar.NormalFile content _ <- Tar.entryContent entry =
      either (const Nothing) Just $
        parsePackageDescription path (BL.toStrict content)
  | otherwise = Nothing
  where
    path = entryPosixPath entry

-- | Where an entry sits in its tarball, written the way a tar file writes
-- it.
entryPosixPath :: Tar.Entry -> FilePath
entryPosixPath = Tar.fromTarPathToPosixPath . Tar.entryTarPath

-- | Is this the path of a package's own @.cabal@ file?
cabalFileAtTop :: FilePath -> Bool
cabalFileAtTop path = ".cabal" `isSuffixOf` path && depth path == 2
  where
    depth = (1 +) . length . filter (== '/')

----------------------------------------------------------------------------
-- Tarballs

-- | What a tarball holds that a module could be read out of.
data Tarball = Tarball
  { -- | What the package's @.cabal@ file describes, the first one at the top
    -- that parses.
    tarballCabal :: Maybe GenericPackageDescription,
    -- | Every file that could hold a module, by where it sits in the
    -- package's directory, the first where the tarball holds two.
    tarballFiles :: Map FilePath BS.ByteString
  }
  deriving (Generic)

instance NFData Tarball

-- | Read a tarball, keeping what a module could be read out of.
readTarball :: FilePath -> IO (Maybe Tarball)
readTarball tarball = withFallback Nothing $ do
  bytes <- BL.readFile tarball
  Just
    <$> evaluate (force (sweep Nothing [] (Tar.read (GZip.decompress bytes))))
  where
    sweep cabal found = \case
      Tar.Next entry rest
        | Nothing <- cabal,
          Just own <- ownCabalFile entry ->
            sweep (Just own) found rest
        | Tar.NormalFile content _ <- Tar.entryContent entry,
          any (`isSuffixOf` entryPosixPath entry) moduleExtensions ->
            sweep
              cabal
              ((inPackage entry, BL.toStrict content) : found)
              rest
        | otherwise -> sweep cabal found rest
      _ -> Tarball cabal (Map.fromList found)
    inPackage = drop 1 . dropWhile (/= '/') . entryPosixPath

-- | Find a module in what a tarball holds and say what was found.
moduleIn :: Text -> Tarball -> Maybe ModuleText
moduleIn modName tarball = listToMaybe (mapMaybe pick moduleExtensions)
  where
    dirs = maybe [] packageSourceDirs (tarballCabal tarball)
    pick extension =
      listToMaybe
        [ runIdentity (moduleText nextTo file text)
        | d <- dirs,
          let file =
                Posix.normalise
                  (d <> "/" <> pathOfModule modName <> extension),
          Just text <- [held file]
        ]
    nextTo including name =
      let file = collapsed (Posix.takeDirectory including Posix.</> name)
       in Identity ((file,) <$> held file)
    held file =
      T.decodeUtf8Lenient <$> Map.lookup file (tarballFiles tarball)

-- | A path with each @..@ in it taking off the directory before it.
collapsed :: FilePath -> FilePath
collapsed = Posix.joinPath . reverse . foldl' up [] . Posix.splitDirectories
  where
    up (d : ds) ".." | d /= ".." = ds
    up ds "." = ds
    up ds d = d : ds

----------------------------------------------------------------------------
-- Module files

-- | What a module's file holds.
data ModuleText
  = -- | Haskell, as the package wrote it, with what each Haskell file it
    -- includes that can be read in place, and whether it includes another
    -- file.
    Haskell Text (Choice "includesUnread")
  | -- | A module written for @hsc2hs@. Its text is not kept: there is
    -- nothing to be done with it, and it is taken to declare nothing.
    ForHsc
  deriving (Eq, Show)

-- | What a module's file holds, past the byte order mark it may begin with,
-- given how to read the files it includes.
moduleText ::
  Monad m =>
  -- | The file a name stands for next to the file given, as a path that is
  -- one for each file, and what it holds, where there is one.
  (FilePath -> FilePath -> m (Maybe (FilePath, Text))) ->
  -- | The module's file.
  FilePath ->
  -- | What it holds.
  Text ->
  m ModuleText
moduleText nextTo path text
  | writtenForHsc path = pure ForHsc
  | otherwise = uncurry Haskell <$> withIncluded nextTo path code
  where
    code = haskellIn path (snd (byteOrderMark text))

-- | Where a module's file is under the directory that holds it, without an
-- extension.
pathOfModule :: Text -> FilePath
pathOfModule = T.unpack . T.replace "." "/"

-- | The extensions a package may give a module's file, in the order they
-- are tried.
moduleExtensions :: [String]
moduleExtensions = [".hs", ".lhs", ".hsc"]

-- | Is this a module @hsc2hs@ writes rather than one anybody compiles?
writtenForHsc :: FilePath -> Bool
writtenForHsc = isSuffixOf ".hsc"

-- | The Haskell that a module's file holds, which is the code of a literate
-- one, each line where it was written.
haskellIn ::
  -- | The file.
  FilePath ->
  -- | What it holds.
  Text ->
  Text
haskellIn path
  | ".lhs" `isSuffixOf` path = T.unlines . unlit False . T.lines
  | otherwise = id
  where
    unlit inCode = \case
      [] -> []
      l : ls
        | inCode, written "\\end{code}" -> "" : unlit False ls
        | inCode -> l : unlit True ls
        | written "\\begin{code}" -> "" : unlit True ls
        | Just code <- T.stripPrefix ">" l -> (" " <> code) : unlit False ls
        | "#" `T.isPrefixOf` l -> l : unlit False ls
        | otherwise -> "" : unlit False ls
        where
          written = (`T.isPrefixOf` T.stripStart l)
