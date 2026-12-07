{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The format of the files the cache keeps what the compiler can see in.
module Tilia.Fixity.Cache.Format.Databases
  ( renderDatabases,
    parseDatabases,
  )
where

import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity.Cache.Format (renderLines)
import Tilia.Fixity.PackageDb (Installed (..), InstalledPackage (..))

-- | Render what the compiler can see, each of its package databases with
-- its stamp.
renderDatabases ::
  -- | The stamp of each of its package databases, in their order.
  [Text] ->
  -- | What it can see.
  Installed ->
  Text
renderDatabases stamps found =
  renderLines $
    [ ["db", stamp, T.pack path]
    | (path, stamp) <- zip (installedDatabases found) stamps
    ]
      <> concatMap packageLines (installedPackages found)
  where
    packageLines p =
      ("installed" : ipName p : ipVersion p : ipModules p)
        : [["id", ipId p] | not (T.null (ipId p))]
          <> [["reexport", v, o] | (v, o) <- ipReexports p]
          <> [["dir", T.pack dir] | dir <- ipImportDirs p]
          <> [["depends", unit] | unit <- ipDepends p]

-- | Parse what 'renderDatabases' rendered, with the stamp of each package
-- database.
parseDatabases :: Text -> Maybe ([Text], Installed)
parseDatabases contents =
  (\found -> (fmap snd written, Installed found (fmap fst written)))
    <$> installedFrom packages
  where
    (databases, packages) = span (T.isPrefixOf "db ") (T.lines contents)
    written =
      [ (T.unpack (T.drop 1 path), stamp)
      | Just database <- fmap (T.stripPrefix "db ") databases,
        let (stamp, path) = T.breakOn " " database
      ]
    installedFrom = \case
      [] -> Just []
      l : rest -> case T.words l of
        "installed" : name : version : modules ->
          let (owned, more) = break (T.isPrefixOf "installed ") rest
              reexports = [(v, o) | ["reexport", v, o] <- fmap T.words owned]
              dirs = [T.unpack d | Just d <- fmap (T.stripPrefix "dir ") owned]
              unit = mconcat [u | ["id", u] <- fmap T.words owned]
              depends = [u | ["depends", u] <- fmap T.words owned]
           in ( InstalledPackage
                  { ipName = name,
                    ipVersion = version,
                    ipId = unit,
                    ipDepends = depends,
                    ipModules = modules,
                    ipReexports = reexports,
                    ipImportDirs = dirs
                  }
                  :
              )
                <$> installedFrom more
        _ -> Nothing
