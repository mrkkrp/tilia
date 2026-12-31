{-# LANGUAGE OverloadedStrings #-}

-- | Cabal scripts: single files that name what they are built with in a
-- @{- cabal: … -}@ block.
module Tilia.Cabal.Script
  ( readCabalScriptBuildInfo,
    parseCabalScriptBuildInfo,
  )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.CabalSpecVersion (cabalSpecLatest)
import Distribution.FieldGrammar (parseFieldGrammar, takeFields)
import Distribution.Fields (readFields)
import Distribution.Fields.ParseResult (runParseResult)
import Distribution.PackageDescription
  ( BuildInfo (..),
    Executable (..),
  )
import Distribution.PackageDescription.FieldGrammar (executableFieldGrammar)
import Language.Haskell.Extension (Language (Haskell2010))

import Tilia.Cabal.Package (PackageProblem (..), describePError)
import Tilia.Utils (readUtf8File', tshow)

-- | Read the build settings a cabal script's @{- cabal: … -}@ block names,
-- or say why they cannot be read.
readCabalScriptBuildInfo :: FilePath -> IO (Either PackageProblem BuildInfo)
readCabalScriptBuildInfo script =
  either (Left . PackageUnreadable script) (parseCabalScriptBuildInfo script)
    <$> readUtf8File' script

-- | The build settings a cabal script's @{- cabal: … -}@ block names, read
-- as @cabal@ reads them, in Haskell2010 where they name no language, or why
-- they cannot be read.
parseCabalScriptBuildInfo ::
  -- | The script.
  FilePath ->
  -- | What it holds.
  Text ->
  Either PackageProblem BuildInfo
parseCabalScriptBuildInfo script text = do
  block <- case dropWhile (/= "{- cabal:") (T.stripEnd <$> T.lines text) of
    _ : rest | (inside, _ : _) <- break (== "-}") rest -> Right inside
    _ -> Left (ScriptBlockMissing script "{- cabal: … -} block")
  fields <-
    first
      (\e -> PackageMalformed script [tshow e])
      (readFields (T.encodeUtf8 (T.unlines block)))
  executable <-
    first
      (PackageMalformed script . fmap (describePError script) . NE.toList . snd)
      ( snd
          ( runParseResult
              ( parseFieldGrammar
                  cabalSpecLatest
                  (fst (takeFields fields))
                  (executableFieldGrammar "script")
              )
          )
      )
  let settings = buildInfo executable
  pure settings{defaultLanguage = defaultLanguage settings <|> Just Haskell2010}
