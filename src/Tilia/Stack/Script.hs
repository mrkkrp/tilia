{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Stack scripts: single files that name what they are built with in a
-- @stack@ comment after their shebang.
module Tilia.Stack.Script
  ( readStackScriptBuildInfo,
    parseStackScriptBuildInfo,
  )
where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Distribution.PackageDescription (BuildInfo (..), emptyBuildInfo)
import Distribution.Parsec (simpleParsec)

import Tilia.Cabal.Package (PackageProblem (..))
import Tilia.Utils (readUtf8File')

-- | Read the build settings a stack script's @stack@ comment names, or say
-- why they cannot be read.
readStackScriptBuildInfo :: FilePath -> IO (Either PackageProblem BuildInfo)
readStackScriptBuildInfo script =
  either (Left . PackageUnreadable script) (parseStackScriptBuildInfo script)
    <$> readUtf8File' script

-- | The build settings a stack script's @stack@ comment names: what its
-- @--package@ options depend on, in the edition GHC defaults to, or why
-- they cannot be read.
parseStackScriptBuildInfo ::
  -- | The script.
  FilePath ->
  -- | What it holds.
  Text ->
  Either PackageProblem BuildInfo
parseStackScriptBuildInfo script text = do
  arguments <-
    maybe (Left (ScriptBlockMissing script "-- stack header")) Right $
      stackArguments text
  dependencies <-
    traverse dependency (concatMap packages (packageOptions arguments))
  pure emptyBuildInfo{targetBuildDepends = dependencies}
  where
    packages = filter (not . T.null) . T.split (\c -> c == ',' || isSpace c)
    dependency name =
      maybe
        ( Left
            ( PackageMalformed
                script
                [name <> " is not a package stack can build"]
            )
        )
        Right
        (simpleParsec (T.unpack name))

-- | The words of the @stack@ comment that follows a file's shebang, in a
-- line of its own or a block, as @stack@ reads them.
stackArguments :: Text -> Maybe [Text]
stackArguments text = case dropWhile blank (afterShebang (T.lines text)) of
  first : rest
    | Just line <- T.stripPrefix "--" (T.stripStart first),
      Just arguments <- stackWord line ->
        Just (wordsOf arguments)
    | Just opened <- T.stripPrefix "{-" (T.stripStart first),
      Just arguments <- stackWord (T.unlines (opened : rest)) ->
        Just (wordsOf (fst (T.breakOn "-}" arguments)))
  _ -> Nothing
  where
    blank = T.all isSpace
    afterShebang = \case
      first : rest | "#!" `T.isPrefixOf` first -> rest
      ls -> ls
    stackWord t = case T.stripPrefix "stack" (T.stripStart t) of
      Just rest | T.null rest || isSpace (T.head rest) -> Just rest
      _ -> Nothing

-- | Split arguments into words at spaces, keeping what double quotes hold
-- together.
wordsOf :: Text -> [Text]
wordsOf t = case T.uncons (T.stripStart t) of
  Nothing -> []
  Just ('"', rest) ->
    let (quoted, after) = T.break (== '"') rest
     in quoted : wordsOf (T.drop 1 after)
  Just _ ->
    let (word, after) = T.break isSpace (T.stripStart t)
     in word : wordsOf after

-- | What the @--package@ options among the arguments name.
packageOptions :: [Text] -> [Text]
packageOptions = \case
  "--package" : value : rest -> value : packageOptions rest
  word : rest
    | Just value <- T.stripPrefix "--package=" word ->
        value : packageOptions rest
    | otherwise -> packageOptions rest
  [] -> []
