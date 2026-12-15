-- | Judge formatted modules against their inputs, with the same checks
-- whatever formatted them: @oracle GHC JOBS@, where GHC is the version of
-- the compiler the formatters ran with and each line of JOBS is
-- @PACKAGE\tFILE\tINPUT\tOUTPUT@, PACKAGE the package's directory, FILE
-- the module's path in it, INPUT the module as written and OUTPUT the
-- module as formatted. Prints one JSON object per job.
--
-- @oracle --describe GHC PACKAGE FILE@ prints the component that compiles
-- a module instead, which a one-module package reproducing it is made
-- from.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Distribution.Parsec (simpleParsec)
import Distribution.Version (Version)
import GHC.Driver.DynFlags qualified as DF
import GHC.LanguageExtensions.Type qualified as LangExt
import System.Environment (getArgs)
import System.FilePath (normalise)
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.Timeout (timeout)

import Oracle.Cabal
import Oracle.Comments
import Oracle.Cpp (directivesOf, everyBranch)
import Oracle.Flags (baseFlags)
import Oracle.Program

main :: IO ()
main =
  getArgs >>= \case
    ["--describe", ghc, pkg, file]
      | Just v <- simpleParsec ghc -> describe v pkg file
    [ghc, jobs] | Just v <- simpleParsec ghc -> judgeAll v jobs
    _ -> fail "usage: oracle GHC JOBS | oracle --describe GHC PACKAGE FILE"

-- | Print the component that compiles a module.
describe ::
  -- | The version of the compiler.
  Version ->
  -- | The package's directory.
  FilePath ->
  -- | The module's path in it.
  FilePath ->
  IO ()
describe ghc pkg file = do
  package <- readPackage ghc pkg
  BL.putStrLn . Aeson.encode $ case componentOf package file of
    Nothing -> Aeson.Null
    Just c ->
      Aeson.object
        [ "main" .= (normalise file `elem` mainsOf c),
          "directories" .= directoriesOf c,
          "language" .= languageOf c,
          "extensions" .= extensionsOf c,
          "depends" .= dependsOf c
        ]

-- | Judge every job of a file of jobs.
judgeAll ::
  -- | The version of the compiler.
  Version ->
  -- | The file of jobs.
  FilePath ->
  IO ()
judgeAll ghc jobs = do
  hSetBuffering stdout LineBuffering
  packages <- newIORef Map.empty
  bases <- newIORef Map.empty
  ls <- lines <$> readFile jobs
  mapM_ (judge ghc packages bases . T.splitOn "\t" . T.pack) ls

-- | Judge one job and print the verdict.
judge ::
  -- | The version of the compiler.
  Version ->
  -- | The packages read so far, by directory.
  IORef (Map.Map FilePath Package) ->
  -- | The flags read so far, by the component flags they were read from.
  IORef (Map.Map [String] (Either String DF.DynFlags)) ->
  -- | The fields of the job.
  [Text] ->
  IO ()
judge ghc packages bases = \case
  [pkg, file, input, output] -> do
    let pkgDir = T.unpack pkg
        path = T.unpack file
    package <- cached packages pkgDir (readPackage ghc pkgDir)
    let (flags, matched) = componentFlags package path
    base <- cached bases flags (baseFlags flags)
    before <- readText (T.unpack input)
    after <- readText (T.unpack output)
    (program, comments) <- case (base, before, after) of
      (Left e, _, _) ->
        pure (unjudged ("the component's flags: " <> T.pack e), unjudged "")
      (_, Left e, _) -> pure (unjudged e, unjudged e)
      (_, _, Left e) -> pure (unjudged e, unjudged e)
      (Right df, Right b, Right a) -> do
        p <- guarded (programOf <$> checkProgram df path b a)
        c <- guarded (commentsReport df path b a)
        pure (p, c)
    BL.putStrLn . Aeson.encode $
      Aeson.object
        [ "pkg" .= pkg,
          "file" .= file,
          "matched" .= matched,
          "program" .= program,
          "comments" .= comments
        ]
  _ -> pure ()
  where
    unjudged :: Text -> Aeson.Value
    unjudged why =
      Aeson.object ["verdict" .= ("unjudged" :: Text), "why" .= why]

-- | Look a value up, making and keeping it where it is not there yet.
cached ::
  Ord k =>
  -- | The values made so far.
  IORef (Map.Map k v) ->
  -- | The key.
  k ->
  -- | How to make the value.
  IO v ->
  IO v
cached ref k make =
  Map.lookup k <$> readIORef ref >>= \case
    Just v -> pure v
    Nothing -> do
      v <- make
      modifyIORef' ref (Map.insert k v)
      pure v

-- | Read a file as UTF-8, without a byte order mark.
readText :: FilePath -> IO (Either Text Text)
readText path = do
  bytes <- BS.readFile path
  pure $ case T.decodeUtf8' bytes of
    Left _ -> Left "not valid UTF-8"
    Right t -> Right (T.dropWhile (== '\xFEFF') t)

-- | Run a check with a time limit, turning an exception or running out of
-- time into a verdict of its own.
guarded :: IO Aeson.Value -> IO Aeson.Value
guarded check = do
  r <-
    try
      ( timeout
          120000000
          (check >>= \v -> evaluate (BL.length (Aeson.encode v)) >> pure v)
      )
  pure $ case r of
    Left e -> failed (T.pack (show (e :: SomeException)))
    Right Nothing -> failed "out of time"
    Right (Just v) -> v
  where
    failed why =
      Aeson.object ["verdict" .= ("error" :: Text), "why" .= T.take 500 why]

-- | A verdict on the program as JSON.
programOf :: Verdict -> Aeson.Value
programOf = \case
  Same n -> Aeson.object ["verdict" .= ("same" :: Text), "configurations" .= n]
  Differs why ->
    Aeson.object ["verdict" .= ("differs" :: Text), "why" .= T.take 2000 why]
  Unjudged why ->
    Aeson.object ["verdict" .= ("unjudged" :: Text), "why" .= T.take 500 why]

-- | Compare the comments of every branch of the two modules.
commentsReport ::
  -- | The flags of the module's component.
  DF.DynFlags ->
  -- | The module's path.
  FilePath ->
  -- | The module as written.
  Text ->
  -- | The module as formatted.
  Text ->
  IO Aeson.Value
commentsReport base path before after = do
  hb <- readHeader base path before
  case hb of
    Left e -> pure (unread ("the input's flags: " <> e))
    Right (raw, _) -> do
      let cpp = DF.xopt LangExt.Cpp raw
          allOf t
            | cpp = either (const t) everyBranch (directivesOf t)
            | otherwise = t
      df <-
        if cpp
          then either (const raw) fst <$> readHeader base path (allOf before)
          else pure raw
      pure $ case ( commentsOf df path (allOf before),
                    commentsOf df path (allOf after)
                  ) of
        (Left e, _) -> unread ("the input " <> e)
        (_, Left e) -> unread ("the output " <> e)
        (Right b, Right a) ->
          let r = compareComments b a
           in Aeson.object
                [ "verdict" .= ("judged" :: Text),
                  "in" .= crIn r,
                  "out" .= crOut r,
                  "lost" .= fmap (T.take 300) (take 50 (crLost r)),
                  "lostCount" .= length (crLost r),
                  "gained" .= fmap (T.take 300) (take 50 (crGained r)),
                  "gainedCount" .= length (crGained r),
                  "reordered" .= crReordered r
                ]
  where
    unread why = Aeson.object ["verdict" .= ("unjudged" :: Text), "why" .= why]
