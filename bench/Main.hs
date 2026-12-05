{-# LANGUAGE LambdaCase #-}

-- | Measure what formatting a fixed sample of modules, working out
-- fixities, and solving a plan cost, and check what that allocates and the
-- instructions it retires against the record kept in the repository.
module Main (main) where

import Data.Containers.ListUtils (nubOrd)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import Data.Traversable (for)
import Lynceus
import System.Exit (die)
import System.FilePath ((</>))

import Tilia.Bench.Cases
import Tilia.Bench.Fixity
import Tilia.Bench.Solve
import Tilia.Corpus (hackagePackages, obtain)

main :: IO ()
main = do
  examples <- obtain hackagePackages >>= either (die . T.unpack) pure
  sampled <- corpusSubjects examples >>= either (die . T.unpack) pure
  let subjects = sampled <> syntheticSubjects
  checking <-
    for [(s, check) | s <- subjects, Just check <- [subjectCheck s]] $
      \(s, check) -> do
        printed <- once (formatted s)
        pure (bench (named s) (withSetup printed (nf check)))
  ended <- withFixityBenchmarks $ \dir fixity -> do
    solve <- solveBenchmarks (dir </> "solve")
    let others = fixity <> solve
    defaultMain "bench/bench.record" $
      [ group
          "format"
          [ bench
              (named s)
              (withSetup (pure (subjectSource s)) (nfIO . subjectFormat s))
          | s <- subjects
          ],
        group "check" checking
      ]
        <> [ group
               (T.unpack stage)
               [ bench
                   (T.unpack (benchmarkName b))
                   (withSetupWhnf (benchmarkRun b) nfIO)
               | b <- others,
                 stageName (benchmarkStage b) == stage
               ]
           | stage <- nubOrd (stageName . benchmarkStage <$> others)
           ]
  either (die . T.unpack) pure ended

-- | The name of a subject's benchmarks.
named :: Subject -> String
named = T.unpack . subjectName

-- | What formatting a subject prints, which its check reads.
formatted :: Subject -> IO T.Text
formatted s =
  subjectFormat s (subjectSource s) >>= \case
    Just printed -> pure printed
    Nothing ->
      die ("Formatting declines " <> named s <> ", which is to be checked.")

-- | An action that gives what the given one gave the first time it ran.
once :: IO a -> IO (IO a)
once action = do
  done <- newIORef Nothing
  pure $
    readIORef done >>= \case
      Just a -> pure a
      Nothing -> do
        a <- action
        writeIORef done (Just a)
        pure a
