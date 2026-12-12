{-# LANGUAGE OverloadedStrings #-}

-- | Tables of answers, each worked out once however many threads ask for
-- it.
module Tilia.MemoSpec (spec) where

import Control.Concurrent
  ( forkIO,
    newEmptyMVar,
    putMVar,
    readMVar,
    takeMVar,
    threadDelay,
  )
import Control.Exception (throwIO)
import Control.Monad (replicateM)
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import System.Timeout (timeout)
import Test.Hspec

import Tilia.Memo

spec :: Spec
spec = describe "a table of answers" $ do
  it "works an answer out once, however many threads ask for it" $ do
    memo <- newMemo =<< newFlights
    runs <- newIORef (0 :: Int)
    let work = do
          threadDelay 10000
          atomicModifyIORef' runs (\n -> (n + 1, n + 1))
    answers <- replicateM 16 newEmptyMVar
    for_ answers $ \answer ->
      forkIO (memoized memo 0 "a" work >>= putMVar answer)
    traverse takeMVar answers `shouldReturn` replicate 16 1
    readIORef runs `shouldReturn` 1

  it "keeps the answer it worked out" $ do
    memo <- newMemo =<< newFlights
    _ <- memoized memo 0 "a" (pure (1 :: Int))
    memoized memo 0 "a" (pure 2) `shouldReturn` 1

  it "gives a thread asking for what it is working out the stand-in" $ do
    memo <- newMemo =<< newFlights
    memoized memo 0 "a" ((+ 10) <$> memoized memo 0 "a" (pure (1 :: Int)))
      `shouldReturn` 10

  it "waits for another table's answer under the same key" $ do
    flights <- newFlights
    one <- newMemo flights
    other <- newMemo flights
    oneOwned <- newEmptyMVar
    otherOwned <- newEmptyMVar
    answer <- newEmptyMVar
    _ <- forkIO $ do
      () <- readMVar oneOwned
      memoized
        other
        0
        "a"
        (putMVar otherOwned () >> memoized one 0 "a" (pure 2))
        >>= putMVar answer
    let work = do
          putMVar oneOwned ()
          () <- readMVar otherOwned
          threadDelay 100000
          pure (1 :: Int)
    memoized one 0 "a" work `shouldReturn` 1
    timeout 10000000 (takeMVar answer) `shouldReturn` Just 1

  it "gives one of two threads waiting on each other the stand-in" $ do
    memo <- newMemo =<< newFlights
    aOwned <- newEmptyMVar
    bOwned <- newEmptyMVar
    let asking owned other key value = do
          putMVar owned ()
          () <- readMVar other
          (+ value) <$> memoized memo 0 key (pure (1 :: Int))
    a <- newEmptyMVar
    b <- newEmptyMVar
    _ <-
      forkIO $
        memoized memo 0 "a" (asking aOwned bOwned "b" 10) >>= putMVar a
    _ <-
      forkIO $
        memoized memo 0 "b" (asking bOwned aOwned "a" 20) >>= putMVar b
    timeout 10000000 ((,) <$> readMVar a <*> readMVar b)
      >>= (`shouldSatisfy` (`elem` [Just (30, 20), Just (10, 30)]))

  it "files the stand-in where the work throws" $ do
    memo <- newMemo =<< newFlights
    memoized memo 0 "a" (throwIO (userError "gone"))
      `shouldThrow` anyIOException
    answer <- newEmptyMVar
    _ <- forkIO (memoized memo 0 "a" (pure (1 :: Int)) >>= putMVar answer)
    timeout 10000000 (takeMVar answer) `shouldReturn` Just 0
