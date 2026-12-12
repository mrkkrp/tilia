{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NegativeLiterals #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeAbstractions #-}

module Stream.Step where

ignoring :: a -> b -> a
ignoring = \ ~x  ~_ -> x

forcing :: Int -> Int -> Int
forcing = \ !acc  !x -> acc + x

quoted :: Int -> Int
quoted = \ $([p|n|]) -> n + 1

isMinusOne :: Int -> Bool
isMinusOne = \ -1 -> True

typed :: forall a. a -> a
typed = \ @b (x :: b) -> x

matched :: String -> Bool
matched = \ [re|a+|] -> True
