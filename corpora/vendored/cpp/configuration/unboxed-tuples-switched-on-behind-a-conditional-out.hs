{-# LANGUAGE CPP #-}
#ifdef FAST
{-# LANGUAGE UnboxedTuples #-}
#endif

-- Parentheses that hold no # print alike with unboxed tuples on or off, so
-- no configuration needs its own copy of the code around them. Those that
-- begin with # keep the space after the opening parenthesis in every
-- configuration, as one of them reads (# as a bracket.
module Data.Interval (width, compose) where

width :: Interval -> Int
width (Interval low high) = abs (high - low)

( #.) :: (b -> c) -> (a -> b) -> a -> c
f #. g = f . g

compose :: [Int -> Int] -> Int -> Int
compose = foldr ( #.) id
