{-# LANGUAGE CPP #-}
#ifdef __GLASGOW_HASKELL__
{-# LANGUAGE UnboxedTuples #-}
#endif

-- Parentheses that hold no # print alike with unboxed tuples on or off, so
-- no configuration needs its own copy of the code around them.
module Data.Interval (width) where

width :: Interval -> Int
width (Interval low high) = abs (high - low)
