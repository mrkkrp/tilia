module Data.Ring (zero, one, double) where

zero :: Int
zero = 0
{-# NOINLINE zero #-}

one :: Int
one = 1
{-# NOTINLINE one #-}

double :: Num a => a -> a
double x = x + x
{-# SPECIALISE NOTINLINE double :: Int -> Int #-}
{-# SPECIALISE NOINLINE double :: Integer -> Integer #-}
