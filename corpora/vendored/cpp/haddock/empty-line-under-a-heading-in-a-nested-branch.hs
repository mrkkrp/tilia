{-# LANGUAGE CPP #-}

module Bakery.Oven where

#ifdef STEAM
#if MIN_VERSION_bakery(2,0,0)
-- * Steam injection

#endif
-- the oven vents before the loaves go in
#endif
bake :: Int -> Int
bake = (+ 20)
