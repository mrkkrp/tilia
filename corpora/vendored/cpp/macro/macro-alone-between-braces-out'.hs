{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

module Shelf.Sized where

#define SIZE_SIGNATURE(name) name :: a -> Int
#define SIZE(n) size _ = n
#define SHELF(name) name :: Shelf
#define WIDTH(ty, width) Width ty = width
#define DOUBLED(name) name = 2 * thickness

class Sized a where
    {
    SIZE_SIGNATURE(size)
    }

instance Sized Int where
    {
    SIZE(8)
    }

instance Sized Bool where
    { -- A flag takes a whole byte.
    SIZE(1)
    }

data Shelf where
    {
    SHELF(Oak)
    }

type family Width a where
    {
    WIDTH(Int, Bool)
    }

depth :: Int -> Int
depth thickness = twice
    where
        {
        DOUBLED(twice)
        }
