{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}

module Pottery.Wheel where

import Data.Kind (Type)

class Spin a where
    speed
        :: a
        -> Int
        -- ^ In turns a minute.

class Centre a where
    type Lump a :: Type
    centre
        :: Lump a
        {- ^ Wedged. -}
        -> a

class Throw a b | a -> b where
    throw
        :: a
        {- ^ The clay. -}
        -> b
    trim :: b -> b
