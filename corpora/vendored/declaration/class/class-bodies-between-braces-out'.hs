{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}

module Shelf.Braced where

class Container f where { empty :: f; insert :: Elem f -> f -> f }

class Collection f where
    { type Item f
    ; type Item f = Int
    ; size :: f -> Int
    ; default size :: (Foldable t, f ~ t a) => f -> Int
    ; size = length
    }

class Monad m => Store s m | m -> s where { load :: m s; save :: s -> m () }

class Marker a where {}

class Pending a where
    { -- Members to come.
    }

class Plain a where pick :: a; keep :: a -> a
