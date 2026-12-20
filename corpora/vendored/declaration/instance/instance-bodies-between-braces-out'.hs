{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

module Shelf.Instances where

instance Container [a] where { empty = []; insert = (:) }

instance Num Level where { fromInteger 0 = Low; fromInteger _ = High }

instance Show Level where { show = label where label _ = "level" }

instance Store Int where { data Key Int where { K :: Key Int }; get = at }

instance Collection [a] where
    { type Item [a] = a
    ; size = go 0
        where
            go n [] = n
            go n (_ : xs) = go (n + 1) xs
    ; null = isEmpty
    }

instance Bialgebra Shuffle where {}

instance Print Double where
    { {-# INLINE render #-}
    ; render p x = parenWhen (p > 6 && x < 0) (double x)
    }

instance Plain Int where pick = 0; keep = id
