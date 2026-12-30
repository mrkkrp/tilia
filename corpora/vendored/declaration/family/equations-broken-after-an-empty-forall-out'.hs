{-# LANGUAGE TypeFamilies #-}

module Container where

type family Inner c where
    forall
        . Inner (Indexed Int Bool Char Double Float Word Integer Ordering) =
            Maybe Int
    forall a
        . Inner [a] = a
    Inner c = c

type family Outer c

type instance
    forall
        . Outer (Indexed Int Bool) = (Int, Bool)

class Store s where
    type Key s
    type
        forall
            . Key [s] = Int

instance Store Bag where
    type
        forall
            . Key Bag = Word
