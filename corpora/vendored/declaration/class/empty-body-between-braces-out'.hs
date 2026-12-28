{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

module Shelf.Marker where

class Marker a where {}

class Labelled a where
    {}

instance Marker Int where {}

instance Marker Bool where
    { -- A flag needs no label.
    }

data Empty where {}

data Missing where {} deriving (Show)

type family Label a where {}

type family Colour a where
    { -- No shelf is painted yet.
    }

width :: Int
width = 80 where {}
