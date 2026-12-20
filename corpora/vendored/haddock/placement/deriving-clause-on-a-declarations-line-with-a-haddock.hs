{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}

module Pottery.Order where

data Ratio a = !a :% !a deriving Eq -- ^ Compared term by term.

newtype Weight = Weight Int {- ^ In grams. -} deriving newtype Num

data Batch where Batch :: Int -> Batch deriving (Eq, Show) -- ^ Shown with its size.
