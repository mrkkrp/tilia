{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}

module Pottery.Order where

data Ratio a = !a :% !a
    deriving
        ( -- | Compared term by term.
          Eq
        )

newtype Weight
    = -- | In grams.
      Weight Int
    deriving newtype (Num)

data Batch where
    Batch :: Int -> Batch
    deriving
        ( Eq
        , -- | Shown with its size.
          Show
        )
