{-# LANGUAGE GADTs #-}

-- The brackets GHC drops from a result type with a kind signature come
-- back under its Haddock too.
module Stack.Frame where

import Data.Kind (Type)

data Frame where
    Push
        :: Int
        -> ( Frame :: Type
           )
        -- ^ The frame after a push.
    Pop
        :: ( Frame :: Type
           )
        -- ^ The frame after a pop.
    Peek
        :: Int
        -> ( Frame :: Type
           )
        -- ^ The frame on top.
