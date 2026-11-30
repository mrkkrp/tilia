{-# LANGUAGE GADTs #-}

-- The brackets GHC drops from a result type with a kind signature come
-- back under its Haddock too.
module Stack.Frame where

import Data.Kind (Type)

data Frame where
  Push ::
    Int ->
    -- | The frame after a push.
    (Frame :: Type)
  Pop ::
    -- | The frame after a pop.
    (Frame :: Type)
  Peek :: Int -> {- | The frame on top. -} (Frame :: Type)
