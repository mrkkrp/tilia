{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}

module Pottery.Wheel where

import Data.Kind (Type)

class Spin a where
  speed ::
    a ->
    -- | In turns a minute.
    Int

class Centre a where
  type Lump a :: Type
  centre ::
    -- | Wedged.
    Lump a ->
    a

class Throw a b | a -> b where
  throw ::
    -- | The clay.
    a ->
    b
  trim :: b -> b
