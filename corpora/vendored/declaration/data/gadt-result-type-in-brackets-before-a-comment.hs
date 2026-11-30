{-# LANGUAGE GADTs #-}

-- A comment after the brackets of a result type stays with the type, ahead
-- of a Haddock that goes under it.
module Stack.Frame where

data Frame where
  Push :: Int -> {- | The frames above. -} (Maybe Frame) -- not empty
