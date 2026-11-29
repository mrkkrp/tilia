-- A {- TILIA_OFF -} above the where of the module header is not between
-- top-level declarations, so it is not honoured, and the module is
-- declined.
module Loom.Warp
{- TILIA_OFF -}
  where

warp   =   [ 1 ,   2 ]
