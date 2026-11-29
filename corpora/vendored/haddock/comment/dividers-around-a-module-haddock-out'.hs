-----------------------------------------------------------------------------
-- |
-- Module      :  Data.Orchard
-- License     :  BSD-style (see the file LICENSE)
--
-- Trees, the fruit they bear, and when to pick it.
----------------------------------------------------------------------------
module Data.Orchard
    ( Tree (..)
    , ripe
    )
where

data Tree = Apple | Pear

ripe :: Tree -> Bool
ripe _ = True
