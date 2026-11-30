module Loom.Shuttle where

pass :: Int -> Int
pass n = case -- the weft count
    n of {- never negative -}
    _ -> n + 1

throw :: Int -> Int
throw n = case -- one per row
    n {- before the beat -} of
    _ -> n
