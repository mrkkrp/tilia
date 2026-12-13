module Cipher.Rounds where

rounds :: Int -> Int -> Int
rounds a b =
    let c = a + b in {- first round -}
    let d = c * a in {- second round -}
    let e = d - b
     in e * 2
