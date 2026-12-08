module Main where

plugins :: [String]
plugins =
    let pId = "cabal"
     in describe pId
            : let pId = "fourmolu" in describe pId
            : "pragmas"
            : let pId = "retrie" in describe pId
            : []

leading :: [Int]
leading =
    0
        : let a = 1 in a
        : let b = 2 in b
        : []

inTheUsualStyle :: String
inTheUsualStyle =
    "a"
        <> let x = "b"
            in x
                <> "c"
