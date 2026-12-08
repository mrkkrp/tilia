{-# LANGUAGE LambdaCase #-}

module Main where

otherOperator :: [String]
otherOperator =
    "a"
        <> let x = "b"
            in x
                : ["c"]

severalOperators :: [String]
severalOperators =
    "a"
        : let x = "b"
           in x
                <> "c"
                : []

beforeALayoutBlock :: [Int -> Int]
beforeALayoutBlock =
    id
        : let k = 1
           in \case
                0 -> k
                n -> n
                : []
