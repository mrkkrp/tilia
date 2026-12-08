module Main where

plugins :: [String]
plugins =
    "first"
        -- The second plugin.
        : let pId = "second" in describe pId
        -- The third plugin.
        : let pId = "third" in describe pId
        : []
