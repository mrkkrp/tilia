module Main where

bindings :: [Int]
bindings =
    0
        : let a = 1
              b = 2
           in a
        : 3
        : []

tooLongForItsLine :: [String]
tooLongForItsLine =
    "first"
        : let pluginIdentifier = "cabalHaskellIntegration"
           in describeThePlugin pluginIdentifier
        : []
