{-# LANGUAGE TemplateHaskell #-}

module Grid.Braced where

sizes = [d|{ width = 80; height = 24 }|]

limits =
    [d|
        { maxWidth :: Int
        ; maxWidth = 200
        }
        |]
