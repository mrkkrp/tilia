{-# LANGUAGE MultilineStrings #-}

module Plugin.Script where

foreign export javascript
    """
    pluginArea
    """
    area :: Int -> Int -> Int

foreign export ccall
    "plugin_\
    \offset"
    offset :: Int -> Int -> Int

area :: Int -> Int -> Int
area = (*)

offset :: Int -> Int -> Int
offset = (+)
