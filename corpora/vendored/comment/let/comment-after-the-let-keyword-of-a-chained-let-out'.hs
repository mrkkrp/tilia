{-# LANGUAGE BangPatterns #-}

module Gradient.Run where

run :: Int -> Int
run inputs =
    let !result = step inputs in -- evaluated in full before anything else allocates
    let size = result * 2
     in size + 1
