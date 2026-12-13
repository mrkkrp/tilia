{-# LANGUAGE BangPatterns #-}

module Gradient.Run where

run :: Int -> Int
run inputs =
    let -- evaluated in full before anything else allocates
        !result = step inputs in
    let size = result * 2
     in size + 1
