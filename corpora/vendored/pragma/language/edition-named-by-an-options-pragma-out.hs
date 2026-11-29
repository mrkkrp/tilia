{-# OPTIONS_GHC -XHaskell2010 #-}
{-# LANGUAGE GHC2021 #-}

module Kiln.Edition where

-- GHC compiles a module under the edition named last, whichever pragma
-- names it, so the options naming Haskell2010 stay above GHC2021.
fire :: Int
fire = 1
