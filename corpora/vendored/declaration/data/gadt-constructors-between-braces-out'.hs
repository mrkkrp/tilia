{-# LANGUAGE GADTs #-}

module Shelf.Signals where

data Unit where { Unit :: Unit }

data Signal where { Wait :: Signal; Go :: Int -> Signal } deriving (Show)

data Light where
    { Red :: Light
    ; Green :: Light
    }

data Never where {}

data Level where Low :: Level; High :: Level

data Step where Up :: Step; Down :: Step deriving (Show)
