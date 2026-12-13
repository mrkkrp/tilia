{-# LANGUAGE DataKinds #-}

module Thermostat.Offset where

-- A block comment can follow a minus, a backslash or a tick, which take no
-- space after them.
offset :: Int -> Int
offset reading = - {- below zero -} reading

calibrate :: [Int] -> [Int]
calibrate = map (\ {- each reading -} r -> r - 1)

type Units = Proxy ' {- the default -} Celsius
