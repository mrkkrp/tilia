{-# LANGUAGE DataKinds #-}

module Thermostat.Offset where

-- A block comment after a minus, a backslash or a tick, which take no space
-- after them, is held off both what it follows and what follows it.
offset :: Int -> Int
offset reading = - {- below zero -} reading

calibrate :: [Int] -> [Int]
calibrate = map (\ {- each reading -} r -> r - 1)

type Units = Proxy ' {- the default -} Celsius
