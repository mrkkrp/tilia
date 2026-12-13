module Lexer.Number where

whole :: String -> Int
whole s =
  let digits = drop 2 s
   in -- split off what comes before the point
      let part = takeWhile (/= '.') digits
       in length part
