{-# LANGUAGE MultiWayIf #-}

-- A multi-way if takes in every line at the column of its guards, since
-- its block generates no semicolons, so an operator after it puts its
-- guards on lines of their own a step further in, and a signature after it
-- goes on a line of its own, left of them.
module Weather.Report where

import Control.Applicative ((<|>))

summary t =
    if
            | t > 30 -> "hot"
            | otherwise -> "mild"
        <> suffix

forecast t =
    if
            | t > 30 -> hot
            | otherwise -> mild
        $ today

pick t = do
    if
            | t > 30 -> hot
            | otherwise -> mild
        `orElse` fallback
    report

outlook t =
    if
            | t > 30 -> hot
            | otherwise -> mild
        <> extra
        <|> spare <> other

reading t =
    ( if
        | t > 30 -> 1
        | otherwise -> 0
      :: Int
    )
