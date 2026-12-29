{-# LANGUAGE MultiWayIf #-}

module Weather.Gauge where

level t = if { | t > 30 -> 2 | t > 10 -> 1 | otherwise -> 0 } + base

reading t = if { | t > 30 -> hot | otherwise -> mild } :: Reading

pick t = if { | t > 30 -> hot | otherwise -> mild } `orElse` fallback

labels ts = [if { | t > 30 -> "hot" | otherwise -> "mild" } | t <- ts]

scale t = if { | t > 30 -> (* 2) | otherwise -> id } t

advice t w =
    if
        { | t > 30 ->
            if
                { | w > 20 -> "stay in, it is windy"
                  | otherwise -> "stay in"
                }
          | otherwise -> "go out"
        }

describe t =
    if
            { | t > 30 -> "hot enough to stay inside"
              | t < 0 -> "cold enough to wrap up"
            }
        <> suffix

outlook t =
    if
        -- by the reading
        { | t > 30 -> hot
          | otherwise -> mild
        }
