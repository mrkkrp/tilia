-- The lines of a block comment or a block Haddock keep their indentation
-- against each other when some are written left of its opener, and a -}
-- on a line of its own keeps its place against the opener.
module Kiln.Schedule where

class Firing f where
    {- | How long a firing takes, for example:

    @
    schedule = Schedule {
      rampUp = 3, hold = 2 }
    @
    -}
    duration :: f -> Int

cool :: Int -> Int
cool t = rest
    where
        rest = t - 1
        {- An older version:
        coolSlowly t =
          go t
          where
            go 0 = 0
            go n = go (n - 1)
        -}
