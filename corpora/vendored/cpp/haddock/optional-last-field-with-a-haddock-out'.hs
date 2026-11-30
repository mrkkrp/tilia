{-# LANGUAGE CPP #-}

module Kiln.Firing where

-- The fields before a field only some configurations have come out once,
-- in front of the conditional, where that field has a Haddock, written
-- after it or before it.
data Firing = Firing
    { cone :: Int
#if defined(GAS)
    , reduction :: Bool
      -- ^ Whether the flame is starved of air.
#endif
    }

data Schedule = Schedule
    { ramp :: Int
#if defined(GAS)
    , soak :: Int
      -- ^ Minutes the kiln holds at the top.
#endif
    }

data Log = Log
    { entries :: [String]
#if defined(GAS)
      -- read off the gauge
    , pressure :: Int
      -- ^ In millibar.
#endif
    }
