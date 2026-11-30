{-# LANGUAGE CPP #-}
module Track.Gauge where

data Gauge
  = -- | How wide the rails are.
    Int -- millimetres
    -- measured between the rails
    :<> Int -- ^ How heavy the rails are.

data Track
  = Track
#if defined(METRIC)
      -- in metres
      Double -- ^ How long the track is.
#else
      -- in feet
      Int -- ^ How long the track is.
#endif
      Bool
