module Shape.Scale where

scale ::
  -- | How much larger to make it.
  Double -> -- never negative
  -- a factor below one shrinks it
  Shape ->
  Shape
scale _ s = s

data Box = Box
  { width :: Double
    -- measured inside the border
    -- ^ How wide the box is.
  , height :: Double
  }
