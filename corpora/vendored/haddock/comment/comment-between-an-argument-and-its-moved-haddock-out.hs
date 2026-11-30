module Shape.Scale where

scale ::
  -- | How much larger to make it.
  Double -> -- never negative
  -- a factor below one shrinks it
  Shape ->
  Shape
scale _ s = s

data Box = Box
  { -- | How wide the box is.
    width :: Double,
    -- measured inside the border
    height :: Double
  }
