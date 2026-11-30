module Shape.Scale where

scale
    :: Double -- never negative
    -- a factor below one shrinks it

    -- ^ How much larger to make it.
    -> Shape
    -> Shape
scale _ s = s

data Box = Box
    { width :: Double
      -- measured inside the border

      -- ^ How wide the box is.
    , height :: Double
    }
