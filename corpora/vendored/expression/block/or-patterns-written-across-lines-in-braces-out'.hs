{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}

module Shape.Sides where

sides :: Shape -> Int
sides s = case s of
    { Square;
      Rectangle -> 4
    ; Triangle -> 3
    ; _ -> 0
    }

isPolygon :: Shape -> Bool
isPolygon = \case
    { Square;
      Rectangle;
      Triangle -> True
    ; _ -> False
    }

describe :: Shape -> String
describe s = case s of
    { Square; Rectangle
        | regular s -> "a regular quadrilateral"
        | otherwise -> "a quadrilateral"
    ; _ -> "something else"
    }

area :: Shape -> Double
area s = case s of
    Square
    Rectangle ->
        width s * height s * scaleOf (currentDrawing s) (currentLayer s)
    _ -> 0
