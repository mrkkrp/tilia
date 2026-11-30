module Shelf.Record where

data Shelf = Shelf
    { width
      , height :: Int
    , leftEdge, rightEdge
        :: Maybe Bracket
    , topLabel
      , bottomLabel :: Either LabelPrintingError (Maybe LabelText, Colour)
    }
