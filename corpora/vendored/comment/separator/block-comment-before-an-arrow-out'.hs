module M where

-- A block comment written before an arrow stays before it where arrows
-- lead their lines, whichever end of a line the arrow was written at.
trailingArrow
    :: String
    {- the rest of the input -} -> Bool
leadingArrow
    :: String
    {- the rest of the input -} -> Bool
beforeAContextArrow
    :: Show a
    {- to print it -} => a
    -> String
beforeTheColons
    {- the only one -} :: Int
beforeTheDot
    :: forall a
    {- of any kind -} . a
    -> a
