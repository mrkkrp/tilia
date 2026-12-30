A module written with bird tracks keeps its prose as written, and its code
is formatted as a module of its own would be, each line behind a track.

> module Loom.Frames (frames, size) where
> import Data.List (sort)


Prose between declarations stays between them, with one blank line on each
side of it.

> frames :: [Int]
> frames = sort [ 3,1 , 2 ]
> size = length frames

The prose below all the code stays below it.
