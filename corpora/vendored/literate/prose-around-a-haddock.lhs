Prose between a Haddock and what it documents, or right above a Haddock,
stays where it was written.

> module Loom.Frames (frames, size) where

> -- | Every frame.

The frames are kept sorted.

> frames :: [Int]
> frames = [ 1,2 , 3 ]

The size comes next.

> -- | How many frames there are.
> size = length frames
