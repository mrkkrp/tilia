Prose inside a region that a {- TILIA_OFF -} leaves as written stays there
along with the code.

> module Loom.Frames (frames, size, total) where

> {- TILIA_OFF -}
> frames   =   [ 1 ,   2 ]

The size of the frames, also left as written.

> size   =   length frames
> {- TILIA_ON -}

> total   =   sum frames
