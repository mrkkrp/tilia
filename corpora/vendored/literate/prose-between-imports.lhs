Prose between imports parts them into groups, each sorted on its own.

> module Loom.Frames (frames) where

> import Data.Maybe (fromMaybe)
> import Data.List (sort)

The characters come from here.

> import Data.Char (isDigit)
> import Control.Monad (when)

> frames = sort [ 3,1 , 2 ]
