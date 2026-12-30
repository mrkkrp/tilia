Prose between imports parts them into groups, each sorted on its own.

> module Loom.Frames (frames) where

> import Data.List (sort)
> import Data.Maybe (fromMaybe)

The characters come from here.

> import Control.Monad (when)
> import Data.Char (isDigit)

> frames = sort [3, 1, 2]
