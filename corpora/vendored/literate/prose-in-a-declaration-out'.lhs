Prose may stand between the parts of a declaration, such as the bindings of
a where.

> module Loom.Frames (frame) where

> frame n = top ++ bottom
>     where
>         top = replicate n '-'

The bottom of the frame mirrors its top.

>         bottom = reverse top
