{-# LANGUAGE Arrows #-}
{-# LANGUAGE RecursiveDo #-}

-- A let that ends its line with in and begins a statement does not chain
-- the next let under it, where that let would begin another statement; the
-- lets after it chain as usual.
module Loom.Shuttle where

weave :: Thread -> IO ()
weave thread = do
    let warp = tension thread
     in let weft = twist warp in
        let cloth = interlace warp weft
         in press cloth
    rec let shed = open beam
         in let beam = lift shed
             in beat beam
    done thread

shuttle :: Loom Thread Thread
shuttle = proc thread -> do
    let warp = tension thread
     in let weft = twist warp
         in pass -< (warp, weft)
    returnA -< thread
