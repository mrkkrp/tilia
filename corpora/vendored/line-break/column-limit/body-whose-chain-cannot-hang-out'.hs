-- A body after = or -> whose chain cannot hang or trail beside it goes on
-- the next line, where the chain may hang again, rather than leading there.
module Loom.Warp where

warp threads =
    describe "the warp, threaded and tensioned on the loom, ready" $ do
        pure threads

weft threads = when (length threads > threshold && all isTaut threads) $
    forM_ threads $ \t -> do
        spin t

pick loom = case loom of
    Just shuttle ->
        withShuttle "the shuttle, wound with the weft and ready to throw"
            $ \s -> do
                pure s
    Nothing -> pure ()
