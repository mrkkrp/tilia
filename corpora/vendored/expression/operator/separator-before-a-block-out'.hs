-- An equation hangs on a block after any operator that separates, as ($)
-- does, by its fixity rather than its name: ($!) and seq, which are infixr
-- 0 too, let the block stay on the equation's line.
module Store.Fill where

load path = withFile path $ \handle -> do
    size <- hFileSize handle
    readChunks handle size

force path = withFile path $! do
    touch path
    readAll path

fill v s = v `seq` do
    n <- foldM put 0 s
    pure (slice 0 n v)
