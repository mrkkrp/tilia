{-# LANGUAGE CPP #-}

-- A conditional two deep among bindings lined up after a let, which leave
-- the conditional around them in two, is put back once.
module Data.Witness.Detail where

trace :: Witness a -> IO ()
trace w = do
    let name = "witness"
#if WITNESS_DEBUG
        shown = show (Debugged w)
#if TRACE_DETAIL
        detail = describe w
#if __GLASGOW_HASKELL__ >= 810
        origin = locate w
#endif
#endif
#endif
#if WITNESS_DEBUG
    putStrLn shown
#endif
    putStrLn name
