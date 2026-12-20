{-# LANGUAGE CPP #-}

module Stan.Pattern.Type (pairPattern, tupleArity) where

-- | 'PatternType' for pair @(,)@.
pairPattern :: (String, String)
#if __GLASGOW_HASKELL__ < 908
pairPattern = ("(,)", ghcTuple)
#elif __GLASGOW_HASKELL__ >= 908
pairPattern = ("Tuple2", ghcTuple)
#endif
    where
#if __GLASGOW_HASKELL__ < 906
        ghcTuple = "GHC.Tuple"
#elif __GLASGOW_HASKELL__ < 910
        ghcTuple = "GHC.Tuple.Prim"
#else
        ghcTuple = "GHC.Tuple"
#endif

tupleArity :: Int
tupleArity =
    1
#if defined(WIDE_TUPLES)
        + 63
#elif !defined(WIDE_TUPLES)
        + 1
#endif
