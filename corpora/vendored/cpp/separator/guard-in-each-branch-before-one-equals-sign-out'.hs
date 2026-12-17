{-# LANGUAGE CPP #-}

module Data.Set.Refined (disjoint) where

disjoint :: Maybe DisjointProof
disjoint
    |
#if MIN_VERSION_containers(0, 5, 11)
      Set.disjoint (reflect $ Proxy @s) (reflect $ Proxy @t) =
#else
      Set.null $ Set.intersection (reflect $ Proxy @s) (reflect $ Proxy @t) =
#endif
        Just $ DisjointProof unsafeSubsetWith2
    | otherwise = Nothing
