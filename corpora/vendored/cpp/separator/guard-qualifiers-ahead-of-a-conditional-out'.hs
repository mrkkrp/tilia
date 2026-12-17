{-# LANGUAGE CPP #-}

module Foreign.Storable.Generic.Plugin.Internal.Helpers (isProxy) where

isProxy :: TyCoVarBinder -> Bool
isProxy (Bndr tycovar flag)
    | isTyCoVar tycovar
#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
    , FunTy _ _ bool star <- varType tycovar =
#else
    , FunTy bool star <- varType tycovar =
#endif
        True
    | otherwise = False
