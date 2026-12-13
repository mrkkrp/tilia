{-# LANGUAGE CPP #-}

module Schema.Enum (declarations) where

declarations =
    [ dataD
#if MIN_VERSION_template_haskell(2,11,0)
        Nothing
#endif
        constructors
#if MIN_VERSION_template_haskell(2,11,0)
#if MIN_VERSION_template_haskell(2,12,0)
        $ pure
#endif
        $ map
            conT
            classes
#else
        $ classes
#endif
    , instanceD
    ]
