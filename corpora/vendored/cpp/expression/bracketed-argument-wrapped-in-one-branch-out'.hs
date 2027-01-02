{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}

module Happy where

happyIndexOffAddr :: HappyAddr -> Happy_Int -> Happy_Int
happyIndexOffAddr (HappyA# arr) off =
#if __GLASGOW_HASKELL__ >= 901
    Happy_GHC_Exts.int32ToInt# -- qualified import because it doesn't exist on older GHC's
#endif
#ifdef WORDS_BIGENDIAN
    ( -- The CI of `alex` tests this code path
      Happy_GHC_Exts.word32ToInt32#
        ( Happy_GHC_Exts.wordToWord32#
            ( Happy_GHC_Exts.byteSwap32#
                ( Happy_GHC_Exts.word32ToWord#
                    ( Happy_GHC_Exts.int32ToWord32#
                        (Happy_GHC_Exts.indexInt32OffAddr# arr off)
                    )
                )
            )
        )
    )
#else
    (Happy_GHC_Exts.indexInt32OffAddr# arr off)
#endif
