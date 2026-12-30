{-# LANGUAGE CPP #-}

-- A bracket written outside a conditional goes into each branch with what
-- it chooses, which is broken there where it runs past column 80, the same
-- on every pass.
module Primes.Table (prime, primeAt) where

prime :: Int -> Int
prime k =
    fromIntegral
        ( wordToInt
#ifdef WORDS_BIGENDIAN
            ( byteSwap16
                (word16ToWord (indexWord16OffAddress smallPrimeTableAddress k))
            )
#else
            (word16ToWord (indexWord16OffAddress smallPrimeTableAddress k))
#endif
        )

primeAt :: Int -> Int
primeAt k =
    fromIntegral
        ( wordToInt
#ifdef WORDS_BIGENDIAN
            ( byteSwap16
                (word16ToWord (indexWord16OffAddress smallPrimeTableAddress k))
            )
#else
            (word16ToWord (indexWord16OffAddress smallPrimeTableAddress k))
#endif
        )
