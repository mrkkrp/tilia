{-# LANGUAGE CPP #-}

module Network.Retry where

shouldRetry :: Bool
shouldRetry =
    timedOut
#ifdef WITH_TLS
#ifdef WITH_RENEGOTIATION
        || renegotiating
            && attemptsLeft
#else
        && attemptsLeft
#endif
#else
        && attemptsLeft
#endif
