{-# LANGUAGE CPP #-}

module Network.Retry where

shouldRetry :: Bool
shouldRetry =
  timedOut
#ifdef WITH_TLS
#ifdef WITH_RENEGOTIATION
    || renegotiating
#endif
#endif
    && attemptsLeft
