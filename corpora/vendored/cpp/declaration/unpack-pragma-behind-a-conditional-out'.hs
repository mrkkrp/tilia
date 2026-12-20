{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}

module Queue.Popped where

data Popped a
    = Popped
#if __GLASGOW_HASKELL__ >= 906
        {-# UNPACK #-}
#endif
        !(Maybe a)
        !Int

data Cursor = Cursor
    { cursorRow
#ifdef WITH_UNPACKED_ROWS
        :: {-# UNPACK #-}
#else
        :: {-# NOUNPACK #-}
#endif
        !Int
    , cursorColumn :: !Int
    }

data Step where
    Step ::
#if __GLASGOW_HASKELL__ >= 906
        {-# UNPACK #-}
#endif
        !Int -> Step
