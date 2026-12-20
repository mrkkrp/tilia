{-# LANGUAGE CPP #-}

module Ledger.Compat (module X) where

import Data.Functor as X ((<&>))
import Data.List as X
    ( sortOn
#if MIN_VERSION_base(4,19,0)
    , unsnoc
#endif
    )
import Data.Functor as X (($>))
