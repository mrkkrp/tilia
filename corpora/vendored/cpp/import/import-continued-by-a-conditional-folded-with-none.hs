{-# LANGUAGE CPP #-}
module Terminal.Lookup where

import Prelude hiding (lookup)
import Prelude
#if MIN_VERSION_base(4,8,0)
  hiding (lookup)
#else
  hiding (filter)
#endif
import Data.List (nub)
import Data.List
#if MIN_VERSION_base(4,8,0)
  (sortOn)
#endif
import Data.Map (Map)
import Data.Map
#if MIN_VERSION_containers(0,5,0)
  hiding (filter)
#endif

names :: Map Int String
names  =  empty
