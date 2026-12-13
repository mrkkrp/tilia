{-# LANGUAGE CPP #-}

-- An export only some configurations have, written first with the comma
-- after it, keeps the comma after it where documentation comes next.
module Bakery.Counter
    (
#ifdef WITH_TILL
      till,
#endif

      -- * Loaves

      -- ** Rye
      rye
    , sourdough
    )
where

till :: Till
till = Till

rye, sourdough :: Loaf
rye = Loaf
sourdough = Loaf
