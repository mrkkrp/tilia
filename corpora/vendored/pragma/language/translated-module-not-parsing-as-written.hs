{-# OPTIONS_GHC -F -pgmFhsx2hs #-}
module Kiln.Page (page) where

import HSP

-- GHC reads the module as translated by hsx2hs, so the XML need not parse
-- as Haskell, and the module is left as written.
page :: XMLGenerator m => XMLGenT m (XMLType m)
page = <p class="glaze">Celadon</p>
