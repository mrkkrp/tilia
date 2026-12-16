{-# LANGUAGE TemplateHaskell #-}

-- A quotation whose body ends with a symbol character keeps a space before
-- its closing bracket, as the two would read as one operator.
module Chain.Quoted where

fixities = [d| infixl 6 +++ |]

method = [d| class Joinable a where infixr 5 <+> |]

local = [d| joined = x +++ y where infixl 6 +++ |]

kinded = [| Proxy :: Proxy * |]

typedKinded = [|| Proxy :: Proxy * ||]

plain = [d| joined = x ++ y |]
