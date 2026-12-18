{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}

-- A let that ends a guard goes between braces where its = or -> was
-- written on a later line, since on the let's line only a parse error ends
-- its bindings and an = after a signature continues the signature. Where
-- the = or -> follows the let on its line, or a comma does, the let needs
-- none.
module Core.Utils where

mergeAlts alts
    | let { merged = foldr combine [] alts
          ; merged :: [Alt]
          } =
        merged

simplArg env arg | let env' = zapSubst env = simplExpr env' arg

rebuildCase scrut alts = case alts of
    [alt] | let (con, rhs) = splitAlt alt -> rebuild con rhs
    _ -> fallback scrut

pickCase n = if | let half = n `div` 2 -> half | otherwise -> n

lookupFloat = \cases
    | let found = Nothing -> found

stepUndefined machine = \case
    ctx
        | let undefined' =
                machine
                    { stack = stackOf ctx
                    , term = undefinedTerm
                    } ->
            resume undefined'
    _ -> Nothing

exprSize e
    | let { size = case e of
                Var _ -> 1
                App f a -> exprSize f + exprSize a
          } =
        size

isTrivial e
    | Just v <- isVar e
    , let ty = varType v
    , isTrivialType ty =
        True
    | otherwise = False
