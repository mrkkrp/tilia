-- A block comment after an = stays on its line when the chain after it
-- goes to the next line, the same on every pass.
module Bench.Contiguity where

contiguityBench ratios bins = {-es `deepseq`-}
    env (return (map unzip6 bins)) $ \dat ->
        bgroup "contiguity" (concatMap (mkBench dat) (zip ratios [0 ..]))
