-- A cost centre broken after its pragma puts what it covers a step in
-- from the line the pragma is on, which keeps it inside a statement whose
-- line the pragma shares.
module Profile.Report where

report name = run name
    where
        run fl_name = do
            (g, mAg, common_options) <- case {-# SCC "Mangler" #-}
                mangler fl_name abssyn of
                Left s -> die (unlines s ++ "\n")
                Right gd -> return gd
            result <-
                {-# SCC "Second" #-}
                    someLongFunctionName fl_name abssyn more arguments here
            {-# SCC "Statement" #-}
                someLongFunctionName
                    fl_name
                    abssyn
                    more
                    arguments
                    here
                    and
                    there
            pure (g, result)

summary xs =
    {-# SCC "summary" #-}
        someLongFunctionName xs abssyn more arguments here and there
