{-# LANGUAGE Arrows #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE UnboxedTuples #-}

-- With unboxed tuples on, a command in parentheses that begins with a label
-- keeps the space after the opening parenthesis, so that the two do not
-- read as the opening of an unboxed tuple.
module Circuit.Probe where

import Control.Arrow (returnA)

probe = proc signal -> ( #sample -< signal)

tapped = proc signal -> do
    level <- ( #measure signal -< signal)
    returnA -< level
