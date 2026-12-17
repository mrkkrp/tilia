-- An operand of a command chain that a block hangs after breaks where the
-- line they share runs past column 80, as in a chain of expressions.
{-# LANGUAGE Arrows #-}

module Circuit.Watch where

import Control.Arrow (returnA, (<+>))

watch = proc x ->
    ( record
        -<
            describeTheSignal (signalStrength x) (signalPhase x) (sampleRate x)
    )
        <+> do
            y <- sense -< x
            returnA -< y
