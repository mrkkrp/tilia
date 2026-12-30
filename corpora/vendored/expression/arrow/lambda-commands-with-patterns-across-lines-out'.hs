{-# LANGUAGE Arrows #-}
{-# LANGUAGE LambdaCase #-}

-- A lambda command whose patterns take several lines does not hang after
-- what it follows, as a lambda expression does not; one whose patterns
-- take one line, and a \case, do.
module Mixer.Fader where

import Control.Arrow (returnA, (<+>))

fade = proc level ->
    \( left
       , right
        ) -> mix -< (left * level, right * level)

hold = proc level -> \left right -> mix -< (left, right)

sweep = proc level -> do
    curve <-
        \( start
           , end
            ) -> ramp -< (start, end, level)
    returnA -< curve

pick = proc channel -> case channel of
    Stereo ->
        \( left
           , right
            ) -> mix -< (left, right)
    Mono -> \signal -> boost -< signal

cross = proc level ->
    (dim -< level)
        <+> \( left
               , right
                ) -> mix -< (left, right)

route = proc track -> \case
    Vocal -> boost -< track
    _ -> returnA -< track
