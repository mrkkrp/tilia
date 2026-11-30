{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RebindableSyntax #-}

-- A primitive literal may be written negative, so a minus in front of one
-- keeps its distance, as the two would begin a comment.
module Signal.Invert where

inverted = - -1#

halved = - -0.5##
