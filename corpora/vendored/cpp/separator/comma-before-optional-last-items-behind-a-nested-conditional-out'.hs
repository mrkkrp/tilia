{-# LANGUAGE CPP #-}

module Kiln.Glazes where

-- Items only some configurations have, last in the list, in a branch that
-- opens with a conditional of its own, each come out led by its comma.
glazes :: [String]
glazes =
    [ "clear"
#ifndef OXIDATION_ONLY
#ifdef COPPER
    , "copper red"
#endif
    , "celadon"
#endif
    ]

data Kiln = Kiln
    { chamber :: Int
#ifndef ELECTRIC
#ifdef PROPANE
    , tank :: Int
#endif
#ifdef DAMPER
    , damper :: Int
#endif
    , flue :: Int
#endif
    }
