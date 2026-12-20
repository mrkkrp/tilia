{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Shelf.Families where

type family Elem c where { Elem [a] = a; Elem Text = Char }

type family Flip b where
    { Flip True = False
    ; Flip False = True
    }

type family Stuck :: k where {}
