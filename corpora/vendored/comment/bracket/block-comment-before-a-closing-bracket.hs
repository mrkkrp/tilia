{-# LANGUAGE TemplateHaskell #-}

module Terminal.Keys where

import Data.ByteString.Char8 ({- IsString -})
import Data.List hiding (sort {- the local one -})

recordKey :: Key -> IO (Bool {- already bound -}, Int)
recordKey = undefined

modifiers = (shift {- left or right -}, control {- either -})

arrows = [up, down, left, right {- and no others -}]

pressed = bind (key {- as reported -}) action

pending = [{- none yet -}]

data Chord = Chord {chordKeys :: [Key] {- held together -}}

none = Chord {chordKeys = [] {- yet -}}

keysOf Chord {chordKeys = ks {- as held -}} = ks

released chord = chord {chordKeys = [] {- all of them -}}

shortcut = let {key = 'q' {- for quit -}; code = 113} in (key, code)

bound = [|bind key {- as typed -}|]
