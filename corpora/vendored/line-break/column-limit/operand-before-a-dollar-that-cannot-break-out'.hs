-- A $ stays beside what stands before it, and a body beside its ->, where
-- the line would run past column 80 even with them on the next line.
module Loom.Bolts where

bolts =
    [ weave "the first bolt, woven tight on the loom and then set aside to rest a while" $ do
        pure ()
    , weave "the second bolt" $ do
        pure ()
    ]

shuttle loom = case loomName loom of
    "the loom that was woven tight on the frame and then set aside to rest a while" -> throw loom $ do
        pure ()
