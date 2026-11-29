module Kiln.Load where

loaded =
    stack $
        -- one shelf at a time
        shelf
            : rest

checked =
    when ready $ do
        -- or not at all
        fire
        cool

stacked =
    stack $ -- one shelf at a time
        shelf
            : rest
