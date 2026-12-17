-- An operand before a $, or before an operator a block hangs from, that
-- runs past column 80 with it, leaves the operator to lead the next line.
module Loom.Spindle where

spin yarn limit =
    wind
        ( yarn
            <> " at "
            <> show limit
            <> " turns, with the default tension, and more"
        )
        $ do
            pure ()

twist yarn =
    wind
        someFairlyLongSpindle
        anotherFairlyLongSpindle
        yetAnotherLongSpindle
        more
        $ yarn

ply yarn = when (isTwisted yarn && longEnough yarn) $
    forM_ (strandsOf yarn) $ \strand -> do
        spin strand

skein yarn =
    coil
        ( yarn
            <> " at "
            <> show (lengthOf yarn)
            <> " turns, wound loosely, and more"
        )
        <> case yarn of
            _ -> ()
