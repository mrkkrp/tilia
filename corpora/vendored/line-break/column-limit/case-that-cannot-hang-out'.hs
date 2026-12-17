-- A case whose head would run past column 80 beside the = or -> it hangs
-- from starts on the next line, rather than breaking its scrutinee there.
module Loom.Shades where

shade colour
    | isDyed colour && saturationOf colour > threshold =
        case (dyeOf colour, colour) of
            (Just dye, _) -> dye
            (Nothing, c) -> plainShadeOf c
    | otherwise = plain

pick loom = case loom of
    Loom warp weft ->
        case weaveTheWarpAndWeftTogetherAgain warp (weftThreads weft) of
            Just cloth -> cloth
            Nothing -> plain

tension loom =
    case lookupTensionInTheTable (warpBeamOf loom) (clothBeamOf loom) of
        Just t -> t
        Nothing -> defaultTension
