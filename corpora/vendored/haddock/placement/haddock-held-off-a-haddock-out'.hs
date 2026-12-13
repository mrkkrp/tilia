{-# LANGUAGE GADTs #-}

module Garden.Plot
    ( Plot (..)
    , beds -- ^ How many beds a raised plot holds.

      -- | Where the path between the beds goes.
    , path
    )
where

-- Each kind of plot says what it is sown with.
data Plot a where
    Raised
        :: Int
        -> Plot Int
        -- ^ the beds, sown one at a time

    -- | A plot sown straight into the ground.
    Sunken :: Plot ()

beds :: Int
beds = 4

path :: Int
path = 1
