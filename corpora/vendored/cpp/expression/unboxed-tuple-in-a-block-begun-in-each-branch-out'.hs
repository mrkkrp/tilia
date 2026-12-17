{-# LANGUAGE CPP #-}
{-# LANGUAGE UnboxedTuples #-}

-- An unboxed tuple broken over several lines, in a block that each branch
-- begins, keeps its items where they go with leading commas.
module Loom.Shuttles where

throwShuttle loom = do
#if MIN_VERSION_base(4,16,0)
    shuttle <- withLoom loom $ do
#else
    shuttle <- withOlderLoom loom $ do
#endif
        (#
              speedOfTheShuttleInTurns
            , directionOfTheShuttleAcrossTheWarp
            , bobbinOfTheShuttle
            #) <- spin loom
        pure speedOfTheShuttleInTurns
    pure shuttle
