{-# LANGUAGE CPP #-}

module Metrics where

registerGcMetrics :: Store -> IO ()
registerGcMetrics =
    registerGroup
#if MIN_VERSION_base(4,10,0)
        ( M.fromList
            [ ("rts.gc.bytes_allocated", Counter . Stats.allocated_bytes)
#if MIN_VERSION_base(4,11,0)
            , ("rts.gc.par_balanced_copied", Gauge . Stats.par_balanced_bytes)
#endif
            ]
        )
        getRTSStats
    where
        nsToMs s = round (realToFrac s / (1000000.0 :: Double))
#if MIN_VERSION_base(4,15,0)
        nonmoving = Stats.nonmoving_gc_cpu_ns
#endif
#else
        ( M.fromList
            [ ("rts.gc.bytes_allocated", Counter . Stats.bytesAllocated)
            ]
        )
        getGcStats
    where
        sToMs s = round (s * 1000.0)
#endif
