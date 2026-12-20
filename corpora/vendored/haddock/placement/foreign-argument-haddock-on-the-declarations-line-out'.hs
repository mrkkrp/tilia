module Pottery.Kiln.Probe where

import Foreign.C.Types (CDouble (..), CInt (..))

foreign import ccall "probe_read"
    probeRead
        :: CInt
        {- ^ The probe. -}
        -> CDouble

foreign export ccall "probe_alarm"
    probeAlarm
        :: CDouble
        -> CInt
        -- ^ The cone.

probeAlarm :: CDouble -> CInt
probeAlarm _ = 0
