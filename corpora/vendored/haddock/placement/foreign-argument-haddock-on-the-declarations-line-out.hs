module Pottery.Kiln.Probe where

import Foreign.C.Types (CDouble (..), CInt (..))

foreign import ccall "probe_read"
  probeRead ::
    -- | The probe.
    CInt ->
    CDouble

foreign export ccall "probe_alarm"
  probeAlarm ::
    CDouble ->
    -- | The cone.
    CInt

probeAlarm :: CDouble -> CInt
probeAlarm _ = 0
