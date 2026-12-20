{-# LANGUAGE CPP #-}
{-# LANGUAGE InterruptibleFFI #-}

module Gpu.Allocator where

import Foreign.C.Types (CInt (..))

foreign import ccall
#if !defined(SAFE_FOREIGN_CALLS)
    unsafe
#endif
    "gpu_create_allocator"
    createAllocator
        :: CInt -> IO CInt

foreign import ccall
#ifdef WITH_BLOCKING_WAIT
    interruptible
#else
    safe
#endif
    "gpu_wait"
    waitIdle :: IO ()
