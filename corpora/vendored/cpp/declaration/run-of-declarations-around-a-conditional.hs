{-# LANGUAGE CPP #-}

-- Declarations written together, with no empty line between them, keep
-- their lines where some of them are behind a conditional, as they do
-- elsewhere, the same on every pass.
module Cpu.Features where

#if defined(x86_64_HOST_ARCH)
bAVX512DQ = bAVX512F && testBit (ebx cpuid_07_0) 17
{-# NOINLINE bAVX512F #-}
#if defined(darwin_HOST_OS)
bAVX512F = sysctl "hw.optional.avx512f" -- AVX-512 support on macOS is on-demand, that is, XCR0 is cleared by default.
#else
bAVX512F = testBit (ecx cpuid_01) 27 && (xgetbv 0 .&. 0xe6) == 0xe6 && testBit (ebx cpuid_07_0) 16 -- CPUID.1:ECX[bit 27]: OSXSAVE
#endif
#endif

nthCompareBotIO nrnds m cmp (xs, _) (ys, _) = listCmpBotIO (nrnds !! m) cmp xs ys
listCmpBotIO :: Int -> CmpBot a -> [a] -> [a] -> IO (Maybe Ordering)
#ifdef CHTO
listCmpBotIO len (cmp, pto) xs ys = maybeWithTOOpt pto $ return $! listCmp len cmp xs ys
#else
listCmpBotIO len (cmp, _) xs ys = return $ Just $ listCmp len cmp xs ys
#endif
