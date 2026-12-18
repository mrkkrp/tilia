-- The alternatives of a conditional that carry on the line before the
-- conditional are laid out a step right of that line, and only then broken
-- where they run past column 80.
{-# LANGUAGE CPP #-}

module Report.Flush (flush) where

flush :: Bool -> IO ()
flush verbose = when verbose $
#if defined(TRACE)
  do traceIOWith verbosityLevel "flushing the standard output and the error streams"
#endif
     hFlush stdout
