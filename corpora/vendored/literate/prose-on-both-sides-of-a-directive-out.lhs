Prose on both sides of a directive stays on both sides of it.

> {-# LANGUAGE CPP #-}

> module Loom.Greeting (greeting) where

The greeting depends on how formal the build is.
#if defined(FORMAL)
A formal one.

> greeting = "Good day" ++ "."
#else
An informal one.

> greeting = "Hi" ++ "!"
#endif
