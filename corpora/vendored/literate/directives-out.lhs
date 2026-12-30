Directives are written without bird tracks and stay so, and prose may stand
in the branches of a conditional.

> {-# LANGUAGE CPP #-}

> module Loom.Greeting (greeting) where

#if defined(FORMAL)
A formal greeting.

> greeting = "Good day" ++ "."
#else
An informal one.

> greeting = "Hi" ++ "!"
#endif
