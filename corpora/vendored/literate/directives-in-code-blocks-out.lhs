A conditional may open in one code block and close in another.

\begin{code}
{-# LANGUAGE CPP #-}

module Loom.Greeting (greeting) where

#if defined(FORMAL)
greeting = "Good day" ++ "."
#else
\end{code}
An informal greeting.
\begin{code}
greeting = "Hi" ++ "!"
#endif
\end{code}
