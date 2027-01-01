# A heading is prose

Only inside a code block is a line beginning with `#` a directive.

```haskell
{-# LANGUAGE CPP #-}

module Loom.Shuttle where

#if defined(FAST)
pass = 1
#else
pass = 2
#endif
```
