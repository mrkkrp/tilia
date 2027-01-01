1. A code block in a list item keeps the indentation it is written with.

   ```haskell
   {-# LANGUAGE CPP #-}

   module Loom.Bobbin where

   wind :: Int -> Int
   wind = succ
   ```

2. So does a directive in it.

   ```haskell
   #if defined(FAST)
   unwind = pred
   #endif
   ```

Blocks indented apart are read as one module all the same.

```haskell
spin :: Int
spin = wind 0
```
