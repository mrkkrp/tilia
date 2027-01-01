# Loom frames

A Markdown file keeps its prose as written, and the code its `haskell`
blocks hold is formatted as one module.

```haskell
module Loom.Frames (frames, size) where
import Data.List (sort)
```

Prose between two blocks stays between them.

```haskell
frames :: [Int]
frames = sort [ 3,1 , 2 ]
size = length frames
```

> A quote is prose, whatever its lines begin with.

```bash
cabal run  --  frames
```

```haskell ignore
frames   =   ...   -- not code
```
