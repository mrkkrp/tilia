{-# LANGUAGE CPP #-}

module Data.Bucket (merge, rows, width) where

data Bucket = Nil | Tip Int | Bin Int Bucket Bucket

merge :: Bucket -> Bucket -> Bucket
merge l r = case (l, r) of
    (Nil, _) -> r
    (_, Nil) -> l
    (Tip i, Tip j)
        --
        --       i
        --      / \
        --    nil  j
        --
        | i < j -> Bin i Nil r
        --
        --       j
        --      / \
        --     i  nil
        --
        | otherwise -> Bin j l Nil
    _ -> l

rows :: [String]
rows =
    -- a & b \
    -- c & d \
    -- e & f
    ["ab", "cd", "ef"]

width :: Int
width = go 0
    where
        -- \| The width of a column:
        --
        --   w &= 6 \\
        --   h &= 19
        go n = n
