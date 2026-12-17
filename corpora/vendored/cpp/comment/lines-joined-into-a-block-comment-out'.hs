{-# LANGUAGE CPP #-}

module Data.Tree.Rotate (rotateLeft, rotateRight) where

data Tree = Leaf | Node Tree Int Tree

rotateLeft :: Tree -> Tree
rotateLeft t = case t of
    {-     x                y
          / \              / \
         a   y     ->     x   c
            / \          / \
           b   c        a   b
    -}
    Node a x (Node b y c) -> Node (Node a x b) y c
    _ -> t

rotateRight :: Tree -> Tree
rotateRight = go
    where
        {- y \
             {- x \
                a -}
           c -}
        go (Node (Node a x b) y c) = Node a x (Node b y c)
        go t = t
