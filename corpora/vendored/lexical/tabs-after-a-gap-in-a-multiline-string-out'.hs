{-# LANGUAGE MultilineStrings #-}

-- GHC reads a string gap as \&, two columns wide, before it expands tabs,
-- so a tab after a gap stops at the next multiple of eight from there.
module Help.Usage where

usage :: String
usage =
    """
    Usage:
    \ \    tilia [options] file
    \ \ \ \ tilia --help
    """
