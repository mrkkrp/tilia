{-# LANGUAGE BlockArguments #-}

-- A block under a minus ends where the block alone would: a tighter chain
-- led by it keeps its operators at the column of its items, where a step
-- further in would carry them onto its last line, and a signature after it
-- goes on a line of its own.
module Ledger.Balance where

balance entry =
    -case entry of
        Debit amount -> amount
        * rate
        + fee * count

refund =
    ( -do
        amount <- owed
        pure amount
      :: Ledger Int
    )
