module Billing.Ledger where

import Data.List
import Data.Map (Map, empty)
-- an empty ledger to begin with
import Data.Text () -- for the instances
-- the instances only

ledger :: Map String Int
ledger = empty
