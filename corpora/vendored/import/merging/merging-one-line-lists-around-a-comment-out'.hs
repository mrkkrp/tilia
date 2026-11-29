module Ledger.Report where

import Ledger.Account
    ( Account
      -- what an account is called, and what it opened with
    , accountName
    , accountOpening
    )
import Ledger.Entry (entryAmount)

summary :: Account -> String
summary account = accountName account <> show (accountOpening account)
