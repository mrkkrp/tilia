module Ledger.Report where

import Ledger.Account (Account)
import Ledger.Entry (entryAmount)
-- what an account is called, and what it opened with
import Ledger.Account (accountName, accountOpening)

summary :: Account -> String
summary account = accountName account <> show (accountOpening account)
