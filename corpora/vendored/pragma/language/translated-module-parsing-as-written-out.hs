{-# OPTIONS_GHC -F -pgmF htfpp #-}

module Main (main) where

import Test.Framework

-- GHC reads the module as translated by htfpp, but it parses as written, so
-- it is formatted.
test_glaze :: Assertion
test_glaze = assertEqual 3 (1 + 2)

main :: IO ()
main = htfMain htf_thisModulesTests
