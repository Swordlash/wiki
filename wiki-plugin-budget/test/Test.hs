module Main (main) where

import Protolude
import Test.Budget qualified as Budget
import Test.BudgetSums qualified as BudgetSums
import Test.Cases (wasmCases)
import Test.Hspec (hspec, parallel)
import Test.Templates qualified as Templates

main :: IO ()
main = hspec . parallel . wasmCases $ do
  Budget.spec
  BudgetSums.spec
  Templates.spec
