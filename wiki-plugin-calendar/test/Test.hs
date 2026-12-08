module Main (main) where

import Protolude
import Test.CalendarDays qualified as CalendarDays
import Test.CalendarOptions qualified as CalendarOptions
import Test.Cases (wasmCases)
import Test.Hspec (hspec, parallel)

main :: IO ()
main = hspec . parallel . wasmCases $ do
  CalendarDays.spec
  CalendarOptions.spec
