module Main (main) where

import Protolude
import Test.Cases (wasmCases)
import Test.Errors qualified as Errors
import Test.Hspec (hspec, parallel)

main :: IO ()
main = hspec . parallel . wasmCases $ do
  Errors.spec
