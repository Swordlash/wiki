module Main (main) where

import Protolude
import Test.Buttons qualified as Buttons
import Test.Cases (wasmCases)
import Test.Hspec (hspec, parallel)
import Test.Settings qualified as Settings

main :: IO ()
main = hspec . parallel . wasmCases $ do
  Settings.spec
  Buttons.spec
