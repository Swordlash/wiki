-- | The properties of the calendar's three machines (the month, "Today"
-- and the settings), natively only, run as wiki-app-test runs its
-- machines: four examples at a time. The nightly search of machines
-- (.github/workflows/nightly.yml) runs this suite with
-- @--match .Machine/@, as it runs wiki-app-test.
module Main (main) where

import Protolude
import Test.CalendarBriefMachine qualified as CalendarBriefMachine
import Test.CalendarMachine qualified as CalendarMachine
import Test.CalendarSettingsMachine qualified as CalendarSettingsMachine
import Test.Hspec (parallel)
import Test.Hspec.Runner (Config (..), defaultConfig, hspecWith)

main :: IO ()
main = hspecWith defaultConfig {configConcurrentJobs = Just 4} . parallel $ do
  CalendarMachine.spec
  CalendarBriefMachine.spec
  CalendarSettingsMachine.spec
