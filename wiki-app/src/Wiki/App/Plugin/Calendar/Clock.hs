-- | The reader's clock as the calendar's surfaces wait on it: the month
-- ("Wiki.App.Plugin.Calendar") and the start page's "Today"
-- ("Wiki.App.Plugin.Calendar.Brief").
module Wiki.App.Plugin.Calendar.Clock
  ( pauseUntil
  )
where

import Data.Time (LocalTime, NominalDiffTime)
import Protolude
import Wiki.App.Plugin (ReaderClock (..))

-- | How long a wake for a moment waits: what the reader's clock says is
-- left until it ('waitUntil'). When that is nothing, the clock is read
-- again: if the moment has passed by then (the time the wake was made
-- from was read before it, and stepped after: a tab that slept between),
-- not at all, and the marks are drawn at once; if it has not (the hour
-- that repeats when the clocks go back, in which the moment comes again),
-- the time from the present time last read to the moment, which the
-- machine gives. It does not wait: call it in place.
pauseUntil :: ReaderClock -> LocalTime -> NominalDiffTime -> IO NominalDiffTime
pauseUntil clock at byLocalTime = do
  left <- clock.waitUntil at
  if left > 0
    then pure left
    else clock.readNow <&> \now -> if now >= at then 0 else byLocalTime
