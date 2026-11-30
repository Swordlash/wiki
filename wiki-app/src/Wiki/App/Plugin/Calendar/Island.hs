{-# LANGUAGE TemplateHaskell #-}

-- | The calendar's month, an island: FullCalendar's month view, with a
-- week of five days, a week of seven and a day beside it, chosen in its
-- toolbar, which the page's islands put in an element the calendar's
-- surface holds by ref and never looks inside (@web/src/calendar.js@,
-- loaded the first time a calendar's page is shown). The bindings here only forward to the
-- page's islands (@jsbits/calendar.js@).
--
-- The island is told the days that have a page ('showMonth') and the
-- entries of the days read ('showEntries'), and tells the element three
-- things, in events: that the month is drawn, or that its library could
-- not be loaded (@wiki-island-drawn@, as a diagram's element is told;
-- 'drawnProblem'); the view and the range of days the month shows, when
-- it is drawn and each time the reader pages or changes the view
-- (@wiki-calendar-range@; 'shownRange'); and that the reader clicked the
-- number of a day that has a page, its header in the weeks and the day,
-- or one of its entries, a link to its page, with a plain click
-- (@wiki-calendar-day@; 'clickedDay'). The island decides which clicks
-- are plain as the application's own links do: the main button and no
-- modifier key. It prevents the default of those only, and leaves any
-- other click to the browser, which opens the address in a new tab or
-- window.
--
-- Once it has drawn entries it was told, the month's element says how
-- many it was told, in its @data-entries@ attribute, and for which view,
-- in its @data-view@ attribute ("month", "work-week", "week" or "day"):
-- what the browser suite waits for before it reads the entries drawn.
--
-- Natively there is no browser: 'showMonth' and 'dropMonth' do nothing,
-- and a native test dispatches the events itself, made from JSON.
module Wiki.App.Plugin.Calendar.Island
  ( showMonth
  , showEntries
  , dropMonth
  , foldList
  , Marked (..)
  , drawnProblem
  , clickedDay
  , shownRange
  , rangeText
  )
where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString.Lazy qualified as BSL
import Data.Foreign (foreignToString, readProp)
import Data.Text qualified as T
import Data.Time (Day, TimeOfDay, defaultTimeLocale, formatTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Halogen.JSBits (JSText, Safety (..), browserJS, inBrowser, isNull, jsValText, toJSText)
import Protolude
-- With its constructor: the FFI passes the value inside the newtype,
-- which it can only see through a constructor in scope.
import Web.DOM.Internal.Types (Element (..))
import Web.Event.CustomEvent (CustomEvent (..))
import Web.Event.Event (Event (..))
import Wiki.App.Plugin.Calendar.Machine (Entry (..), Range (..), View (..))
import Wiki.Core.Markdown.Day (EntryTime (..))

$( browserJS
     ["jsbits/calendar.js"]
     [ ("js_show", "wiki_calendar_show", Safe, [t|Element -> JSText -> IO ()|])
     , ("js_entries", "wiki_calendar_entries", Safe, [t|Element -> JSText -> IO ()|])
     , ("js_drop", "wiki_calendar_drop", Safe, [t|Element -> IO ()|])
     , ("js_fold", "wiki_calendar_fold", Safe, [t|Element -> IO ()|])
     ]
 )

-- | Show the month in the element, with these days marked as having a
-- page, each a link to its address, named with its name. The first call for an element starts the load of the month's
-- library and puts the month in once it has loaded, if the element is
-- still in the page and nobody dropped the month meanwhile. A later call
-- changes the days marked, and puts no second month in. It returns at
-- once: call it in @H.sync@.
showMonth :: (MonadIO m) => Element -> [Marked] -> m ()
showMonth host days = liftIO (js_show host (toJSText (decodeUtf8 (BSL.toStrict (encode [(iso8601Show m.day, m.address, m.name) | m <- days])))))

-- | Tell the month these entries of a range (its view and its days), in
-- the place of those it was told: a JSON object of the range, as
-- @wiki-calendar-range@ names one ('rangeText'), and the entries, an array
-- of objects, each with its date (2026-11-27), its place among
-- its day's entries (which with the date names it from one drawing to the
-- next, so that one that has the focus keeps it), its start and
-- end ("09:30", or null), its label, whether it is highlighted, its task
-- box (null, false for to do, true for done), and whether it is a missed
-- task. The month draws them as they are: which entries a view shows is
-- the machine's to decide ("Wiki.App.Plugin.Calendar.Machine"'s
-- 'Wiki.App.Plugin.Calendar.Machine.shownIn'). Once it has drawn them for
-- the range it shows, it says so (its @data-entries@ and @data-view@
-- attributes). Before
-- the month is drawn they are kept for it. It returns at once: call it in
-- @H.sync@.
showEntries :: (MonadIO m) => Element -> Range -> [Entry] -> m ()
showEntries host range entries = liftIO (js_entries host (toJSText (decodeUtf8 (BSL.toStrict (encode (object ["range" .= rangeText range, "entries" .= map entryJson entries]))))))

-- | A range as @wiki-calendar-range@ names it ('shownRange'): the view's
-- name, the first day shown and the day after the last, separated by
-- spaces: @week 2026-11-23 2026-11-30@.
rangeText :: Range -> Text
rangeText range = T.unwords [viewName range.view, toS (iso8601Show range.start), toS (iso8601Show range.end)]
  where
    viewName = \case
      Month -> "month"
      WorkWeek -> "work-week"
      Week -> "week"
      OneDay -> "day"

-- | An entry as the month is told it ('showEntries').
entryJson :: Entry -> Value
entryJson e =
  object
    [ "date" .= iso8601Show e.date
    , "place" .= e.place
    , "start" .= (clock <$> start)
    , "end" .= (clock <$> end)
    , "label" .= e.label
    , "highlight" .= e.highlight
    , "task" .= e.task
    , "missed" .= e.missed
    ]
  where
    (start, end) = case e.time of
      AllDay -> (Nothing, Nothing)
      At s -> (Just s, Nothing)
      Span s t -> (Just s, Just t)
    clock :: TimeOfDay -> Text
    clock = toS . formatTime defaultTimeLocale "%H:%M"

-- | 'Marked' is a day the month marks as having a page: its date, the
-- address of its page ('Wiki.App.Plugin.linkAddress'), and its name in
-- words, which names the link for a screen reader.
data Marked = Marked
  { day :: Day
  , address :: Text
  , name :: Text
  }
  deriving stock (Eq, Show)

-- | Fold the list of days, unless the focus is inside it: in the browser,
-- one call that checks and folds. Natively it does nothing. Call it in
-- @H.sync@.
foldList :: (MonadIO m) => Element -> m ()
foldList listed = liftIO (js_fold listed)

-- | Take the month out of the element, or forget that it was wanted
-- there while its library loads. Call it in @H.sync@.
dropMonth :: (MonadIO m) => Element -> m ()
dropMonth host = liftIO (js_drop host)

-- | What a @wiki-island-drawn@ event says: the library's error when the
-- month could not be shown, or nothing when it was drawn (the event's
-- detail is then empty).
drawnProblem :: Event -> Maybe Text
drawnProblem event = let message = detailText event in if T.null message then Nothing else Just message

-- | The day a @wiki-calendar-day@ event names: the day whose number the
-- reader clicked.
clickedDay :: Event -> Maybe Day
clickedDay = iso8601ParseM . toS . detailText

-- | The range a @wiki-calendar-range@ event names: the view's name
-- ("month", "work-week", "week" or "day"), the first day shown and the day
-- after the last, separated by spaces: @month 2026-10-26 2026-12-07@.
shownRange :: Event -> Maybe Range
shownRange event = case T.words (detailText event) of
  [name, first', after] -> do
    view <- case name of
      "month" -> Just Month
      "work-week" -> Just WorkWeek
      "week" -> Just Week
      "day" -> Just OneDay
      _ -> Nothing
    start <- iso8601ParseM (toS first')
    end <- iso8601ParseM (toS after)
    guard (start < end)
    Just Range {view, start, end}
  _ -> Nothing

-- | The text an event of the island's carries as its detail; empty when it
-- carries none. Natively the event is made from JSON by a test, and its
-- detail is read from that.
detailText :: Event -> Text
detailText event@(Event value)
  | inBrowser = let detail = (CustomEvent event).detail in if isNull detail then "" else jsValText detail
  | otherwise = fromMaybe "" (readProp "detail" (Just . foreignToString) value)
