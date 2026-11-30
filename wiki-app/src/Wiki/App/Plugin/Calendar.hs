{-# LANGUAGE QuasiQuotes #-}

-- | The calendar, a built-in plugin ("Wiki.App.Plugin"; WP5.93 of
-- docs/PLAN.md, issue #204): a kind of page, "calendar", whose page shows
-- its days. A day is a page directly under the calendar whose title is a
-- date ("Wiki.Core.Markdown.Day"'s 'dayOfTitle'), such as a page made
-- from the template "Day". The page view shows the calendar's own text as
-- a document's, and the calendar's surface after it.
--
-- The surface is a month, drawn by FullCalendar in the browser
-- ("Wiki.App.Plugin.Calendar.Island"), with the list of the days under it.
-- Its toolbar changes it to a week of five days, a week of seven or a day,
-- which show every entry of their days at their hours; it opens on the
-- month each time.
-- In the month, the number of each day that has a page is a link to the
-- day's page: a plain click opens it in this tab, through the router, and
-- any other is the browser's. The list names every day, newest first, each a
-- link to its page. It is folded in a @\<details>@ once the month is drawn,
-- unless the reader has the focus in it then, and open before: on the
-- page the server rendered, while the month's library loads, and when the
-- library cannot be loaded. It is also the keyboard's short way to a day.
--
-- Both read only the page view's list of the pages under the calendar, so
-- they work in an encrypted space as in a plain one: the titles there are
-- decrypted in this browser.
--
-- The month also shows the entries of the days in the range it shows
-- ("Wiki.Core.Markdown.Day"), in the month view the highlighted ones only.
-- Each day's page is read through the page view's read of it ('Child''s
-- @readText@, decrypted in this browser in an encrypted space) and parsed
-- here, once the month is drawn and has told its range. Which page is read
-- and when, and what the month is told, are the machine's
-- ("Wiki.App.Plugin.Calendar.Machine"), which the surface runs. A task is
-- drawn with its box, a done one struck through and a missed one red, by
-- the reader's clock the page view gives, which the surface reads when
-- its entries change and once more at the moment a task shown turns
-- missed, never on a timer of its own. A click on an entry opens its
-- day's page, as a click on the day's number does. When some days' entries
-- could not be read, a line under the month says how many, with "Try
-- again".
--
-- A reader who is signed in subscribes to the calendar with the button
-- above the month, "Subscribe", and stops with the same button, then named
-- "Unsubscribe". The subscriptions are the plugin's options for the reader
-- ("Wiki.App.Plugin.Calendar.Options"), which the host writes; the start
-- page's "Today" shows the entries of the calendars subscribed to.
--
-- With the plugin off, "New page" offers no calendar, and a calendar's
-- page is shown as a document.
module Wiki.App.Plugin.Calendar
  ( calendar
  , calendarId
  , days
  , dayName
  , dayLink
  , marked
  , machineInput

    -- * The surface, with its island
  , surfaceWith
  , Island (..)
  , browserIsland
  )
where

import Control.Monad.UUID (MonadUUID)
import Data.List (lookup)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Row (Empty)
import Data.Text qualified as T
import Data.Time (Day, LocalTime, NominalDiffTime, defaultTimeLocale, formatTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Halogen qualified as H
import Halogen.HTML.Events qualified as HE
import Halogen.Machine qualified as Machine
import Halogen.Sync qualified as Sync
import Halogen.TH (hh)
import Protolude hiding (State)
import Web.DOM.Internal.Types (Element)
import Web.Event.Event (EventType (..))
import Wiki.App.Plugin (Child (..), ChildData (..), KindData (..), KindInput (..), KindView (..), Link, LinkClick, Manifest (..), OptionsChange (..), PageText (..), Plugin (..), PluginId, ReaderClock (..), attr, builtin, followLink, kindData, linkAddress, linkProps, openLink)
import Wiki.App.Plugin.Calendar.Island (Marked (..), clickedDay, drawnProblem, dropMonth, foldList, showEntries, showMonth, shownRange)
import Wiki.App.Plugin.Calendar.Machine qualified as M
import Wiki.App.Plugin.Calendar.Options (Subscription (..), isSubscribed, subscribe, unsubscribe)
import Wiki.Core.Markdown.Day (DayEntry, dayOfTitle)
import Wiki.Core.Page (Page (..), PageSummary (..))
import Wiki.Core.PageKind (calendarKind)

-- | The plugin.
calendar :: (Typeable m, MonadUUID m, MonadIO m) => Plugin m
calendar =
  Plugin
    { manifest
    , diagnostics = Nothing
    , agent = Nothing
    , pageKind = Just KindView {kind = calendarKind, label = "Calendar", hint = "A month with its days, the pages under it titled with a date.", surface = surfaceWith browserIsland}
    , options = Nothing
    }

-- | The plugin's id.
calendarId :: PluginId
calendarId = manifest.id

manifest :: Manifest
manifest = builtin "calendar" "Calendar" "A kind of page that shows a month with its days: the pages under it titled with a date, as the template “Day” makes them."

-- | The days among the pages under a calendar, newest first: each page
-- whose title is a date ('dayOfTitle'), with its date. A template is not a
-- day, whatever its title. Two pages of one date keep the space's order.
-- Of the pages of an input, or of its data ('Wiki.App.Plugin.kindData').
days :: (HasField "page" c PageSummary) => [c] -> [(Day, c)]
days under = sortOn (Down . fst) [(d, c) | c <- under, not c.page.template, Just d <- [dayOfTitle c.page.title]]

-- | The first page of each date, in the order of 'days': the page a click
-- on the date opens, and the page its entries are read from. One pass over
-- the sorted days, in which the pages of one date are next to each other.
firstOfDates :: (HasField "page" c PageSummary) => [c] -> [(Day, c)]
firstOfDates under = [(d, c) | (d, c) NE.:| _ <- NE.groupWith fst (days under)]

-- | The link to a day's page, among the pages under a calendar: of the
-- first page of that date, in the order of 'days'. 'Nothing' for a day
-- that has no page.
dayLink :: [Child m] -> Day -> Maybe Link
dayLink under d = (\c -> c.link) <$> lookup d (days under)

-- | A day as the list names it: "Friday, 27 November 2026".
dayName :: Day -> Text
dayName = toS . formatTime defaultTimeLocale "%A, %-d %B %Y"

-- | The days the month marks: each date that has a page, once, with the
-- address of its first page ('firstOfDates', the page 'dayLink' opens) and
-- its name.
marked :: [Child m] -> [Marked]
marked under = [Marked {day = d, address = linkAddress c.link, name = dayName d} | (d, c) <- firstOfDates under]

-- | What the machine is told of the surface's input, made from the
-- input's data, without the reads and the clock: the reader's session,
-- the calendar's page, and the first page of each date with the time of
-- its latest version as the list gives it.
machineInput :: KindData -> M.Input
machineInput given =
  M.Input
    { reader = given.reader
    , calendar = given.page.id
    , days = Map.fromList [(d, M.Listed {page = c.page.id, version = M.Version c.page.updatedAt}) | (d, c) <- firstOfDates given.under]
    }

-- | 'Island' is what the surface asks of the month's island: show the
-- month with the days marked ('showMonth'), tell it the entries
-- ('showEntries'), take it out ('dropMonth'), and fold the list of days
-- ('foldList'). Each returns at once. The browser's is 'browserIsland'; a
-- native test gives one that keeps what it is told.
data Island = Island
  { showDays :: Element -> [Marked] -> IO ()
  , showDayEntries :: Element -> M.Range -> [M.Entry] -> IO ()
  , dropDays :: Element -> IO ()
  , foldDays :: Element -> IO ()
  }

-- | The island in the browser ("Wiki.App.Plugin.Calendar.Island").
browserIsland :: Island
browserIsland = Island {showDays = showMonth, showDayEntries = showEntries, dropDays = dropMonth, foldDays = foldList}

data State m = State
  { input :: KindInput m
  , host :: H.RefLabel
  -- ^ The element the month is drawn in, which no render looks inside.
  , allDays :: H.RefLabel
  -- ^ The list of days, a @\<details>@, which the month folds once drawn
  -- ('foldList').
  , shown :: Maybe Element
  -- ^ The element the month was asked into ('showMonth'), until the
  -- surface goes: 'Finalize' takes the month out of it.
  , marks :: [Marked]
  -- ^ The days the month was last told ('marked'), so that a change of
  -- input that changes none of them tells it nothing.
  , month :: Month
  , listOpen :: Bool
  -- ^ Whether the list of days is open as it is made: open while the
  -- month is not drawn, folded once it is. Decided when the list comes
  -- (the calendar's first day), and the same for as long as the list is
  -- there, so that no render opens or folds a list the reader may have
  -- opened or folded since.
  , machine :: Machine.Machine () M.Event M.Model
  -- ^ The reads of the days' pages, what they gave, and the entries the
  -- month was told.
  , sent :: Bool
  -- ^ Whether "Subscribe" or "Unsubscribe" told the host new options that
  -- the input has not shown yet. Until it does, the button takes no other
  -- click.
  , problem :: Maybe Text
  -- ^ Why the last click of the button changed nothing (the reader's
  -- options are not read yet), until the input changes.
  }

-- | Where the month is: not drawn yet (the page the server rendered, the
-- library loading), drawn, or not to be drawn, its library having failed
-- to load.
data Month = Waiting | Drawn | Failed
  deriving stock (Eq)

data Action m
  = Initialize
  | Receive (KindInput m)
  | MonthDrawn (Maybe Text)
  | RangeShown M.Range
  | DayClicked Day
  | TryAgain
  | ToggleSubscription
  | Followed Link LinkClick
  | Finalize

-- | The month, and the list of the calendar's days under it, with this
-- island. The reads of the days' pages are a machine's
-- ("Wiki.App.Plugin.Calendar.Machine"): the surface steps it with its
-- input, the range the month tells and "Try again", and carries out its
-- effects.
surfaceWith :: forall m. (Typeable m, MonadUUID m, MonadIO m) => Island -> H.Component (Const Void) (KindInput m) OptionsChange m
surfaceWith island =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> do
          host <- H.newRefLabel "calendar-month"
          allDays <- H.newRefLabel "calendar-all-days"
          pure State {input, host, allDays, shown = Nothing, marks = marked input.under, month = Waiting, listOpen = True, machine = Machine.new (M.initial (machineInput (kindData input))), sent = False, problem = Nothing}
      , render
      , eval =
          H.mkEval
            H.defaultEval
              { H.handleAction = handleAction
              , H.receive = Just . Receive
              , H.initialize = Just Initialize
              , H.finalize = Just Finalize
              }
      }
  where
    render :: State m -> H.ComponentHTML (Action m) Empty m
    render st =
      [hh|
        <section class="calendar-days" aria-label="Days">
          {{ subscription }}
          <div class="calendar-month" ref={{ st.host }} {{ HE.handler' (EventType "wiki-island-drawn") (Just . MonthDrawn . drawnProblem) }} {{ HE.handler' (EventType "wiki-calendar-range") (fmap RangeShown . shownRange) }} {{ HE.handler' (EventType "wiki-calendar-day") (fmap DayClicked . clickedDay) }}></div>
          <p class="calendar-month-failed" role="status">{% if st.month == Failed %}The month could not be shown.{% end %}</p>
          <div class="calendar-entries-failed" role="alert">{{ unread }}</div>
          {{ listed }}
        </section>
      |]
      where
        -- "Subscribe" or "Unsubscribe", for a reader who is signed in: a
        -- row of its own above the month, at the right, so that a change of
        -- its name or of the line beside it moves nothing else. The name
        -- follows the options the input holds, which the host changes when
        -- it takes the click. While the host writes them the button is busy
        -- and takes no click; so it is until the reader's options have been
        -- read, since a change made from none would replace theirs. Why the
        -- last write was refused, or why the click changed nothing, is said
        -- in the line at its left, whose place is always there.
        subscription = case st.input.user of
          Nothing -> []
          Just _ ->
            let subscribed = isSubscribed st.input.page.id st.input.options
                busy = st.sent || st.input.writingOptions || not st.input.settingsRead
             in [ [hh|
                    <div class="calendar-subscription">
                      <p class="calendar-subscription-problem" role="alert">{% for why in maybeToList (st.problem <|> st.input.refused) %}{{ why }}{% end %}</p>
                      <button type="button" class="calendar-subscribe" {{ [attr "title" (if st.input.settingsRead then subscribeHint else notRead)] }} {{ [attr "aria-busy" "true" | busy] }} {{ [attr "aria-disabled" "true" | busy] }} onClick={{ const ToggleSubscription }}>{{ if subscribed then "Unsubscribe" else "Subscribe" :: Text }}</button>
                    </div>
                  |]
                ]
        -- The days in the range shown whose entries could not be read,
        -- said under the month, with a button that reads them again. The
        -- line's place is always there, empty when every day was read, so
        -- that a screen reader hears it when it comes, and nothing moves.
        unread = case length (M.failedInRange (Machine.current st.machine)) of
          0 -> []
          n ->
            [ [hh|
                <div class="error stale-reload">
                  <p>{{ failedText n }}</p>
                  <button type="button" class="retry" onClick={{ const TryAgain }}>Try again</button>
                </div>
              |]
            ]
        listed = case days st.input.under of
          []
            | st.input.mayEdit -> [hh|<p class="calendar-empty">No days yet. To add one, make a page under this calendar titled with its date, such as 2026-11-27, from the template “Day”.</p>|]
            | otherwise -> [hh|<p class="calendar-empty">No days yet.</p>|]
          ds ->
            [hh|
              <details class="calendar-all-days" {{ [attr "open" "" | st.listOpen] }} ref={{ st.allDays }}>
                <summary>All days ({{ show (length ds) :: Text }})</summary>
                <ul class="calendar-day-list">
                  {% for (d, c) in ds %}
                    <li class="calendar-day"><a {{ linkProps c.link (Followed c.link) }}><time {{ [attr "datetime" (toS (iso8601Show d))] }}>{{ dayName d }}</time></a></li>
                  {% end %}
                </ul>
              </details>
            |]

    handleAction :: Action m -> H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    handleAction = \case
      -- The month is asked for in the browser once the element is there,
      -- and the element is kept in the same step, so that 'Finalize' takes
      -- out whatever the ask puts in. Natively the browser's island does
      -- nothing.
      Initialize -> do
        st <- get
        H.getRef st.host >>= traverse_ (\el -> H.sync (liftIO (island.showDays el st.marks)) >> modify (\s -> s {shown = Just el}))
        -- The time, read once as the surface starts, so that the first
        -- entries drawn are marked by it.
        tellTime
      -- The page view gives its input at each of its renders: taken, and
      -- the list drawn again, only when its data changed, since a calendar
      -- of years of days is a long list. A change of the pages under the
      -- calendar (a day added, in this tab or another) that changes the
      -- days the month marks is told to the month, which is not put in
      -- again. The machine is told every change: of the days, the reader,
      -- the calendar or the time.
      Receive input -> do
        st <- get
        unless (input == st.input) $ do
          let marks = marked input.under
              listOpen = if null st.marks && not (null marks) then st.month /= Drawn else st.listOpen
          -- The click's change is shown once the options or their write
          -- change; another reader starts with nothing sent or said.
          let moved = input.options /= st.input.options || input.writingOptions /= st.input.writingOptions || input.settingsRead /= st.input.settingsRead || input.reader /= st.input.reader
          put st {input, marks, listOpen, sent = st.sent && not moved, problem = if moved then Nothing else st.problem}
          when (marks /= st.marks) $
            for_ st.shown (\el -> H.sync (liftIO (island.showDays el marks)))
          tellTime
          happen (M.Inputs (machineInput (kindData input)))
      -- Drawn, the month folds the list, unless the reader has the focus
      -- in it: the check and the fold are one call of the browser's, made
      -- in this step. The list's attribute stays as it was made
      -- ('listOpen'), so no render opens or folds it again.
      MonthDrawn Nothing -> do
        modify (\st -> st {month = Drawn})
        gets (\st -> st.allDays) >>= H.getRef >>= traverse_ (H.sync . liftIO . island.foldDays)
      MonthDrawn (Just _) -> modify (\st -> st {month = Failed})
      RangeShown range -> tellTime >> happen (M.Ranged range)
      TryAgain -> happen M.Retry
      -- The calendar taken out of the options, when the options of the
      -- input as they are in this step hold it, or else put in: told to
      -- the host as an edit, which it applies to the options as the
      -- server keeps them when it writes them (a subscription made on
      -- another device since this tab read them stays). Nothing while a
      -- change is under way, and nothing before the reader's options are
      -- read: the line says why.
      ToggleSubscription -> do
        st <- get
        let here = st.input.page
            edit
              | isSubscribed here.id st.input.options = Right . unsubscribe here.id
              | otherwise = subscribe Subscription {page = here.id, space = here.space}
        when (isJust st.input.user && not st.sent && not st.input.writingOptions) $
          if st.input.settingsRead
            then do
              modify (\s -> s {sent = True, problem = Nothing})
              H.raise (ChangeOptions edit)
            else modify (\s -> s {problem = Just notRead})
      DayClicked d -> gets (\st -> dayLink st.input.under d) >>= traverse_ openLink
      Followed l click -> followLink l click
      Finalize -> gets (\st -> st.shown) >>= traverse_ (H.sync . liftIO . island.dropDays)

    happen :: M.Event -> H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    happen = Machine.happen machineSpec

    -- Tell the machine the time, read from the reader's clock in place,
    -- where there is one: before a change of the input or the range, so
    -- that the entries drawn after it are marked by the time as it is.
    tellTime :: H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    tellTime = gets (\st -> st.input.clock) >>= traverse_ (\clock -> H.sync (liftIO clock.readNow) >>= happen . M.Clock Nothing)

    -- The machine's step runs in one change of the state, and its effects
    -- are carried out in their order, none waiting: a read is an ask,
    -- whose work, forked ('Machine.run', in 'H.async'), reads the day's
    -- page found in the input of this step, parses it and reads the clock,
    -- and whose answer is stepped when it comes; the entries are told to
    -- the month in place, through 'H.sync'. A wake is a pause of what the
    -- reader's clock says is left until its moment ('waitUntil', asked in
    -- place, which counts a change of summer time on the way), at most
    -- 'M.longestPause' ('Machine.delay', which the test's clock drives and
    -- a wait for a quiet program does not wait for: a wake may be hours
    -- away), under the key '()', which 'M.StopWake' cancels, killing the
    -- pause's fork; then the clock is read in a fork, and its time
    -- stepped.
    machineSpec :: Machine.Spec () (State m) (Action m) Empty OptionsChange m M.Event M.Effect M.Model
    machineSpec = Machine.Spec {Machine.step = M.step, Machine.carry = carry, Machine.get = \st -> st.machine, Machine.set = \machine st -> st {machine}}

    carry :: M.Effect -> Machine.Carry () (State m) (Action m) Empty OptionsChange m M.Event
    carry = \case
      M.ReadDay ticket page day ->
        Machine.AskWith
          (gets (\st -> (find (\c -> c.page.id == page) st.input.under, st.input.clock)))
          (\(child, clock) -> Machine.run ((,) <$> readEntries day child <*> liftIO (traverse (\c -> c.readNow) clock)))
          ( \case
              Right (entries, time) -> M.Answered ticket entries time
              Left _ -> M.Answered ticket (Left "The day's page could not be read.") Nothing
          )
      M.Draw range entries -> Machine.Now $ gets (\st -> st.shown) >>= traverse_ (\el -> Sync.sync (liftIO (island.showDayEntries el range entries)))
      M.WakeAt ticket at byLocalTime ->
        Machine.AskUnderWith
          ()
          (gets (\st -> st.input.clock) >>= traverse (\clock -> Sync.sync (liftIO (pauseUntil clock at byLocalTime))))
          ( \pause -> case min M.longestPause (fromMaybe byLocalTime pause) of
              -- A moment passed already: no pause, the time is read at once.
              left | left <= 0 -> Machine.run (pure ())
              left -> Machine.delay left
          )
          (const (M.Woke ticket))
      M.StopWake -> Machine.Cancel ()
      M.ReadClock ticket ->
        Machine.AskWith
          (gets (\st -> st.input.clock))
          (Machine.run . liftIO . traverse (\c -> c.readNow))
          (either (const M.Unclocked) (maybe M.Unclocked (M.Clock (Just ticket))))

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

-- | What the button's title says it does.
subscribeHint :: Text
subscribeHint = "Keep this calendar among your subscriptions, with your account, or take it out."

-- | What the button says, in its title and when it is clicked, before the
-- reader's options are read. The shell reads them with the session, and
-- again when the page is reloaded or the settings' "Plugins" are opened;
-- it does not try again by itself after a read that failed.
notRead :: Text
notRead = "Your settings are still being read. If this lasts, reload the page."

-- | What the line under the month says when the entries of some days in
-- the range shown could not be read.
failedText :: Int -> Text
failedText = \case
  1 -> "The entries of 1 day could not be read."
  n -> "The entries of " <> show n <> " days could not be read."

-- | The entries of a day's page, read for a date and parsed
-- ('M.entriesOfDay': none when the page's title names that date no more),
-- and evaluated before they are given back, so that the parse is done in
-- the read's fork, not in the step that takes the answer or in a render.
readEntries :: (MonadIO m) => Day -> Maybe (Child m) -> m (Either Text [DayEntry])
readEntries day = \case
  Nothing -> pure (Left "The day's page is no longer under the calendar.")
  Just c -> c.readText >>= \answer -> liftIO (evaluate (forced (answer >>= \p -> M.entriesOfDay day p.title p.body)))
  where
    -- An entry is strict in its fields, so an entry evaluated is
    -- evaluated whole.
    forced r = case r of
      Left why -> T.length why `seq` r
      Right es -> foldl' (flip seq) () es `seq` r
