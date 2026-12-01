{-# LANGUAGE QuasiQuotes #-}

-- | The start page's "Today": the calendar plugin's section of the start
-- page ("Wiki.App.Plugin"'s 'StartSection'). For a reader subscribed to
-- calendars ("Wiki.App.Plugin.Calendar.Options"), it shows the entries of
-- today's page of each calendar as one list, and under "Still to do" the
-- highlighted tasks missed on the days before today
-- ("Wiki.App.Plugin.Calendar.Brief.Machine"'s 'M.daysBack'), each a link
-- to its day's page with its calendar's name.
--
-- The calendars' pages are listed and read through the host
-- ('OwnPages'), as a calendar's own page reads them, so an encrypted
-- space works as a plain one, its pages decrypted in this browser. Which
-- list and which page is read, and when, is the machine's, which the
-- section runs as the calendar's month runs its own.
--
-- The section's first render draws from its input alone, so that the page
-- the server renders is the page the program shows: nothing for a reader
-- with no subscription, and otherwise the heading and a place for the
-- list, at least as tall as a few lines. Nothing is read before the start
-- page has settled and the reader's clock is given.
--
-- A task's box is a control for a reader who may edit the calendar's days:
-- a click sets the box on the day's page, through the host
-- ('OwnPages''s @setTasks@), which changes nothing but boxes. From the
-- click to the answer the box shows its new state and is busy; a failure
-- puts it back, with a note. For a reader who may not edit, the box shows
-- the state and is no control.
--
-- The section says it has drawn what the reads gave in its attribute
-- @data-drawn@, for whoever waits for it (a test).
module Wiki.App.Plugin.Calendar.Brief
  ( section
  )
where

import Control.Monad.UUID (MonadUUID)
import DOM.HTML.Indexed qualified as I
import Data.Map.Strict qualified as Map
import Data.Row (Empty)
import Data.Text qualified as T
import Data.Time (Day, UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.Machine qualified as Machine
import Halogen.Sync qualified as Sync
import Halogen.TH (hh)
import Protolude hiding (State)
import Wiki.App.Plugin (Link, LinkClick, OptionsChange (..), OwnPage (..), OwnPages (..), PageRef, PageText (..), ReaderClock (..), StartData (..), StartInput (..), TaskRefusal (..), Unreached (..), attr, followLink, linkProps, startData)
import Wiki.App.Plugin.Calendar.Brief.Machine qualified as M
import Wiki.App.Plugin.Calendar.Clock (pauseUntil)
import Wiki.App.Plugin.Calendar.Machine (Version (..), longestDay, longestPause)
import Wiki.App.Plugin.Calendar.Options (Subscription (..), subscriptions, unsubscribe)
import Wiki.Core.Id (PageId (..))
import Wiki.Core.Markdown.Ast (parseMarkdown)
import Wiki.Core.Markdown.Day (DayEntry (..), EntryTime (..), dayOfTitle, pageDayTasks)
import Wiki.Core.Page (PageSummary (..))

data State m = State
  { input :: StartInput m
  , machine :: Machine.Machine () (M.Event PageRef) (M.Model PageRef)
  , sent :: Bool
  -- ^ Whether an "Unsubscribe" told the host an edit the input has not
  -- shown yet. Until it does, no other "Unsubscribe" is taken.
  , problem :: Maybe Text
  -- ^ Why the last "Unsubscribe" changed nothing (the reader's options
  -- are not read yet), until the input changes.
  }

data Action m
  = Initialize
  | Receive (StartInput m)
  | TryAgain
  | Unsubscribe PageId
  | Followed Link LinkClick
  | -- | The box of the task with this index, on this day's page as read
    -- with this base, set to this state.
    Ticked PageId UTCTime Int Bool

-- | What the machine is told of the section's input: the reader's session,
-- whether the start page has settled, and the calendars subscribed to.
machineInput :: StartData -> M.Input
machineInput given = M.Input {reader = given.reader, settled = given.pageSettled, calendars = [(s.page, Just s.space) | s <- subscriptions given.options]}

-- | The section.
section :: forall m. (Typeable m, MonadUUID m, MonadIO m) => H.Component (Const Void) (StartInput m) OptionsChange m
section =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> pure State {input, machine = Machine.new (M.initial (machineInput (startData input))), sent = False, problem = Nothing}
      , render
      , eval =
          H.mkEval
            H.defaultEval
              { H.handleAction = handleAction
              , H.receive = Just . Receive
              , H.initialize = Just Initialize
              }
      }
  where
    render :: State m -> H.ComponentHTML (Action m) Empty m
    render st = case model.input.calendars of
      [] -> [hh|<div class="start-brief-none"></div>|]
      _ ->
        [hh|
          <section class="start-brief" aria-label="Today" {{ [attr "data-drawn" (if M.quiet model then "true" else "false")] }}>
            <h2 class="start-brief-title">Today</h2>
            <div class="start-brief-body">{{ body }}</div>
            <div class="start-brief-failed" role="alert">{{ failures }}</div>
          </section>
        |]
      where
        model = Machine.current st.machine
        seen = M.shown model
        busy = st.sent || st.input.writingOptions || not st.input.settingsRead
        -- Today's entries; when there are none, "Nothing for today." only
        -- once everything of today is known, the reading line while some of
        -- it is still read, and nothing when what is not known waits for the
        -- reader (a failure, a calendar this browser cannot open), whose
        -- rows say so.
        todayList
          | not (null seen.today) = [entryList seen.today]
          | otherwise = case seen.todayKnown of
              M.AllKnown -> [[hh|<p class="start-brief-empty">Nothing for today.</p>|]]
              M.Pending -> [[hh|<p class="start-brief-status">Reading your calendars…</p>|]]
              M.Unknowable -> []
        body =
          todayList
            <> [ [hh|<p class="start-brief-no-page">No page for today in {{ names }}.</p>|]
               | not (null seen.noPage)
               , let names = intersperse (HH.text ", ") [[hh|<a {{ linkProps (st.input.own.link r) (Followed (st.input.own.link r)) }}>{{ n }}</a>|] | (n, r) <- seen.noPage]
               ]
            <> map unlistedRow seen.unlisted
            <> [ [hh|
                      <div class="start-brief-earlier">
                        <h3 class="start-brief-subtitle">Still to do</h3>
                        {% for (d, ls) in seen.earlier %}
                          <h4 class="start-brief-date"><time {{ [attr "datetime" (toS (iso8601Show d))] }}>{{ dateName d }}</time></h4>
                          {{ entryList ls }}
                        {% end %}
                      </div>
                    |]
               | not (null seen.earlier)
               ]
        -- A list of lines, each keyed by its day's page and its place in
        -- it, so that a box keeps its element, and the focus, when the
        -- list is drawn again.
        entryList :: [M.Line PageRef] -> H.ComponentHTML (Action m) Empty m
        entryList ls = HH.keyed @I.HTMLul (HH.ElemName "ul") [attr "class" "start-brief-list"] [(l.dayPage.text <> ":" <> show l.place, line l) | l <- ls]
        line :: M.Line PageRef -> H.ComponentHTML (Action m) Empty m
        line l =
          let dayLink = st.input.own.link l.dayRef
              classes = T.unwords (["start-brief-entry"] <> ["start-brief-highlight" | l.entry.highlight] <> ["start-brief-done" | l.entry.task == Just True] <> ["start-brief-missed" | l.missedNow])
           in [hh|
                <li {{ [attr "class" classes] }}>
                  {% for done in maybeToList l.entry.task %}{{ box l done }}{% end %}
                  <a {{ linkProps dayLink (Followed dayLink) }}>
                    {% for named in maybeToList (taskName l) %}<span class="visually-hidden">{{ named }}</span>{% end %}
                    {% for t in maybeToList (timeText l.entry.time) %}<span class="start-brief-time">{{ t }}</span>{% end %}
                    <span class="start-brief-label">{{ if T.null l.entry.label then "Entry" else l.entry.label }}</span>
                    <span class="start-brief-calendar">{{ l.calendar }}</span>
                  </a>
                </li>
              |]
        -- A task's box, beside its link: a checkbox named by the task for a
        -- reader who may tick it, showing a tick not answered yet as busy;
        -- otherwise its state, disabled.
        box :: M.Line PageRef -> Bool -> H.ComponentHTML (Action m) Empty m
        box l done =
          let state' = fromMaybe done l.pending
              name = if T.null l.entry.label then "Entry" else l.entry.label
              sign = if state' then "\x2611" else "\x2610" :: Text
              checked = if state' then "true" else "false" :: Text
           in case l.index of
                Just i
                  | l.mayTick ->
                      [hh|<button type="button" role="checkbox" class="start-brief-box" {{ [attr "aria-checked" checked, attr "aria-label" name] }} {{ [attr "aria-busy" "true" | isJust l.pending] }} onClick={{ const (Ticked l.dayPage l.base i (not state')) }}><span aria-hidden="true">{{ sign }}</span></button>|]
                _ -> [hh|<span role="checkbox" class="start-brief-box" aria-disabled="true" {{ [attr "aria-checked" checked, attr "aria-label" name] }}><span aria-hidden="true">{{ sign }}</span></span>|]
        unlistedRow (p, u) = case u of
          M.Gone -> gone "A calendar you subscribed to is gone, or no longer one you may read."
          M.NotCalendar title -> gone ("“" <> title <> "” is no longer a calendar.")
          M.Locked _ ->
            let opening = st.input.own.permanent p
             in [hh|<p class="start-brief-locked">An encrypted calendar: <a {{ linkProps opening (Followed opening) }}>open it</a> to read it here.</p>|]
          -- A space that asks each time it is opened is never opened from
          -- the start page: its entries are on the calendar's own page.
          M.Gated ->
            let opening = st.input.own.permanent p
             in [hh|<p class="start-brief-locked">An encrypted calendar that asks for your passkey or password each time: its entries are shown on <a {{ linkProps opening (Followed opening) }}>its own page</a>.</p>|]
          M.Failed _ -> HH.text ""
          where
            gone :: Text -> H.ComponentHTML (Action m) Empty m
            gone what =
              [hh|
                <p class="start-brief-gone">
                  {{ what }}
                  <button type="button" class="start-brief-unsubscribe" {{ [attr "aria-busy" "true" | busy] }} {{ [attr "aria-disabled" "true" | busy] }} onClick={{ const (Unsubscribe p) }}>Unsubscribe</button>
                </p>
              |]
        -- The failures, with "Try again": the days whose pages could not
        -- be read, the calendars that could not be listed, and why the last
        -- change of the subscriptions was not made. Its place is always
        -- there, so that a screen reader hears it when it comes.
        failures =
          let listsFailed = [why | (_, M.Failed why) <- seen.unlisted]
              said = maybeToList (st.problem <|> st.input.refused)
           in [[hh|<p class="start-brief-problem">{{ why }}</p>|] | why <- said]
                <> [ [hh|<p class="start-brief-note">{{ maybe "" (\(c, d) -> c <> ", " <> dateName d <> ": ") at }}{{ noted }}</p>|]
                   | (at, noted) <- seen.tickNotes
                   ]
                <> [ [hh|
                      <div class="error stale-reload">
                        <p>{{ failedText seen.unread (length listsFailed) }}</p>
                        <button type="button" class="retry" onClick={{ const TryAgain }}>Try again</button>
                      </div>
                    |]
                   | seen.unread > 0 || not (null listsFailed)
                   ]

    handleAction :: Action m -> H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    handleAction = \case
      -- The time, read once as the section starts.
      Initialize -> tellTime
      -- The shell gives its input at each of its renders: taken only when
      -- its data changed. The machine is told the time before it is told
      -- the input, so that what it asks then is for the time as it is.
      Receive input -> do
        st <- get
        unless (input == st.input) $ do
          let moved = input.options /= st.input.options || input.writingOptions /= st.input.writingOptions || input.settingsRead /= st.input.settingsRead || input.reader /= st.input.reader
          time <- traverse (\clock -> H.sync (liftIO clock.readNow)) input.clock
          put st {input, sent = st.sent && not moved, problem = if moved then Nothing else st.problem}
          happen (M.Inputs (machineInput (startData input)) time)
      TryAgain -> happen M.Retry
      -- A calendar taken out of the options as the server keeps them, as
      -- the calendar's "Unsubscribe" does.
      Unsubscribe p -> do
        st <- get
        when (isJust st.input.user && not st.sent && not st.input.writingOptions) $
          if st.input.settingsRead
            then do
              modify (\s -> s {sent = True, problem = Nothing})
              H.raise (ChangeOptions (Right . unsubscribe p))
            else modify (\s -> s {problem = Just notRead})
      Followed l click -> followLink l click
      Ticked page base index want -> happen (M.Tick page base index want)

    happen :: M.Event PageRef -> H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    happen = Machine.happen machineSpec

    tellTime :: H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    tellTime = gets (\st -> st.input.clock) >>= traverse_ (\clock -> H.sync (liftIO clock.readNow) >>= happen . M.Clock Nothing)

    -- The machine's step runs in one change of the state, and its effects
    -- are carried out in their order, none waiting, as the calendar's
    -- month carries out its own ("Wiki.App.Plugin.Calendar"): a list and a
    -- read are asks whose work, forked, lists or reads and parses through
    -- the host's reads of this step's input; a wake is a pause, cancelled
    -- by 'M.StopWake'.
    machineSpec :: Machine.Spec () (State m) (Action m) Empty OptionsChange m (M.Event PageRef) (M.Effect PageRef) (M.Model PageRef)
    machineSpec = Machine.Spec {Machine.step = M.step, Machine.carry = carry, Machine.get = \st -> st.machine, Machine.set = \machine st -> st {machine}}

    carry :: M.Effect PageRef -> Machine.Carry () (State m) (Action m) Empty OptionsChange m (M.Event PageRef)
    carry = \case
      M.List ticket wanted ->
        Machine.AskWith
          (gets (\st -> st.input.own))
          (\own -> Machine.run (own.list wanted))
          ( \case
              Right answer -> M.Lists ticket (Map.map (bimap unlistedOf listedOf) answer)
              Left _ -> M.Lists ticket (Map.fromList [(p, Left (M.Failed "The calendars could not be listed.")) | (p, _) <- wanted])
          )
      M.ReadDay ticket ref day ->
        Machine.AskWith
          (gets (\st -> (st.input.own, st.input.clock)))
          (\(own, clock) -> Machine.run ((,) <$> (own.readPage ref >>= \answer -> forced (answer >>= dayReadOf day)) <*> liftIO (traverse (\c -> c.readNow) clock)))
          ( \case
              Right (entries, time) -> M.Answered ticket entries time
              Left _ -> M.Answered ticket (Left "The day's page could not be read.") Nothing
          )
      -- The boxes set by the host; the page it answers with is read as the
      -- day's page, in the write's fork.
      M.SetTasks ticket ref day base ticks ->
        Machine.AskWith
          (gets (\st -> (st.input.own, st.input.clock)))
          (\(own, clock) -> Machine.run ((,) <$> (own.setTasks ref base ticks >>= outcomeOf day) <*> liftIO (traverse (\c -> c.readNow) clock)))
          ( \case
              Right (outcome, time) -> M.Wrote ticket outcome time
              Left _ -> M.Wrote ticket (M.NotSaved "The tick could not be saved.") Nothing
          )
      M.WakeAt ticket at byLocalTime ->
        Machine.AskUnderWith
          ()
          (gets (\st -> st.input.clock) >>= traverse (\clock -> Sync.sync (liftIO (pauseUntil clock at byLocalTime))))
          ( \pause -> case min longestPause (fromMaybe byLocalTime pause) of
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

-- | Why the host gave no calendar, as the machine knows it.
unlistedOf :: Unreached -> M.Unlisted
unlistedOf = \case
  Gone -> M.Gone
  NotOwnKind title -> M.NotCalendar title
  Gated -> M.Gated
  KeyNeeded why -> M.Locked why
  Unlisted why -> M.Failed why

-- | A calendar as the host listed it, as the machine knows it: its title,
-- its reference, whether the reader may edit its days, and the pages under
-- it with their versions.
listedOf :: OwnPage -> (Text, PageRef, Bool, [M.Under PageRef])
listedOf o = (o.page.title, o.ref, o.mayEdit, [M.Under {page = c.id, title = c.title, template = c.template, version = Version c.updatedAt, ref = r} | (c, r) <- o.under])

-- | A day's page read for a date: its entries with their tasks' indices,
-- and the version of its text. A page whose title names that date no more,
-- or too long to read, has no entries, as the calendar's month says
-- ("Wiki.App.Plugin.Calendar.Machine"'s @entriesOfDay@).
dayReadOf :: Day -> PageText -> Either Text M.DayRead
dayReadOf day p
  | dayOfTitle p.title /= Just day = Left "The day's page has another title now."
  | T.length p.body > longestDay = Left "The day's page is too long to read for the calendar."
  | otherwise = bimap (const "The day's page could not be read.") (\doc -> M.DayRead {base = p.updatedAt, entries = pageDayTasks doc}) (parseMarkdown p.body)

-- | A read evaluated in the fork that made it, so that the step that takes
-- it parses nothing.
forced :: (MonadIO m) => Either Text M.DayRead -> m (Either Text M.DayRead)
forced r = liftIO . evaluate $ case r of
  Left why -> T.length why `seq` r
  Right got -> foldl' (\acc (e, i) -> e `seq` i `seq` acc) () got.entries `seq` r

-- | A write's answer as the machine takes it. The page saved, or as it is
-- now, is read as the day's page; one that cannot be read so lists the
-- calendars again.
outcomeOf :: (MonadIO m) => Day -> Either TaskRefusal PageText -> m M.Outcome
outcomeOf day = \case
  Right p -> forced (dayReadOf day p) <&> either (const (M.ChangedTo Nothing)) M.Saved
  Left (Changed (Just p)) -> forced (dayReadOf day p) <&> M.ChangedTo . rightToMaybe
  Left (Changed Nothing) -> pure (M.ChangedTo Nothing)
  Left (NotSaved why) -> pure (M.NotSaved why)

-- | What a screen reader hears before a task, as the calendar's month
-- names it: done, missed, or to do; nothing for an entry that is no task.
-- The box's sign is hidden from it.
taskName :: M.Line r -> Maybe Text
taskName l = case l.entry.task of
  Just True -> Just "Done: "
  Just False
    | l.missedNow -> Just "Missed: "
    | otherwise -> Just "To do: "
  Nothing -> Nothing

-- | An entry's time as the list shows it: "09:00", or "09:00–10:30".
timeText :: EntryTime -> Maybe Text
timeText = \case
  AllDay -> Nothing
  At start -> Just (clockText start)
  Span start end -> Just (clockText start <> "\x2013" <> clockText end)
  where
    clockText t = toS (formatTime defaultTimeLocale "%H:%M" t)

-- | A day under "Still to do": "Friday, 27 November".
dateName :: Day -> Text
dateName = toS . formatTime defaultTimeLocale "%A, %-d %B"

-- | What the line of failures says.
failedText :: Int -> Int -> Text
failedText days lists =
  T.unwords $
    ["Some of your calendars could not be listed." | lists > 0]
      <> [ case days of
             1 -> "The entries of 1 day could not be read."
             n -> "The entries of " <> show n <> " days could not be read."
         | days > 0
         ]

-- | What "Unsubscribe" says before the reader's options are read.
notRead :: Text
notRead = "Your settings are still being read. If this lasts, reload the page."
