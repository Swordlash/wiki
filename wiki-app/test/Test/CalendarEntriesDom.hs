-- | The entries in a calendar's month ("Wiki.Plugin.Calendar.Surface"), on the
-- in-memory DOM ("Test.Harness.MemDom"): the real surface, given an island
-- that keeps what the surface tells it (natively the browser's does
-- nothing), and days whose reads are held in a gate until the test
-- answers them with a text of its own. The surface reads nothing before
-- the month tells its range; then the days of the range, four at a time,
-- in the order of their dates; an answer reaches the island as entries,
-- with the tasks missed at the present time of the input; a failed read is
-- said under the month, and "Try again" reads it again; another reader
-- empties what the month shows, and an answer for the reader before is
-- dropped; a click on an entry opens its day. And the reader's clock is
-- read when the surface starts, when the range is told and with each
-- answer, then not again until the moment a task shown turns missed,
-- when it is read once and the task drawn missed; the page view reads
-- none for a calendar and runs no ticker. The island is told only the
-- entries of the range it shows, and those its view shows: a task that is
-- not highlighted is not told in the month and wakes nothing there; once
-- the island tells a week, it is told at once, and marked missed at its
-- hour.
--
-- The rules over every order of answers and changes are the machine's
-- properties (wiki-plugin-calendar's "Test.CalendarMachine").
module Test.CalendarEntriesDom (spec) where

import Data.Aeson (object, (.=))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import Data.Time (LocalTime (..), NominalDiffTime, TimeOfDay (..), addLocalTime, diffLocalTime, fromGregorian)
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.Subscription qualified as HS
import Halogen.Trace qualified as Trace
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec hiding (pending)
import Wiki.App.Backend (MonadWiki (..), Session, session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Common (pageRouteOf)
import Wiki.App.View.Page qualified as Page
import Wiki.Core.Id (PageId, UserId (..))
import Wiki.Core.Markdown.Day (EntryTime (..))
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (calendarKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Plugin (Child (..), KindInput (..), PageText (..), ReaderClock (..), WriteFailure (..))
import Wiki.Plugin.Calendar.Island (Marked (..), rangeText)
import Wiki.Plugin.Calendar.Machine (Entry (..))
import Wiki.Plugin.Calendar.Surface (Island (..), surfaceWith)
import Wiki.Plugin.Internal.Link (linkTo)

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

-- | 'Told' is what the surface told the island, in order: days, or the
-- entries of a range (as @wiki-calendar-range@ names it).
data Told = Days [Marked] | Entries Text [Entry]

-- | An island that keeps what it is told.
keeping :: IORef [Told] -> Island
keeping told =
  Island
    { showDays = \_ ms -> modifyIORef' told (<> [Days ms])
    , showDayEntries = \_ r es -> modifyIORef' told (<> [Entries (rangeText r) es])
    , dropDays = \_ -> pass
    , foldDays = \_ -> pass
    }

-- | The entries the island was told last, if it was told any.
lastEntries :: IORef [Told] -> IO (Maybe [Entry])
lastEntries told = fmap snd <$> lastTold told

-- | The range and the entries the island was told last, if it was told
-- any.
lastTold :: IORef [Told] -> IO (Maybe (Text, [Entry]))
lastTold told = lastMay . mapMaybe (\case Entries r es -> Just (r, es); Days _ -> Nothing) <$> readIORef told

-- | The demo's team space, with a calendar "Week" holding six days, from
-- 20 to 25 November 2026; the surface's input for it, for a reader, with
-- the reads of its days held in a gate; and where the router went.
data Wiki = Wiki
  { wiki :: IORef MemState
  , router :: Router Route
  , went :: IORef [Route]
  , spaces :: [Space]
  , team :: Space
  , calendarPage :: P.Page
  , admin :: Session
  }

run :: IORef MemState -> MemWiki MemDOM a -> MemDOM a
run = runMemWiki

withWiki :: (Wiki -> IO a) -> IO a
withWiki body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  router <- runMemDOM (run wiki (Router.newRouter "/" Unknown route))
  went <- newIORef []
  _ <- HS.subscribe (Router.changes router) (\r -> modifyIORef' went (<> [r]))
  (admin, spaces, team, calendarPage) <- runMemDOM . run wiki $ do
    admin <- session
    spaces <- listSpaces
    team <- orPanic <$> getSpace (slugs ["team"])
    week <- orPanic <$> createPageOf calendarKind team.id Nothing "Week" ""
    for_ [20 .. 25 :: Int] $ \d -> orPanic <$> createPage team.id (Just week.id) ("2026-11-" <> show d) "A day."
    pure (admin, spaces, team, week)
  outcome <- body Wiki {wiki, router, went, spaces, team, calendarPage, admin}
  Router.stop router
  pure outcome

-- | The surface's input, for this reader's session and clock, the read of
-- each day held in the gate.
inputOf :: Wiki -> Gate PageId (Either Text PageText) -> Int -> Maybe ReaderClock -> IO (KindInput (MemWiki MemDOM))
inputOf w gate who time = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  pure
    KindInput
      { page = w.calendarPage
      , under = [Child {page = c, link = linkTo w.router (pageRouteOf w.spaces w.team ps c.id), readText = liftIO (hold gate c.id)} | c <- ps, c.parent == Just w.calendarPage.id]
      , write = \_ -> pure (Left (Refused "No write in this test."))
      , user = Nothing
      , login = Nothing
      , displayName = Nothing
      , mayAdminister = False
      , options = Nothing
      , refused = Nothing
      , writingOptions = False
      , settingsRead = True
      , mayEdit = True
      , reader = who
      , clock = time
      }

-- | The pages of the calendar's days, by date: 20 November is "2026-11-20".
dayPages :: Wiki -> IO [(Text, PageSummary)]
dayPages w = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  pure [(c.title, c) | c <- ps, c.parent == Just w.calendarPage.id]

-- | The text of a day's page, as the read answers it.
textOf' :: PageSummary -> Text -> Either Text PageText
textOf' c body = Right PageText {id = c.id, title = c.title, body, updatedAt = c.updatedAt}

-- | The dates of the days whose reads the gate holds, in order.
heldDates :: [(Text, PageSummary)] -> [Held PageId r] -> [Text]
heldDates ds hs = [t | h <- hs, (t, c) <- ds, c.id == h.asked]

-- | The month's range, as the island tells it when it draws November.
november :: Text
november = "month 2026-10-26 2026-12-07"

-- | Noon of 27 November 2026, the input's present time.
noon :: LocalTime
noon = LocalTime (fromGregorian 2026 11 27) (TimeOfDay 12 0 0)

-- | A reader's clock that stays at a time.
stopped :: LocalTime -> ReaderClock
stopped t = ReaderClock {readNow = pure t, waitUntil = \at -> pure (diffLocalTime at t)}

-- | The reader's clock on the test's clock, from a time, counting its reads
-- of the present time. The test's clock has no summer time: how long
-- until a moment is the difference of the two local times.
counting :: TestClock -> LocalTime -> IO (ReaderClock, IO Int)
counting clock start = do
  reads' <- newIORef (0 :: Int)
  let wall = (`addLocalTime` start) <$> now clock
  pure (ReaderClock {readNow = modifyIORef' reads' (+ 1) >> wall, waitUntil = \at -> diffLocalTime at <$> wall}, readIORef reads')

-- | The program's trace while the body runs ("Halogen.Trace").
withTrace :: (IORef [Trace.Event] -> IO a) -> IO a
withTrace body = do
  events <- newIORef []
  bracket (Trace.subscribe (\e -> atomicModifyIORef' events (\es -> (e : es, ())))) identity (\_ -> body events)

-- | How many forks of the view's components are alive, made and not ended:
-- the surface's wake, when no read is out. The view's components are those
-- whose root on the page is the root of the view.
liveForks :: IORef [Trace.Event] -> View q i o -> IO Int
liveForks events view = do
  es <- reverse <$> readIORef events
  root <- headMay <$> N.childNodes view.container
  let made = ordNub [e.tag.id | e <- es, Trace.Mounted <- [e.what]]
  mine <- filterM (\i -> (\n -> isJust root && (N.toNative <$> n) == root) <$> Trace.rootNode i) made
  let forked = Set.fromList [(e.tag.id, f) | e <- es, Trace.Forked f <- [e.what], e.tag.id `elem` mine]
      ended = Set.fromList [(e.tag.id, f) | e <- es, Trace.ForkEnded f <- [e.what]]
  pure (Set.size (forked `Set.difference` ended))

-- | A day's list: a highlighted entry at nine, a plain one, a highlighted
-- task done, and a highlighted task to do at ten, which is missed by noon
-- of a later day.
dayText :: Text
dayText = "{.day}\n- ! 09:00 Standup\n- Lunch\n- [x] ! Pay the invoice\n- [ ] ! 10:00 Call the bank\n"

spec :: Spec
spec = describe "the entries in a calendar's month" $ do
  it "reads the days of the range the month shows, four at a time, and tells the month their entries" $ withWiki $ \w -> do
    gate <- newGate
    told <- newIORef []
    ds <- dayPages w
    input <- inputOf w gate 0 (Just (stopped noon))
    withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
      settleHolding view (holds gate)
      -- Before the month tells its range, nothing is read.
      held gate >>= (`shouldBe` []) . map (\h -> h.number)
      lastEntries told >>= (`shouldBe` Nothing) . fmap length
      month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= november])
      settleHolding view (holds gate)
      heldNow <- held gate
      -- Forked together, the reads reach the gate in any order.
      sort (heldDates ds heldNow) `shouldBe` ["2026-11-20", "2026-11-21", "2026-11-22", "2026-11-23"]
      -- The 20th answers: the entries the month shows reach it, the
      -- highlighted ones, the task to do missed by noon of the 27th; and
      -- the fifth day is read.
      for_ (find' "2026-11-20" ds heldNow) $ \(h, c) -> answer gate h (textOf' c dayText)
      settleHolding view (holds gate)
      lastTold told
        `shouldReturn` Just
          ( november
          ,
            [ Entry {date = fromGregorian 2026 11 20, place = 0, time = At (TimeOfDay 9 0 0), label = "Standup", highlight = True, task = Nothing, missed = False}
            , Entry {date = fromGregorian 2026 11 20, place = 2, time = AllDay, label = "Pay the invoice", highlight = True, task = Just True, missed = False}
            , Entry {date = fromGregorian 2026 11 20, place = 3, time = At (TimeOfDay 10 0 0), label = "Call the bank", highlight = True, task = Just False, missed = True}
            ]
          )
      held gate >>= (`shouldBe` ["2026-11-21", "2026-11-22", "2026-11-23", "2026-11-24"]) . sort . heldDates ds

  it "says how many days' entries could not be read, and reads them again on \"Try again\"" $ withWiki $ \w -> do
    gate <- newGate
    told <- newIORef []
    ds <- dayPages w
    input <- inputOf w gate 0 (Just (stopped noon))
    withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
      settleHolding view (holds gate)
      month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("day 2026-11-22 2026-11-23" :: Text)])
      settleHolding view (holds gate)
      textOf view ".calendar-entries-failed" `shouldReturn` ""
      heldNow <- held gate
      heldDates ds heldNow `shouldBe` ["2026-11-22"]
      traverse_ (\h -> answer gate h (Left "The server could not be reached.")) heldNow
      settleHolding view (holds gate)
      textOf view ".calendar-entries-failed p" `shouldReturn` "The entries of 1 day could not be read."
      -- Failed, the day is not read again by itself.
      length <$> held gate `shouldReturn` 0
      click view ".calendar-entries-failed button"
      settleHolding view (holds gate)
      again <- held gate
      heldDates ds again `shouldBe` ["2026-11-22"]
      textOf view ".calendar-entries-failed" `shouldReturn` ""
      for_ (find' "2026-11-22" ds again) $ \(h, c) -> answer gate h (textOf' c dayText)
      settleHolding view (holds gate)
      fmap length <$> lastEntries told `shouldReturn` Just 4

  it "counts a day whose page was renamed since the list was read as one that could not be read" $ withWiki $ \w -> do
    gate <- newGate
    told <- newIORef []
    ds <- dayPages w
    input <- inputOf w gate 0 (Just (stopped noon))
    withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
      settleHolding view (holds gate)
      month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("day 2026-11-22 2026-11-23" :: Text)])
      settleHolding view (holds gate)
      -- The page asked for the 22nd answers under another title: its
      -- entries are not the 22nd's, and nothing of them is drawn.
      heldNow <- held gate
      for_ (find' "2026-11-22" ds heldNow) $ \(h, c) -> answer gate h (Right PageText {id = c.id, title = "Notes", body = dayText, updatedAt = c.updatedAt})
      settleHolding view (holds gate)
      textOf view ".calendar-entries-failed p" `shouldReturn` "The entries of 1 day could not be read."
      lastEntries told `shouldReturn` Just []
      -- The check can fail: the same page under its date is taken.
      click view ".calendar-entries-failed button"
      settleHolding view (holds gate)
      again <- held gate
      for_ (find' "2026-11-22" ds again) $ \(h, c) -> answer gate h (textOf' c dayText)
      settleHolding view (holds gate)
      fmap length <$> lastEntries told `shouldReturn` Just 4

  it "empties what the month shows for another reader, and drops an answer for the reader before" $ withWiki $ \w -> do
    gate <- newGate
    told <- newIORef []
    ds <- dayPages w
    input <- inputOf w gate 0 (Just (stopped noon))
    withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
      settleHolding view (holds gate)
      month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= november])
      settleHolding view (holds gate)
      heldNow <- held gate
      for_ (find' "2026-11-20" ds heldNow) $ \(h, c) -> answer gate h (textOf' c dayText)
      settleHolding view (holds gate)
      fmap length <$> lastEntries told `shouldReturn` Just 3
      -- Another reader's session: the entries go, and the days are read
      -- again for them.
      setInput view =<< inputOf w gate 1 (Just (stopped noon))
      settleHolding view (holds gate)
      lastEntries told `shouldReturn` Just []
      -- The reads of the reader before answer now: dropped.
      older <- held gate
      for_ [(h, c) | h <- take 3 older, (_, c) <- ds, c.id == h.asked, h.number <= 5] $ \(h, c) -> answer gate h (textOf' c dayText)
      settleHolding view (holds gate)
      lastEntries told `shouldReturn` Just []
      -- The check can fail: an answer for this reader's read is taken.
      later <- held gate
      for_ (find' "2026-11-20" ds [h | h <- later, h.number > 5]) $ \(h, c) -> answer gate h (textOf' c dayText)
      settleHolding view (holds gate)
      fmap length <$> lastEntries told `shouldReturn` Just 3

  it "opens the day of an entry clicked in the month" $ withWiki $ \w -> do
    gate <- newGate
    told <- newIORef []
    input <- inputOf w gate 0 (Just (stopped noon))
    withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
      settleHolding view (holds gate)
      -- The island tells a click on an entry as a click on its day's
      -- number: the day's date.
      month view >>= N.dispatch "wiki-calendar-day" (object ["detail" .= ("2026-11-21" :: Text)])
      settleHolding view (holds gate)
    ds <- dayPages w
    ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
    readIORef w.went `shouldReturn` [pageRouteOf w.spaces w.team ps c.id | (t, c) <- ds, t == "2026-11-21"]

  it "reads the clock when the surface starts and with each answer, then only when a task shown turns missed" $
    withTrace $ \events -> withTestClock $ \clock -> withWiki $ \w -> do
      gate <- newGate
      told <- newIORef []
      ds <- dayPages w
      -- Half past one in the afternoon of the 24th, plus the test's clock.
      (theClock, reads') <- counting clock (LocalTime (fromGregorian 2026 11 24) (TimeOfDay 13 30 0))
      let missedNow = fmap (map (\e -> (e.label, e.missed))) <$> lastEntries told
      input <- inputOf w gate 0 (Just theClock)
      withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
        settleHolding view (holds gate)
        reads' `shouldReturn` 1
        month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("day 2026-11-24 2026-11-25" :: Text)])
        settleHolding view (holds gate)
        reads' `shouldReturn` 2
        held gate >>= traverse_ (\h -> for_ [c | (t, c) <- ds, t == "2026-11-24", c.id == h.asked] (answer gate h . (`textOf'` "{.day}\n- [ ] 14:00 Call the bank\n- [x] 09:00 Pay\n")))
        settleHolding view (holds gate)
        reads' `shouldReturn` 3
        missedNow `shouldReturn` Just [("Call the bank", False), ("Pay", False)]
        -- One wake is out, for two o'clock.
        liveForks events view `shouldReturn` 1
        -- Minutes pass before the task's hour: nothing is read.
        advance clock (minutes 29)
        settleHolding view (holds gate)
        reads' `shouldReturn` 3
        -- Past two: the wake reads the clock once, and the task is drawn
        -- missed. Nothing is pending any more: no wake is left.
        advance clock (minutes 2)
        settleHolding view (holds gate)
        reads' `shouldReturn` 4
        missedNow `shouldReturn` Just [("Call the bank", True), ("Pay", False)]
        liveForks events view `shouldReturn` 0
        -- Hours pass, and nothing is read.
        advance clock (minutes 300)
        settleHolding view (holds gate)
        reads' `shouldReturn` 4

  it "marks a task at once when its moment has passed by the time the wake is made, though the time it was made from is older" $
    withTestClock $ \clock -> withWiki $ \w -> do
      gate <- newGate
      told <- newIORef []
      ds <- dayPages w
      -- The first three reads of the clock give half past one, as if read
      -- before a tab slept; the reads after give the time on the test's
      -- clock, which the clock's waits always follow.
      let halfPast = LocalTime (fromGregorian 2026 11 24) (TimeOfDay 13 30 0)
          wall = (`addLocalTime` halfPast) <$> now clock
      reads' <- newIORef (0 :: Int)
      let theClock =
            ReaderClock
              { readNow = atomicModifyIORef' reads' (\n -> (n + 1, n)) >>= \n -> if n < 3 then pure halfPast else wall
              , waitUntil = \at -> diffLocalTime at <$> wall
              }
          missedNow = fmap (map (\e -> (e.label, e.missed))) <$> lastEntries told
      input <- inputOf w gate 0 (Just theClock)
      withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
        settleHolding view (holds gate)
        month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("day 2026-11-24 2026-11-25" :: Text)])
        settleHolding view (holds gate)
        -- Five past two on the clock when the read answers; its time read
        -- says half past one, so the wake is made for two o'clock, which
        -- the clock says has passed: the clock is read again, and the task
        -- is marked at once, without the half hour the old time would wait.
        advance clock (minutes 35)
        held gate >>= traverse_ (\h -> for_ [c | (t, c) <- ds, t == "2026-11-24", c.id == h.asked] (answer gate h . (`textOf'` "{.day}\n- [ ] 14:00 Call the bank\n")))
        settleHolding view (holds gate)
        missedNow `shouldReturn` Just [("Call the bank", True)]

  it "stops the wake out when the range shown no longer holds its task" $
    withTrace $ \events -> withTestClock $ \clock -> withWiki $ \w -> do
      gate <- newGate
      told <- newIORef []
      ds <- dayPages w
      (theClock, reads') <- counting clock (LocalTime (fromGregorian 2026 11 24) (TimeOfDay 13 30 0))
      input <- inputOf w gate 0 (Just theClock)
      let answerAll body = held gate >>= traverse_ (\h -> for_ [c | (_, c) <- ds, c.id == h.asked] (answer gate h . (`textOf'` body)))
      withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
        settleHolding view (holds gate)
        month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("day 2026-11-24 2026-11-25" :: Text)])
        settleHolding view (holds gate)
        answerAll "{.day}\n- [ ] 14:00 Call the bank\n"
        settleHolding view (holds gate)
        liveForks events view `shouldReturn` 1
        -- The 25th, whose page has no task: the wake is stopped, its
        -- pause's fork killed, and nothing wakes at two.
        month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("day 2026-11-25 2026-11-26" :: Text)])
        settleHolding view (holds gate)
        answerAll "{.day}\n- 09:00 Coffee\n"
        settleHolding view (holds gate)
        liveForks events view `shouldReturn` 0
        sofar <- reads'
        advance clock (minutes 60)
        settleHolding view (holds gate)
        reads' `shouldReturn` sofar

  it "tells the island a task that is not highlighted once it tells a week, and marks it missed at its hour" $
    withTrace $ \events -> withTestClock $ \clock -> withWiki $ \w -> do
      gate <- newGate
      told <- newIORef []
      ds <- dayPages w
      (theClock, _) <- counting clock (LocalTime (fromGregorian 2026 11 24) (TimeOfDay 13 30 0))
      input <- inputOf w gate 0 (Just theClock)
      let missedNow = fmap (map (\e -> (e.label, e.missed))) <$> lastEntries told
      withView (run w.wiki) (surfaceWith (keeping told)) input $ \view -> do
        -- Every read held is answered, the 24th with a task to do at two
        -- that is not highlighted, the others with no entry, until none is
        -- held.
        let answered = do
              heldNow <- held gate
              unless (null heldNow) $ do
                for_ heldNow $ \h -> for_ [(t, c) | (t, c) <- ds, c.id == h.asked] $ \(t, c) ->
                  answer gate h (textOf' c (if t == "2026-11-24" then "{.day}\n- [ ] 14:00 Call the bank\n" else "A day."))
                settleHolding view (holds gate)
                answered
        settleHolding view (holds gate)
        month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= november])
        settleHolding view (holds gate)
        answered
        -- The month shows highlighted entries only: the island is told
        -- none for the month, and no wake is out for the task.
        lastTold told `shouldReturn` Just (november, [])
        liveForks events view `shouldReturn` 0
        advance clock (minutes 10)
        settleHolding view (holds gate)
        -- The island tells the week of the 23rd: in that step it is told
        -- the week's entries, the task among them, from the reads kept,
        -- and a wake is out for two o'clock, which marks it missed. (The
        -- checks can fail: the month above has neither.)
        month view >>= N.dispatch "wiki-calendar-range" (object ["detail" .= ("week 2026-11-23 2026-11-30" :: Text)])
        settleHolding view (holds gate)
        held gate >>= (`shouldBe` []) . map (\h -> h.number)
        fmap fst <$> lastTold told `shouldReturn` Just "week 2026-11-23 2026-11-30"
        liveForks events view `shouldReturn` 1
        missedNow `shouldReturn` Just [("Call the bank", False)]
        advance clock (minutes 21)
        settleHolding view (holds gate)
        missedNow `shouldReturn` Just [("Call the bank", True)]

  it "reads no clock in the page view for a calendar, and runs no ticker for it" $
    withTestClock $ \clock -> withWiki $ \w -> do
      (theClock, reads') <- counting clock noon
      ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
      let pageInput = Page.Input {context = viewContextAs w.router w.admin w.spaces 0, space = w.team, pages = ps, path = slugs ["week"], version = Nothing, feed = Nothing, clock = Just theClock}
      withView (run w.wiki) Page.component pageInput $ \view -> do
        settle view
        isJust <$> find view ".calendar-month" `shouldReturn` True
        -- The surface's own read as it starts; natively no month tells a
        -- range, so nothing more is read.
        reads' `shouldReturn` 1
        advance clock (minutes 3)
        settle view
        reads' `shouldReturn` 1
        -- The count can grow: a day's page reads the clock when it is
        -- fetched (one of a past date, then not on the ticker).
        setInput view pageInput {Page.path = slugs ["week", "2026-11-25"]}
        settle view
        advance clock (minutes 3)
        settle view
        reads' `shouldReturn` 2
  where
    month view = find view ".calendar-month" >>= maybe (panic "no element for the month") pure
    find' date ds hs = [(h, c) | h <- hs, (t, c) <- ds, t == date, c.id == h.asked]
    minutes :: NominalDiffTime -> NominalDiffTime
    minutes = (* 60)
