-- | The rules of the calendar's reads of its days' pages
-- ("Wiki.App.Plugin.Calendar.Machine"), over generated orders of the
-- ranges the month shows, answers of the reads (in any order, failed or
-- not), and changes on the server and in the input, against a model of the
-- server: two calendars with pages under them, each page with a text and a
-- version that every change of the page makes new; a second reader who may
-- not view the first calendar; a list of the pages the input gives,
-- which follows the server only when it is read again; and the reader's
-- wall clock, which moves on its own and which the machine learns only as
-- the surface reads it: when it starts, before a change of its input or
-- its range, with each read's answer, and after a wake.
--
-- At every step: at most 'outAtOnce' reads out, never two of one page;
-- each read of a day in the range shown, listed, and not read at its
-- version; a page read once at a version under one reader and calendar,
-- and once more after each "Try again" that found its read failed, and
-- after each answer dropped for a version the list no longer gave; a read
-- kept only from the answer to its own ticket, under the reader and the
-- calendar of now, at the version it was asked for; nothing kept in the
-- step that changes the reader or the calendar; and the month told the
-- entries, with the range shown, each time they or the range change, none
-- outside the range nor one its view does not show, each task marked
-- missed as of the time last read. At most one wake out, for the earliest moment a task of the
-- range shown turns missed after the time last read, with the pause to it,
-- and none when no task can; a wake's late answer, or the clock read
-- after it, under a ticket not the wake's out, changes nothing; the clock
-- is read after a wake only for the wake out, once. Once the events stop,
-- the list is read again and the reader tries again: each failed day in
-- the range is read exactly once more, and every day in the range holds
-- what the server holds now; the month is told the entries the range
-- shows, and no other, with the tasks missed at the time.
module Test.CalendarMachine (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, LocalTime (..), TimeOfDay (..), UTCTime (..), addDays, addLocalTime, addUTCTime, dayOfWeek, diffLocalTime, fromGregorian, midnight, toGregorian)
import Data.Time.Format.ISO8601 (iso8601Show)
import Protolude hiding (Read)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
import Wiki.App.Plugin.Calendar.Machine
import Wiki.Core.Id (PageId (..))
import Wiki.Core.Markdown.Day (DayEntry (..), EntryTime (..), dayOfTitle, deadline, missed)

spec :: Spec
spec = describe "Wiki.App.Plugin.Calendar.Machine" $ do
  modifyMaxSuccess (const 300) . prop "keeps its rules over any order of ranges, answers, edits and changes of input" $
    forAll (scale (* 3) (listOf genMove)) $ \moves ->
      let played = foldl' play start moves
          (sim, checks) = drain played
       in checkCoverage
            . cover 20 (sim.staleEpoch > 0) "an answer dropped as another reader's or calendar's"
            . cover 10 (sim.oldVersion > 0) "an answer dropped for a version the list no longer gives"
            . cover 30 (sim.atBound > 0) "as many reads out as allowed"
            . cover 20 (sim.failedKept > 0) "a failed read kept"
            . cover 5 (sim.tooLong > 0) "a page too long to read"
            . cover 15 (sim.retried > 0) "a failed read tried again"
            . cover 20 (sim.rangeWithOut > 0) "the range changed while reads were out"
            . cover 10 (sim.epochWithOut > 0) "the reader or the calendar changed while reads were out"
            . cover 10 (any (\e -> e.missed) sim.lastDraw) "a missed task drawn"
            . cover 4 (sim.wakesFired > 0) "a wake's time read, and its marks drawn"
            . cover 4 (sim.missedByWake > 0) "a task drawn missed after a wake"
            . cover 10 (sim.wakesStopped > 0) "a wake stopped for another"
            . cover 10 (sim.staleWakes > 0) "a stopped wake's answer dropped"
            . cover 2 (sim.renamedRefused > 0) "a page renamed since the list was read, its read refused"
            . cover 2 (sim.blockedByDropped > 0) "a read waiting for a dropped read of the same page"
            . cover 30 (sim.viewChanges > 0) "the view changed"
            . cover 10 (sim.wakeByView > 0) "a wake made, moved or stopped by a change of view"
            $ conjoin (reverse checks)

  it "reads nothing before the month is drawn, then the days of its range in their order, four at a time" $ do
    let input = inputOf (serverOf startPages) 0 CalA
        (m0, e0) = step (Clock Nothing noon) (initial input)
    e0 `shouldBe` []
    let (m1, e1) = step (Ranged (rangeOf Month 0)) m0
    e1 `shouldBe` [Draw (rangeOf Month 0) []] <> [ReadDay (Ticket n) p d | (n, (p, d)) <- zip [0 ..] (take outAtOnce (pagesIn (rangeOf Month 0) input))]
    Map.size m1.out `shouldBe` outAtOnce

  it "keeps a failed read until the reader tries again, and then reads it once" $ do
    let input = inputOf (serverOf startPages) 0 CalA
        dayRange = rangeOf OneDay 2
        (m1, e1) = step (Ranged dayRange) (initial input)
        page = case [r | r@ReadDay {} <- e1] of
          [ReadDay _ p _] -> p
          other -> panic (show other)
        (m2, e2) = step (Answered (Ticket 0) (Left "unreachable") Nothing) m1
    e2 `shouldBe` []
    failedInRange m2 `shouldBe` [dayAt 2]
    step (Ranged (rangeOf Week 2)) m2 `shouldSatisfy` (notElem page . concatMap readOf . snd)
    snd (step Retry m2) `shouldBe` [ReadDay (Ticket 1) page (dayAt 2)]

  it "drops what was read when the reader changes, and keeps the reads out for the reader before in flight until they answer" $ do
    let input = inputOf (serverOf startPages) 0 CalB
        (m1, _) = step (Ranged (rangeOf Month 0)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Right [entryAt]) Nothing) m1
        days' = pagesIn (rangeOf Month 0) input
    m2.drawn `shouldSatisfy` (not . null)
    -- The reads of the 2nd and the 3rd are still out: dropped, but in
    -- flight, their pages not read again; the 1st is read at once.
    let (m3, e3) = step (Inputs input {reader = 1}) m2
    (m3.reads, Map.keys m3.out, Map.keys m3.dropped) `shouldBe` (mempty, [Ticket 3], [Ticket 1, Ticket 2])
    e3 `shouldSatisfy` elem (Draw (rangeOf Month 0) [])
    [r | r@ReadDay {} <- e3] `shouldBe` [ReadDay (Ticket 3) p d | (p, d) <- take 1 days']
    -- A dropped read answers: nothing of it is kept, and its page is read
    -- for the reader now.
    let (m4, e4) = step (Answered (Ticket 1) (Right [entryAt]) Nothing) m3
    (m4.reads, e4) `shouldBe` (mempty, [ReadDay (Ticket 4) p d | (p, d) <- take 1 (drop 1 days')])

  it "draws a page's kept entries only under the date they were read for, and reads a page moved to another date again" $ do
    let input = inputOf (serverOf startPages) 0 CalB
        (m1, e1) = step (Ranged (rangeOf Month 0)) (initial input)
        (moved, first') = case [r | r@ReadDay {} <- e1] of
          ReadDay _ p d : _ -> (p, d)
          other -> panic (show other)
        (m2, _) = step (Answered (Ticket 0) (Right [entryAt]) Nothing) m1
    map (\e -> e.date) m2.drawn `shouldBe` [first']
    -- The list read again gives the page another title, a date of the
    -- month still free, and so another version.
    let later = dayAt 20
        days'' = Map.insert later Listed {page = moved, version = versionOf 99} (Map.delete first' input.days)
        (m3, e3) = step (Inputs input {days = days''}) m2
    -- Nothing of the read for the old date is drawn under the new one, and
    -- the page is read for its new date.
    m3.drawn `shouldBe` []
    [r | r@(ReadDay _ p _) <- e3, p == moved] `shouldBe` [ReadDay (Ticket 3) moved later]

  it "takes a day's page only while its title names the date it was read for" $ do
    entriesOfDay (dayAt 2) (dateTitle (dayAt 2)) "{.day}\n- ! Birthday\n" `shouldSatisfy` isRight
    entriesOfDay (dayAt 2) (dateTitle (dayAt 3)) "{.day}\n- ! Birthday\n" `shouldBe` Left "The day's page has another title now."
    entriesOfDay (dayAt 2) "Notes" "{.day}\n- ! Birthday\n" `shouldBe` Left "The day's page has another title now."

  it "wakes when a task shown turns missed, draws it missed then, and drops a stopped wake's answer" $ do
    let input = inputOf (serverOf startPages) 0 CalA
        halfPast = LocalTime (dayAt 2) (TimeOfDay 13 30 0)
        call = either (panic . show) identity (entriesOf "{.day}\n- [ ] 14:00 Call the bank\n")
        (m1, _) = step (Ranged (rangeOf OneDay 2)) (fst (step (Clock Nothing halfPast) (initial input)))
        at = LocalTime (dayAt 2) (TimeOfDay 14 0 0)
        (m2, e2) = step (Answered (Ticket 0) (Right call) (Just halfPast)) m1
    e2 `shouldBe` [Draw (rangeOf OneDay 2) [Entry {date = dayAt 2, place = 0, time = At (TimeOfDay 14 0 0), label = "Call the bank", highlight = False, task = Just False, missed = False}], WakeAt (Ticket 1) at (30 * 60)]
    -- An answer for no wake out changes nothing.
    step (Woke (Ticket 0)) m2 `shouldBe` (m2, [])
    let (m3, e3) = step (Woke (Ticket 1)) m2
    e3 `shouldBe` [ReadClock (Ticket 1)]
    step (Clock (Just (Ticket 0)) at) m3 `shouldBe` (m3, [])
    let (m4, e4) = step (Clock (Just (Ticket 1)) at) m3
    e4 `shouldBe` [Draw (rangeOf OneDay 2) [Entry {date = dayAt 2, place = 0, time = At (TimeOfDay 14 0 0), label = "Call the bank", highlight = False, task = Just False, missed = True}]]
    m4.wake `shouldBe` Nothing

  it "ends a wake for a moment further than the longest pause early, and makes it again for the rest" $ do
    let input = inputOf (serverOf startPages) 0 CalA
        morning = LocalTime (dayAt 2) (TimeOfDay 8 0 0)
        evening = addLocalTime longestPause morning
        milk = either (panic . show) identity (entriesOf "{.day}\n- [ ] Buy milk\n")
        (m1, _) = step (Ranged (rangeOf OneDay 2)) (fst (step (Clock Nothing morning) (initial input)))
        midnight' = LocalTime (dayAt 3) midnight
        (m2, e2) = step (Answered (Ticket 0) (Right milk) (Just morning)) m1
    filter (\case WakeAt {} -> True; _ -> False) e2 `shouldBe` [WakeAt (Ticket 1) midnight' longestPause]
    let (m3, _) = step (Woke (Ticket 1)) m2
        (_, e4) = step (Clock (Just (Ticket 1)) evening) m3
    e4 `shouldBe` [WakeAt (Ticket 2) midnight' (diffLocalTime midnight' evening)]

  it "wakes for a plain task once a week shows it, and stops the wake back in the month" $ do
    let input = inputOf (serverOf startPages) 0 CalA
        halfPast = LocalTime (dayAt 2) (TimeOfDay 13 30 0)
        call = either (panic . show) identity (entriesOf "{.day}\n- [ ] 14:00 Call the bank\n")
        wakes = filter (\case WakeAt {} -> True; StopWake -> True; _ -> False)
        (m1, _) = step (Ranged (rangeOf Month 2)) (fst (step (Clock Nothing halfPast) (initial input)))
        ticket = case [t | (t, a) <- Map.toList m1.out, Just a.page == ((\l -> l.page) <$> Map.lookup (dayAt 2) input.days)] of
          [t] -> t
          other -> panic (show other)
        (m2, e2) = step (Answered ticket (Right call) (Just halfPast)) m1
    -- The month shows highlighted entries only: the task is not drawn,
    -- and wakes nothing.
    [e.label | Draw _ es <- e2, e <- es] `shouldBe` []
    (wakes e2, m2.wake) `shouldBe` ([], Nothing)
    -- The week shows it: in the step that takes the week, it is drawn
    -- from the read kept, and a wake is out for two.
    let (m3, e3) = step (Ranged (rangeOf Week 2)) m2
        two = LocalTime (dayAt 2) (TimeOfDay 14 0 0)
    [(r, map (\e -> e.label) es) | Draw r es <- e3, any (\e -> e.date == dayAt 2) es] `shouldBe` [(rangeOf Week 2, ["Call the bank"])]
    [(at, pause) | WakeAt _ at pause <- e3] `shouldBe` [(two, 30 * 60)]
    (\w -> w.at) <$> m3.wake `shouldBe` Just two
    -- Back in the month, the wake is stopped.
    let (m4, e4) = step (Ranged (rangeOf Month 2)) m3
    (wakes e4, m4.wake) `shouldBe` ([StopWake], Nothing)

  it "keeps no wake when no task shown can turn missed" $ do
    let input = inputOf (serverOf startPages) 0 CalA
        morning = LocalTime (dayAt 2) (TimeOfDay 8 0 0)
        (m1, _) = step (Ranged (rangeOf OneDay 2)) (fst (step (Clock Nothing morning) (initial input)))
        answered body = snd (step (Answered (Ticket 0) (entriesOf body) (Just morning)) m1)
        wakes = filter (\case WakeAt {} -> True; _ -> False)
    -- Done, without a box, already missed, or no entry at all.
    wakes (answered "{.day}\n- [x] 14:00 Paid\n- 15:00 Coffee\n") `shouldBe` []
    wakes (answered "{.day}\n- [ ] 07:00 Early\n") `shouldBe` []
    wakes (answered "Nothing here.\n") `shouldBe` []
    -- The check can fail: a task for the whole day turns missed at
    -- midnight.
    wakes (answered "{.day}\n- [ ] Buy milk\n") `shouldBe` [WakeAt (Ticket 1) (LocalTime (dayAt 3) midnight) longestPause]

----------------------------------------------------------------------
-- The model of the server

-- | 'Cal' is one of the server's two calendars.
data Cal = CalA | CalB
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The calendar's page.
calendarPage :: Cal -> PageId
calendarPage c = PageId ("calendar-" <> show c)

-- | 'ServerPage' is a page under a calendar, as the server holds it: its
-- title, its text (a place in 'texts'), and its version, a number that
-- every change of the page makes new.
data ServerPage = ServerPage
  { cal :: Cal
  , title :: Text
  , body :: Int
  , revision :: Int
  }
  deriving stock (Eq, Show)

-- | 'Server' is the pages under the calendars, by id, the ids in the order
-- the pages were made; and the number of the next version.
data Server = Server
  { pages :: Map PageId ServerPage
  , versions :: Int
  }
  deriving stock (Show)

serverOf :: [(PageId, ServerPage)] -> Server
serverOf ps = Server {pages = Map.fromList ps, versions = 1 + foldl' max 0 [p.revision | (_, p) <- ps]}

-- | The pages the server starts with: days of November and December under
-- both calendars, a template's date among them.
startPages :: [(PageId, ServerPage)]
startPages =
  [ (pageIdOf n, ServerPage {cal, title = dateTitle (dayAt offset), body = n `mod` length texts, revision = n})
  | (n, (cal, offset)) <- zip [0 ..] ([(CalA, o) | o <- [0, 2, 3, 5, 9, 10, 11, 16, 24, 31, 33]] <> [(CalB, o) | o <- [1, 2, 30]])
  ]

pageIdOf :: Int -> PageId
pageIdOf n = PageId (T.justifyRight 4 '0' (show n))

-- | The first day of the window the test's days are in.
day0 :: Day
day0 = fromGregorian 2026 11 1

dayAt :: Int -> Day
dayAt n = addDays (fromIntegral n) day0

dateTitle :: Day -> Text
dateTitle = toS . iso8601Show

-- | The texts a page may have: day's lists of several kinds, a page with
-- no day's list, and one too long to read. Their entries are computed
-- once.
texts :: [(Text, Either Text [DayEntry])]
texts = [(t, entriesOf t) | t <- sources]
  where
    sources =
      [ "{.day}\n- ! 09:00 Standup\n- [ ] 10:00-11:00 Review\n- [x] Pay\n- Lunch\n"
      , "{.day}\n- [ ] Call the bank\n- ! [ ] 23:30 Late call\n"
      , "{.day}\n- 07:15 Run\n- ! Birthday\n"
      , "Notes without a day's list.\n\n- 09:00 Not an entry\n"
      , "{.day}\n- [ ] ! 06:00 Early\n- [x] ! 18:00 Done\n- [ ] 21:00 Evening\n"
      , "# Long\n\n" <> T.replicate 9000 "word word\n"
      ]

-- | What a read of a page for a date under a reader answers, as the
-- surface makes it of the server's answer: the page's entries, or a
-- refusal for a page deleted, or under the first calendar for the second
-- reader, who may not view it; and none when the page's title names
-- another date now ('entriesOfDay').
answerOf :: Server -> Int -> PageId -> Day -> Either Text [DayEntry]
answerOf server who page day = case Map.lookup page server.pages of
  Nothing -> Left "not found"
  Just p
    | who == 1 && p.cal == CalA -> Left "not found"
    | otherwise -> maybe (Left "no text") (\(text, _) -> entriesOfDay day p.title text) (atMay texts p.body)

-- | The time a version holds, to count reads by: the machine compares
-- versions for equality only.
stampOf :: Version -> UTCTime
stampOf (Version t) = t

-- | The version of a page as the list gives it.
versionOf :: Int -> Version
versionOf n = Version (addUTCTime (fromIntegral n) (UTCTime day0 0))

-- | The machine's input as the list of the server's pages gives it to a
-- reader, for a calendar: for each date, the first page made under the
-- calendar titled with it. The second reader lists nothing of the first
-- calendar.
inputOf :: Server -> Int -> Cal -> Input
inputOf server who c =
  Input
    { reader = who
    , calendar = calendarPage c
    , days =
        if who == 1 && c == CalA
          then mempty
          else Map.fromListWith (\_ earlier -> earlier) [(d, Listed {page = pid, version = versionOf p.revision}) | (pid, p) <- Map.toAscList server.pages, p.cal == c, Just d <- [dayOfTitle p.title]]
    }

-- | The range the month shows in a view around a day of the window, as
-- FullCalendar makes it: six weeks from the Monday on or before the first
-- of the day's month, the week from its Monday (five days or seven), or
-- the day.
rangeOf :: View -> Int -> Range
rangeOf view offset = case view of
  Month -> let (y, m, _) = toGregorian anchor; s = monday (fromGregorian y m 1) in Range {view, start = s, end = addDays 42 s}
  WorkWeek -> Range {view, start = monday anchor, end = addDays 5 (monday anchor)}
  Week -> Range {view, start = monday anchor, end = addDays 7 (monday anchor)}
  OneDay -> Range {view, start = anchor, end = addDays 1 anchor}
  where
    anchor = dayAt offset
    monday d = addDays (negate (fromIntegral ((fromEnum (dayOfWeek d) + 6) `mod` 7))) d

-- | The pages of the days of a range, with their dates, in the order of
-- the days.
pagesIn :: Range -> Input -> [(PageId, Day)]
pagesIn range input = [(l.page, d) | (d, l) <- Map.toAscList input.days, inRange range d]

readOf :: Effect -> [PageId]
readOf = \case
  ReadDay _ p _ -> [p]
  _ -> []

noon :: LocalTime
noon = LocalTime (dayAt 5) (TimeOfDay 12 0 0)

entryAt :: DayEntry
entryAt = case texts of
  (_, Right (e : _)) : _ -> e
  _ -> panic "the first text has entries"

----------------------------------------------------------------------
-- The moves

-- | 'Move' is what happens next: the month shows a range; a read out
-- answers (the one at this place among those out), or fails; a page is
-- edited, made, renamed or deleted on the server; the list of pages is
-- read again; another reader signs in, or another calendar is shown; the
-- wall clock moves on, by minutes or by days; the reader tries the failed
-- reads again; the wake out ends, the clock moving to its moment, or a
-- wake stopped before answers late; or a clock read after a wake answers
-- (the one at this place among those out).
data Move
  = Show View Int
  | Answer Int Bool
  | Edit Int Int
  | Add Cal Int Int
  | Rename Int (Maybe Int)
  | Delete Int
  | Refresh
  | Reader Int
  | Calendar Cal
  | Tick Int
  | Again
  | Fire Bool
  | ClockReply Int
  deriving stock (Show)

genMove :: Gen Move
genMove =
  frequency
    [ (3, Show <$> elements [minBound .. maxBound] <*> choose (0, 60))
    , (12, Answer <$> choose (0, 7) <*> frequency [(6, pure True), (1, pure False)])
    , (2, Edit <$> choose (0, 30) <*> choose (0, length texts - 1))
    , (1, Add <$> elements [CalA, CalA, CalB] <*> choose (0, 60) <*> choose (0, length texts - 1))
    , (1, Rename <$> choose (0, 30) <*> frequency [(3, Just <$> choose (0, 60)), (1, pure Nothing)])
    , (1, Delete <$> choose (0, 30))
    , (3, pure Refresh)
    , (1, Reader <$> elements [0, 0, 1])
    , (1, Calendar <$> elements [CalA, CalA, CalB])
    , (2, Tick <$> frequency [(3, choose (1, 120)), (1, choose (600, 3 * 1440))])
    , (1, pure Again)
    , (5, Fire <$> frequency [(4, pure True), (1, pure False)])
    , (6, ClockReply <$> choose (0, 2))
    ]

-- | 'Sent' is a read out, on the test's side: under which reader and
-- calendar ('epoch'), of which page, at which version.
data Sent = Sent
  { sentEra :: Int
  , sentBy :: Int
  , page :: PageId
  , day :: Day
  , version :: Version
  }
  deriving stock (Show)

-- | What the test knows as the moves are played: the model; the server;
-- the reader and the calendar the input was last given; the wall clock;
-- the number of the reader and calendar ('epoch'), new at each change of
-- either; the reads out, and every read sent, by ticket; how many times each page was read at each
-- version under each epoch, and how many more reads "Try again" allowed;
-- the entries the month was last told; the wakes made, with their
-- moments, the one out (as the effects say), those that ended, and the
-- clock reads after a wake out, with how many were asked for each wake;
-- and counts for the coverage.
data Sim = Sim
  { model :: Model
  , server :: Server
  , signedIn :: Int
  , shown :: Cal
  , wall :: LocalTime
  , era :: Int
  , pending :: [(Ticket, Sent)]
  , sentLog :: Map Ticket Sent
  , readCounts :: Map (Int, PageId, UTCTime) Int
  , allowed :: Map (Int, PageId, UTCTime) Int
  , lastDraw :: [Entry]
  , staleEpoch :: Int
  , oldVersion :: Int
  , atBound :: Int
  , failedKept :: Int
  , tooLong :: Int
  , retried :: Int
  , rangeWithOut :: Int
  , epochWithOut :: Int
  , wakes :: Map Ticket LocalTime
  , live :: [Ticket]
  , ended :: Set Ticket
  , clockReads :: [Ticket]
  , readsAfterWake :: Map Ticket Int
  , wakesFired :: Int
  , missedByWake :: Int
  , wakesStopped :: Int
  , staleWakes :: Int
  , renamedRefused :: Int
  , blockedByDropped :: Int
  , viewChanges :: Int
  , wakeByView :: Int
  -- ^ The steps that changed the view, and those of them that made, moved
  -- or stopped the wake.
  }

-- | The test's start: the surface reads the clock as it starts.
start :: (Sim, [Property])
start =
  stepped
    Sim
      { model = initial (inputOf server0 0 CalA)
      , server = server0
      , signedIn = 0
      , shown = CalA
      , wall = LocalTime (dayAt 8) (TimeOfDay 9 0 0)
      , era = 0
      , pending = []
      , sentLog = mempty
      , readCounts = mempty
      , allowed = mempty
      , lastDraw = []
      , staleEpoch = 0
      , oldVersion = 0
      , atBound = 0
      , failedKept = 0
      , tooLong = 0
      , retried = 0
      , rangeWithOut = 0
      , epochWithOut = 0
      , wakes = mempty
      , live = []
      , ended = mempty
      , clockReads = []
      , readsAfterWake = mempty
      , wakesFired = 0
      , missedByWake = 0
      , wakesStopped = 0
      , staleWakes = 0
      , renamedRefused = 0
      , blockedByDropped = 0
      , viewChanges = 0
      , wakeByView = 0
      }
    []
    (Clock Nothing (LocalTime (dayAt 8) (TimeOfDay 9 0 0)))
  where
    server0 = serverOf startPages

-- | The input of the moment: the server's list as the reader reads it now.
given :: Sim -> Input
given sim = inputOf sim.server sim.signedIn sim.shown

-- | Step an event after the time read in place, as the surface does
-- before a change of its input or its range.
timed :: Sim -> [Property] -> Event -> (Sim, [Property])
timed sim checks event = let (s, cs) = stepped sim checks (Clock Nothing sim.wall) in stepped s cs event

-- | A page of the server, by its place among the pages.
pageAt :: Sim -> Int -> Maybe PageId
pageAt sim n = fst <$> atMay (Map.toAscList sim.server.pages) (n `mod` max 1 (Map.size sim.server.pages))

-- | Change a page on the server: its next version.
changed :: Sim -> PageId -> (ServerPage -> ServerPage) -> Sim
changed sim pid f =
  let s = sim.server
   in sim {server = s {pages = Map.adjust (\p -> (f p) {revision = s.versions}) pid s.pages, versions = s.versions + 1}}

play :: (Sim, [Property]) -> Move -> (Sim, [Property])
play (sim, checks) = \case
  Show view offset ->
    let r = rangeOf view offset
     in timed sim {rangeWithOut = sim.rangeWithOut + (if Just r /= sim.model.range && not (null sim.pending) then 1 else 0)} checks (Ranged r)
  Answer n ok -> case splitAt (n `mod` max 1 (length sim.pending)) sim.pending of
    (earlier, (ticket, sent) : later) ->
      let answer = if ok then answerOf sim.server sent.sentBy sent.page sent.day else Left "unreachable"
          listed = [l.version | l <- Map.elems sim.model.input.days, l.page == sent.page]
          counted =
            sim
              { pending = earlier <> later
              , staleEpoch = sim.staleEpoch + (if sent.sentEra /= sim.era then 1 else 0)
              , oldVersion = sim.oldVersion + (if sent.sentEra == sim.era && listed /= [sent.version] then 1 else 0)
              }
       in stepped counted checks (Answered ticket answer (Just sim.wall))
    _ -> (sim, checks)
  Edit n t -> (maybe sim (\pid -> changed sim pid (\p -> p {body = t})) (pageAt sim n), checks)
  Add c offset t ->
    let s = sim.server
        pid = pageIdOf (1000 + Map.size s.pages + s.versions)
     in (sim {server = s {pages = Map.insert pid ServerPage {cal = c, title = dateTitle (dayAt offset), body = t, revision = s.versions} s.pages, versions = s.versions + 1}}, checks)
  Rename n target -> (maybe sim (\pid -> changed sim pid (\p -> p {title = maybe "Notes" (dateTitle . dayAt) target})) (pageAt sim n), checks)
  Delete n -> (maybe sim (\pid -> sim {server = (sim.server) {pages = Map.delete pid sim.server.pages}}) (pageAt sim n), checks)
  Refresh -> timed sim checks (Inputs (given sim))
  Reader r -> told sim {signedIn = r} checks
  Calendar c -> told sim {shown = c} checks
  -- The wall clock moves; the machine hears of it only at its next read.
  Tick minutes -> (sim {wall = addLocalTime (fromIntegral minutes * 60) sim.wall}, checks)
  -- The wake out ends at its moment, once; or a wake stopped before, or
  -- ended already, answers late.
  Fire True -> case sim.live of
    [t] | Set.notMember t sim.ended, Just at <- Map.lookup t sim.wakes -> stepped sim {wall = max sim.wall at, ended = Set.insert t sim.ended} checks (Woke t)
    _ -> (sim, checks)
  Fire False -> case [t | t <- Map.keys sim.wakes, t `notElem` sim.live] of
    old@(_ : _) -> stepped sim checks (Woke (fromMaybe (Ticket 0) (lastMay old)))
    [] -> (sim, checks)
  ClockReply n -> case splitAt (n `mod` max 1 (length sim.clockReads)) sim.clockReads of
    (earlier, t : later) -> stepped sim {clockReads = earlier <> later} checks (Clock (Just t) sim.wall)
    _ -> (sim, checks)
  Again ->
    let failed = [(sim.era, l.page, stampOf l.version) | d <- failedInRange sim.model, Just l <- [Map.lookup d sim.model.input.days]]
     in stepped sim {allowed = foldl' (\m k -> Map.insertWith (+) k 1 m) sim.allowed failed, retried = sim.retried + length failed} checks Retry
  where
    -- A new reader or calendar, with the list of the pages as it reads
    -- them: a new epoch when either changed.
    told s cs =
      let epochChanged = s.signedIn /= sim.signedIn || s.shown /= sim.shown
          s' = if epochChanged then s {era = s.era + 1, epochWithOut = s.epochWithOut + (if null s.pending then 0 else 1)} else s
       in timed s' cs (Inputs (given s'))

-- | Step the machine with an event, carry out its effects on the test's
-- side, and check them.
stepped :: Sim -> [Property] -> Event -> (Sim, [Property])
stepped sim checks event =
  let prior = sim.model
      (model, effects) = step event prior
      -- The wake whose clock read is taken is over before the effects.
      over = case event of
        Clock (Just t) _ | Just t == ((\w -> w.ticket) <$> prior.wake) -> filter (/= t)
        _ -> identity
      sim' = foldl' (carry model) sim {model, live = over sim.live} effects
      reads' = [ReadDay t p d | ReadDay t p d <- effects]
      changedReads = [(p, r) | (p, r) <- Map.toList model.reads, Map.lookup p prior.reads /= Just r]
      epochChanged = model.input.reader /= prior.input.reader || model.input.calendar /= prior.input.calendar
      when' = "after " <> show event
      newChecks =
        [ counterexample ("at most " <> show outAtOnce <> " reads out, never two of one page, " <> when') $
            let pages = map (\a -> a.page) (Map.elems model.out) in Map.size model.out <= outAtOnce && length pages == Set.size (Set.fromList pages)
        , counterexample ("at most " <> show outAtOnce <> " reads in flight, of every reader and calendar, never two of one page, the model's out and dropped, " <> when') $
            let pages = map (\(_, sent) -> sent.page) sim'.pending
             in (length sim'.pending <= outAtOnce && length pages == Set.size (Set.fromList pages))
                  .&&. (Set.fromList (map fst sim'.pending) === (Map.keysSet model.out <> Map.keysSet model.dropped))
        , counterexample ("each read of a listed day in the range shown, not read at its version, out under its ticket, " <> when') $
            conjoin
              [ case [(d, l) | (d, l) <- Map.toList model.input.days, l.page == p] of
                  [(d, l)] ->
                    counterexample (show (d, l, model.range)) $
                      asked == d
                        && maybe False (`inRange` d) model.range
                        && ((\r -> r.version) <$> Map.lookup p model.reads) /= Just l.version
                        && Map.lookup t model.out == Just Asked {page = p, version = l.version, date = d}
                  other -> counterexample (show other) False
              | ReadDay t p asked <- reads'
              ]
        , counterexample ("each entry drawn under the date its page was read for, " <> when') $
            conjoin
              [ counterexample (show e) (e.date `elem` [r.date | l <- Map.elems model.input.days, l.page `elem` pagesOn e.date model, Just r <- [Map.lookup l.page model.reads]])
              | Draw _ es <- effects
              , e <- es
              ]
        , counterexample ("a page read once at a version under one reader and calendar, and once more for each try again or answer dropped, " <> when') $
            conjoin [counterexample (show k) (n <= 1 + Map.findWithDefault 0 k sim'.allowed) | (k, n) <- Map.toList sim'.readCounts]
        , counterexample ("a read kept only from its own answer, under the reader and calendar of now, at its version, " <> when') $
            conjoin
              [ case event of
                  Answered t answer _
                    | Just sent <- Map.lookup t sim.sentLog ->
                        (sent.sentEra, sent.page, sent.version, answer) === (sim'.era, p, r.version, r.entries)
                  _ -> counterexample (show (p, r)) False
              | (p, r) <- changedReads
              ]
        , counterexample ("nothing kept in the step that changes the reader or the calendar, " <> when') $
            not epochChanged || (null model.reads && all (`elem` [t | ReadDay t _ _ <- reads']) (Map.keys model.out))
        , counterexample ("the month told the entries, with the range shown, when they or the range change, and only then, " <> when') $
            ([(r, d) | Draw r d <- effects], sim'.lastDraw)
              === ([(r, model.drawn) | Just r <- [model.range], (model.drawn, model.range) /= (prior.drawn, prior.drawnFor)], model.drawn)
        , counterexample ("no entry drawn outside the range shown, nor one its view does not show, " <> when') $
            conjoin [counterexample (show (r, e)) (inRange r e.date && viewShows r.view e) | Draw r es <- effects, e <- es]
        , counterexample ("each entry drawn missed as of the time last read, " <> when') $
            conjoin [counterexample (show e) (e.missed === maybe False (\now -> missed e.date now (dayEntryOf e)) model.present) | Draw _ es <- effects, e <- es]
        , counterexample ("at most one wake out, the one the model keeps, " <> when') $
            (length sim'.live <= 1) .&&. (sim'.live === maybeToList ((\w -> w.ticket) <$> model.wake))
        , counterexample ("the wake out for the earliest moment a task shown turns missed, " <> when') $
            ((\w -> w.at) <$> model.wake) === nextTurn model
        , counterexample ("each wake made with the pause from the time last read to its moment, or the longest pause, " <> when') $
            conjoin [Just pause === (min longestPause . diffLocalTime at <$> model.present) | WakeAt _ at pause <- effects]
        , counterexample ("a wake's answer, or the clock read after it, under a ticket not the wake out's changes nothing, " <> when') $
            case event of
              Woke t | Just t /= ((\w -> w.ticket) <$> prior.wake) -> (model, effects) === (prior, [])
              Clock (Just t) _ | Just t /= ((\w -> w.ticket) <$> prior.wake) -> (model, effects) === (prior, [])
              _ -> property True
        , counterexample ("the clock read after a wake only for the wake out, once, " <> when') $
            conjoin [(event, (\w -> w.ticket) <$> prior.wake) === (Woke t, Just t) | ReadClock t <- effects]
              .&&. all (<= 1) sim'.readsAfterWake
        ]
      -- Whether the step changed the view.
      viewChanged = case (event, prior.range) of
        (Ranged r, Just shownBefore) -> r.view /= shownBefore.view
        _ -> False
      -- An answer dropped for a version the list no longer gives lets the
      -- page be read once more at that version, should the list give it
      -- again.
      dropped =
        [ (sent.sentEra, sent.page, stampOf sent.version)
        | Answered t _ _ <- [event]
        , Map.member t prior.out
        , Just sent <- [Map.lookup t sim.sentLog]
        , [l.version | l <- Map.elems prior.input.days, l.page == sent.page] /= [sent.version]
        ]
   in ( sim'
          { allowed = foldl' (\m k -> Map.insertWith (+) k 1 m) sim'.allowed dropped
          , atBound = sim'.atBound + (if Map.size model.out == outAtOnce then 1 else 0)
          , failedKept = sim'.failedKept + length [() | (_, Read {entries = Left _}) <- changedReads]
          , tooLong = sim'.tooLong + length [() | (_, Read {entries = Left e}) <- changedReads, "too long" `T.isInfixOf` e]
          , wakesFired = sim'.wakesFired + (case event of Clock (Just t) _ | Just t == ((\w -> w.ticket) <$> prior.wake) -> 1; _ -> 0)
          , missedByWake = sim'.missedByWake + (case event of Clock (Just _) _ | or [e.missed && not (e `elem` prior.drawn) | Draw _ es <- effects, e <- es] -> 1; _ -> 0)
          , staleWakes = sim'.staleWakes + (case event of Woke t | Just t /= ((\w -> w.ticket) <$> prior.wake) -> 1; _ -> 0)
          , renamedRefused = sim'.renamedRefused + length [() | (_, Read {entries = Left e}) <- changedReads, "another title" `T.isInfixOf` e]
          , viewChanges = sim'.viewChanges + (if viewChanged then 1 else 0)
          , wakeByView = sim'.wakeByView + (if viewChanged && ((\w -> w.at) <$> model.wake) /= ((\w -> w.at) <$> prior.wake) then 1 else 0)
          , blockedByDropped =
              sim'.blockedByDropped
                + length [() | Just range <- [model.range], (d, l) <- Map.toList model.input.days, inRange range d, l.page `elem` Map.elems model.dropped, Map.notMember l.page model.reads]
          }
      , newChecks <> checks
      )

-- | Carry out an effect on the test's side: a read sent under the reader
-- and calendar of the moment, at the version the model asked it at, or
-- the entries told to the month.
carry :: Model -> Sim -> Effect -> Sim
carry model sim = \case
  ReadDay t p d ->
    let version = maybe (Version (UTCTime day0 0)) (\a -> a.version) (Map.lookup t model.out)
        sent = Sent {sentEra = sim.era, sentBy = sim.signedIn, page = p, day = d, version}
     in sim
          { pending = sim.pending <> [(t, sent)]
          , sentLog = Map.insert t sent sim.sentLog
          , readCounts = Map.insertWith (+) (sim.era, p, stampOf version) 1 sim.readCounts
          }
  Draw _ entries -> sim {lastDraw = entries}
  WakeAt t at _ -> sim {wakes = Map.insert t at sim.wakes, live = sim.live <> [t]}
  StopWake -> sim {live = [], wakesStopped = sim.wakesStopped + 1}
  ReadClock t -> sim {clockReads = sim.clockReads <> [t], readsAfterWake = Map.insertWith (+) t 1 sim.readsAfterWake}

-- | When the events stop: the list is read again, the reader tries the
-- failed reads again, and every read out answers, until none is out. Then
-- each day that had failed in the range is read exactly once more, and
-- every day in the range holds what the server holds now.
drain :: (Sim, [Property]) -> (Sim, [Property])
drain played =
  let refreshed = play played Refresh
      retriedNow = Set.fromList [l.page | d <- failedInRange (fst refreshed).model, Just l <- [Map.lookup d (fst refreshed).model.input.days]]
      countsBefore = (fst refreshed).readCounts
      (sim, checks) = answerAll (play refreshed Again)
      readsAfter p = sum [n | ((e, q, _), n) <- Map.toList sim.readCounts, e == sim.era, q == p] - sum [n | ((e, q, _), n) <- Map.toList countsBefore, e == sim.era, q == p]
      input = sim.model.input
      inRangeDays = [(d, l) | Just r <- [sim.model.range], (d, l) <- Map.toAscList input.days, inRange r d]
      expected = Map.fromList [(l.page, Read {version = l.version, date = d, entries = answerOf sim.server sim.signedIn l.page d}) | (d, l) <- inRangeDays]
      expectedDrawn =
        [ Entry {date = d, place, time = e.time, label = e.label, highlight = e.highlight, task = e.task, missed = maybe False (\now -> missed d now e) sim.model.present}
        | (d, l) <- inRangeDays
        , Right es <- [answerOf sim.server sim.signedIn l.page d]
        , (place, e) <- zip [0 ..] es
        , Just r <- [sim.model.range]
        , r.view /= Month || e.highlight
        ]
      final =
        [ counterexample "each failed day in the range read exactly once more after trying again" $
            conjoin [counterexample (show p) (readsAfter p === 1) | p <- toList retriedNow]
        , counterexample "every day in the range holds what the server holds now" $
            Map.restrictKeys sim.model.reads (Map.keysSet expected) === expected
        , counterexample "the month draws the entries the range shows, and no other, with the tasks missed now" $
            sim.lastDraw === expectedDrawn
        ]
   in (sim, final <> checks)
  where
    answerAll (s, cs)
      | null s.pending = (s, cs)
      | otherwise = answerAll (play (s, cs) (Answer 0 True))

-- | Whether a view shows an entry, as the test knows it: the month the
-- highlighted ones, the weeks and the day every one.
viewShows :: View -> Entry -> Bool
viewShows view e = view /= Month || e.highlight

-- | An entry drawn, as the day's entry it was made from, for 'missed'.
dayEntryOf :: Entry -> DayEntry
dayEntryOf e = DayEntry {place = 0, task = e.task, highlight = e.highlight, time = e.time, label = e.label}

-- | The earliest moment after the time last read at which a task the
-- range shows turns missed (in the month, a highlighted one), by 'missed'
-- itself: of the tasks' deadlines, the first at which a task is missed and
-- is not now.
nextTurn :: Model -> Maybe LocalTime
nextTurn model = do
  now <- model.present
  range <- model.range
  minimumMay
    [ c
    | (d, l) <- Map.toAscList model.input.days
    , inRange range d
    , Just Read {date = readFor, entries = Right es} <- [Map.lookup l.page model.reads]
    , readFor == d
    , e <- es
    , range.view /= Month || e.highlight
    , Just c <- [deadline d e]
    , c > now
    , missed d c e
    , not (missed d now e)
    ]

-- | The pages the input lists for a date.
pagesOn :: Day -> Model -> [PageId]
pagesOn d model = [l.page | Just l <- [Map.lookup d model.input.days]]
