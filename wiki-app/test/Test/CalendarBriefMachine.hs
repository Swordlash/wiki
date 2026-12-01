-- | The start page's "Today" as a machine
-- ("Wiki.App.Plugin.Calendar.Brief.Machine"), over generated orders of
-- answers, edits made elsewhere, changes of reader and of subscriptions,
-- failures, the passing of time and the reader's ticks, against a model
-- of the server: the calendars subscribed to, each gone, no calendar,
-- locked or listed with its days' pages at their versions, editable by the
-- reader or not. A write of ticks is answered as the host answers it: the
-- page saved, changed since its base (with the page, or without), or not
-- saved. The rules hold after every step, and once every ask is answered,
-- what "Today" shows is what the server holds.
module Test.CalendarBriefMachine (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, LocalTime (..), TimeOfDay (..), UTCTime (..), addDays, addLocalTime, fromGregorian, midnight)
import Protolude hiding (Read)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
import Wiki.App.Plugin.Calendar.Brief.Machine
import Wiki.App.Plugin.Calendar.Machine (Ticket (..), Version (..), Wake (..), outAtOnce)
import Wiki.Core.Id (PageId (..), SpaceId (..))
import Wiki.Core.Markdown.Day (DayEntry (..), EntryTime (..), missed)

-- | A calendar as the server keeps it: gone, no longer a calendar, locked
-- in this browser, or listed with whether the reader may edit its days and
-- its days' pages (a page's version, and its entries).
data Kept = KeptGone | KeptPlain | KeptLocked | KeptDays Bool (Map Day (Int, [DayEntry]))
  deriving stock (Eq, Show)

-- | The day of the runs: 27 November 2026. The clock starts at 08:00.
day0 :: Day
day0 = fromGregorian 2026 11 27

calendarIds :: [PageId]
calendarIds = [PageId ("cal-" <> show i) | i <- [1 .. 3 :: Int]]

-- | The calendar at a place among 'calendarIds'.
calendarAt :: Int -> PageId
calendarAt i = PageId ("cal-" <> show (i + 1))

pageOf :: PageId -> Day -> PageId
pageOf (PageId c) d = PageId (c <> "/" <> show d)

nameOf :: PageId -> Text
nameOf (PageId c) = "Calendar " <> c

genEntries :: Gen [DayEntry]
genEntries = do
  n <- chooseInt (0, 4)
  for [0 .. n - 1] $ \place -> do
    task <- elements [Nothing, Just False, Just True]
    highlight <- arbitrary
    time <- frequency [(2, pure AllDay), (3, At <$> hour), (1, (\h -> Span h (h {todHour = min 23 (todHour h + 1)})) <$> hour)]
    pure DayEntry {place, task, highlight, time, label = "e" <> show place}
  where
    hour = (\h -> TimeOfDay h 0 0) <$> chooseInt (0, 22)

genKept :: Gen Kept
genKept =
  frequency
    [ (1, pure KeptGone)
    , (1, pure KeptPlain)
    , (1, pure KeptLocked)
    , (8, KeptDays <$> frequency [(4, pure True), (1, pure False)] <*> (Map.fromList <$> listOf ((,) <$> (flip addDays day0 . negate <$> chooseInteger (0, 20)) <*> ((1,) <$> genEntries))))
    ]

-- | One thing that happens.
data Move
  = -- | The ask at this place among those out is answered from the server
    -- as it is now, or fails.
    Answer Int Bool
  | -- | A day's page of a calendar is saved elsewhere, with new entries.
    Edit Int Integer [DayEntry]
  | -- | A day's page is deleted elsewhere.
    Delete Int Integer
  | -- | The time moves on by so many minutes; the wake out, if its moment
    -- has come, answers.
    Later Int
  | -- | The reader asks to try again.
    TryAgain
  | -- | Another reader signs in.
    NewReader
  | -- | The subscriptions change: the calendars at these places, in order.
    Subscribe [Int]
  | -- | The start page settles.
    Settle
  | -- | The ask at this place among those out is handled by the server,
    -- and its answer lost: a write of ticks is saved, and fails.
    Lose Int
  | -- | The reader clicks the box of the task shown at this place, among
    -- the tasks shown today and still to do, whether it is a control or
    -- not: the machine takes only what it may.
    Click Int
  deriving stock (Eq, Show)

genMove :: Gen Move
genMove =
  frequency
    [ (12, Answer <$> chooseInt (0, 3) <*> frequency [(6, pure True), (1, pure False)])
    , (2, Edit <$> chooseInt (0, 2) <*> chooseInteger (0, 15) <*> genEntries)
    , (1, Delete <$> chooseInt (0, 2) <*> chooseInteger (0, 15))
    , (2, Later <$> frequency [(3, chooseInt (1, 120)), (1, chooseInt (600, 1500))])
    , (1, pure TryAgain)
    , (1, pure NewReader)
    , (1, Subscribe <$> sublistOf [0, 1, 2])
    , (1, pure Settle)
    , (6, Click <$> chooseInt (0, 3))
    , (1, Lose <$> chooseInt (0, 3))
    ]

-- | A run: the machine, the server, the time, the asks out (each effect
-- in order), and what went wrong.
data World = World
  { model :: Model PageId
  , server :: Map PageId Kept
  , now :: LocalTime
  , asks :: [Effect PageId]
  , faults :: [Text]
  , saves :: Int
  -- ^ The version the next save, elsewhere or of ticks, gives its page.
  , stepper :: Event PageId -> Model PageId -> (Model PageId, [Effect PageId])
  -- ^ The machine's step: 'step', or a fault put in it to show a rule
  -- able to fail.
  , written :: Int
  -- ^ How many writes of ticks the server saved.
  , failedWrites :: Int
  -- ^ How many writes of ticks were answered with a failure.
  , changedAway :: Int
  -- ^ How many writes were answered that the page changed, without it.
  , waitedBehind :: Int
  -- ^ How many ticks waited behind a write out.
  , retried :: Map PageId Ticket
  -- ^ The days whose failed reads "Try again" put back, each with the
  -- first ticket a list asked after it can have: they are read only once
  -- such a list answered.
  , retriedWhileListing :: Bool
  -- ^ Whether "Try again" came while a list was out.
  }

start :: Map PageId Kept -> World
start server =
  let input = Input {reader = 0, settled = False, calendars = [(c, Just (SpaceId "s")) | c <- calendarIds]}
      w = World {model = initial input, server, now = LocalTime day0 (TimeOfDay 8 0 0), asks = [], faults = [], saves = 2, stepper = step, written = 0, failedWrites = 0, changedAway = 0, waitedBehind = 0, retried = mempty, retriedWhileListing = False}
   in stepWith (Clock Nothing w.now) w

-- | The machine stepped, its effects kept or done, and its rules checked.
stepWith :: Event PageId -> World -> World
stepWith e w =
  let previous = w.model
      (m, effects) = w.stepper e previous
      asksNow = [x | x <- w.asks <> effects, isAsk x]
      stopped = StopWake `elem` effects
      asks' = if stopped then [x | x <- asksNow, not (isWake x)] <> [x | x@(WakeAt {}) <- effects] else asksNow
      retried' = case e of
        Retry -> Map.union w.retried (Map.fromSet (const previous.next) (Map.keysSet (Map.filter (isLeft . (\r -> r.entries)) previous.reads)))
        Lists t _ -> Map.filter (> t) w.retried
        Inputs i _ | i.reader /= previous.input.reader -> mempty
        _ -> w.retried
      w' = w {model = m, asks = asks', retried = retried', retriedWhileListing = w.retriedWhileListing || (e == Retry && isJust previous.listing)}
      held = [p | ReadDay _ p _ <- effects, Map.member p retried']
      counted = case e of
        Wrote _ (NotSaved _) _ -> w' {failedWrites = w'.failedWrites + 1}
        Wrote _ (ChangedTo Nothing) _ -> w' {changedAway = w'.changedAway + 1}
        Tick {} | isJust previous.writing, m.waiting /= previous.waiting -> w' {waitedBehind = w'.waitedBehind + 1}
        _ -> w'
   in counted {faults = w.faults <> rules w.server e previous m effects <> ["a day put back by Try again read before a list asked after it answered" | not (null held)]}
  where
    isAsk = \case
      StopWake -> False
      _ -> True
    isWake = \case
      WakeAt {} -> True
      _ -> False

-- | The rules after a step.
rules :: Map PageId Kept -> Event PageId -> Model PageId -> Model PageId -> [Effect PageId] -> [Text]
rules server e previous m effects =
  ["more than " <> show outAtOnce <> " asks in flight" | inFlightOf m > outAtOnce]
    <> ["two reads of one page in flight" | let ps = map (\a -> a.page) (Map.elems m.out) <> Map.elems m.dropped, length ps /= Set.size (Set.fromList ps)]
    <> ["an ask before the start page settled or the time was read" | any isRequest effects, not m.input.settled || isNothing m.present]
    <> ["a list while one is out" | any isList effects, isJust previous.listing, not (answersList e)]
    <> [ "what another reader read kept"
       | Inputs i _ <- [e]
       , i.reader /= previous.input.reader
       , not (Map.null m.lists && Map.null m.reads && Map.null m.out)
       ]
    -- The ticks.
    <> ["a write sent while one is out" | any isWrite effects, isJust previous.writing, not (answersWrite e)]
    <> [ "a write of ticks on a calendar the reader may not edit"
       | SetTasks _ page _ _ _ <- effects
       , Just (KeptDays False _) <- [Map.lookup (calendarOfPage page) server]
       ]
    <> [ "a write on another base than the text its ticks were made on"
       | SetTasks _ page _ base _ <- effects
       , baseOf page m /= Just base
       ]
    <> [ "a write's answer moved a listing made since"
       | Wrote t _ _ <- [e]
       , Just writing' <- [previous.writing]
       , writing'.ticket == t
       , let listedOf x = head [l.version | Right c <- Map.elems x.lists, l <- Map.elems c.days, l.page == writing'.page]
       , Just before' <- [listedOf previous]
       , before' /= Version writing'.base
       , listedOf m /= Just before'
       ]
    <> [ "ticks waiting on a base the page's text read no longer has"
       | (page, waiting') <- Map.toList m.waiting
       , baseOf page m /= Just waiting'.base
       ]
    <> [ "a write and a read of one page out together"
       | Just writing' <- [m.writing]
       , writing'.page `elem` (map (\a -> a.page) (Map.elems m.out) <> Map.elems m.dropped)
       ]
    <> [ "a page changed and nothing read or listed after"
       | Wrote t (ChangedTo changed) _ <- [e]
       , Just writing' <- [previous.writing]
       , writing'.ticket == t
       , writing'.wanted
       , writing'.page `elem` [l.page | Right c <- Map.elems m.lists, l <- Map.elems c.days]
       , case changed of
           Nothing -> not (m.relist || isJust m.listing)
           Just got -> baseOf writing'.page m /= Just got.base
       ]
    -- A write that failed may have been saved: its page is read again.
    <> [ "a page not read again after a write of it failed"
       | Wrote t (NotSaved _) _ <- [e]
       , Just writing' <- [previous.writing]
       , writing'.ticket == t
       , writing'.wanted
       , not (Set.member writing'.page m.reread || writing'.page `elem` map (\a -> a.page) (Map.elems m.out))
       ]
    <> [ "a tick kept after another reader signed in"
       | Inputs i _ <- [e]
       , i.reader /= previous.input.reader
       , not (Map.null m.waiting) || any (\x -> x.wanted) m.writing
       ]
    <> ["more than one wake asked in a step" | length [() | WakeAt {} <- effects] > 1]
    -- Today's pages first: no day before is read while one of today's is
    -- out or not read at its version, or while a list is out or wanted,
    -- which may bring today's (at midnight, the new day's).
    <> [ "a day before today read while one of today's is out or owed"
       | Just t <- [localDay <$> m.present]
       , any (\d -> d < t) [d | ReadDay _ _ d <- effects]
       , isJust m.listing
           || m.relist
           || any (\a -> a.date == t) (Map.elems m.out)
           || any (\c -> maybe False (\l -> ((\r -> r.version) <$> Map.lookup l.page m.reads) /= Just l.version) (Map.lookup t c.days)) [c | (p, _) <- m.input.calendars, Just (Right c) <- [Map.lookup p m.lists]]
       ]
    -- A new day, from whatever brought the time, lists the calendars again.
    <> [ "a new day and no list asked or waiting"
       | Just before' <- [previous.present]
       , Just now <- [m.present]
       , localDay now /= localDay before'
       , not (any isList effects || isJust m.listing || m.relist)
       ]
    -- "Try again" reads a failed day again only from the list it asks.
    <> [ "a failed day read again before the list after Try again"
       | Retry <- [e]
       , let failed = Map.keysSet (Map.filter (isLeft . (\r -> r.entries)) previous.reads)
       , any (`Set.member` failed) [p | ReadDay _ p _ <- effects]
       ]
    -- A list's answer is taken for the calendars it asked for only.
    <> [ "a calendar not asked for marked by a list's answer"
       | Lists t _ <- [e]
       , Just (t', asked, True) <- [previous.listing]
       , t == t'
       , p <- Map.keys m.lists
       , p `notElem` asked
       , Map.lookup p m.lists /= Map.lookup p previous.lists
       ]
    -- "Nothing for today" is said only of what is known.
    <> [ "today said known with a calendar not listed or today's page not read"
       | (shown m).todayKnown == AllKnown
       , not (all (\(p, _) -> Map.member p m.lists) m.input.calendars)
           || isJust m.listing
           || any (\c -> maybe False (\l -> ((\r -> r.version) <$> Map.lookup l.page m.reads) /= Just l.version) (Map.lookup (localDay (fromMaybe (LocalTime day0 midnight) m.present)) c.days)) [c | Right c <- Map.elems m.lists]
       ]
    <> [ "the wake is not at the earlier of midnight and the next deadline shown"
       | Just now <- [m.present]
       , m.input.settled
       , not (null m.input.calendars)
       , let midnightNext = LocalTime (addDays 1 (localDay now)) midnight
             tasks = [l | l <- (shown m).today, Just False == l.entry.task]
             deadlines = [d | l <- tasks, Just d <- [deadlineOf l.date l.entry], d > now]
             wantedWake = minimum (midnightNext : deadlines)
       , ((\x -> x.at) <$> m.wake) /= Just wantedWake
       ]
  where
    isRequest = \case
      List {} -> True
      ReadDay {} -> True
      _ -> False
    isList = \case
      List {} -> True
      _ -> False
    isWrite = \case
      SetTasks {} -> True
      _ -> False
    -- The answer to the write out, after which another may go.
    answersWrite = \case
      Wrote t _ _ -> ((\x -> x.ticket) <$> previous.writing) == Just t
      _ -> False
    -- The answer to the list out, after which another may go.
    answersList = \case
      Lists t _ -> ((\(x, _, _) -> x) <$> previous.listing) == Just t
      _ -> False

inFlightOf :: Model r -> Int
inFlightOf m = maybe 0 (const 1) m.listing + Map.size m.out + Map.size m.dropped + maybe 0 (const 1) m.writing

-- | The base of the text of a day's page the machine has read.
baseOf :: PageId -> Model r -> Maybe UTCTime
baseOf page m = Map.lookup page m.reads >>= rightToMaybe . (\r -> r.entries) <&> (\got -> got.base)

-- | The calendar of a day's page ('pageOf').
calendarOfPage :: PageId -> PageId
calendarOfPage (PageId p) = PageId (T.takeWhile (/= '/') p)

-- | A day's entries as a read gives them: each task with its index among
-- the page's tasks, in order.
indexed :: [DayEntry] -> [(DayEntry, Maybe Int)]
indexed es = snd (mapAccumL (\n e -> if isJust e.task then (n + 1, (e, Just n)) else (n, (e, Nothing))) 0 es)

-- | The page's read as the server holds it.
dayRead :: (Int, [DayEntry]) -> DayRead
dayRead (v, es) = DayRead {base = versionTime v, entries = indexed es}

deadlineOf :: Day -> DayEntry -> Maybe LocalTime
deadlineOf d e = case e.task of
  Just False -> Just $ case e.time of
    At t -> LocalTime d t
    Span _ t -> LocalTime d t
    AllDay -> LocalTime (addDays 1 d) midnight
  _ -> Nothing

-- | The answer to a list, from the server as it is now.
listAnswer :: Map PageId Kept -> [(PageId, Maybe SpaceId)] -> Map PageId (Either Unlisted (Text, PageId, Bool, [Under PageId]))
listAnswer server wanted =
  Map.fromList
    [ ( c
      , case Map.findWithDefault KeptGone c server of
          KeptGone -> Left Gone
          KeptPlain -> Left (NotCalendar (nameOf c))
          KeptLocked -> Left (Locked "locked")
          KeptDays editable ds -> Right (nameOf c, c, editable, [Under {page = pageOf c d, title = show d, template = False, version = Version (versionTime v), ref = pageOf c d} | (d, (v, _)) <- Map.toList ds])
      )
    | (c, _) <- wanted
    ]

versionTime :: Int -> UTCTime
versionTime v = UTCTime day0 (fromIntegral v)

-- | One move of a run.
play :: World -> Move -> World
play w = \case
  -- The ask at the place among the lists and reads out: a wake answers
  -- with the time only ('Later').
  Answer i ok -> case drop i [(j, x) | (j, x) <- zip [0 :: Int ..] w.asks, not (isWakeAsk x)] of
    [] -> w
    (j, x) : _ ->
      let rest = take j w.asks <> drop (j + 1) w.asks
          w1 = w {asks = rest}
       in case x of
            List t wanted
              | ok -> stepWith (Lists t (listAnswer w.server wanted)) w1
              | otherwise -> stepWith (Lists t (Map.fromList [(c, Left (Failed "down")) | (c, _) <- wanted])) w1
            ReadDay t page d ->
              -- The page as the server holds it now: deleted since the list,
              -- it is not found.
              let found = [dayRead kept | (c, KeptDays _ ds) <- Map.toList w.server, Just kept <- [Map.lookup d ds], pageOf c d == page]
               in stepWith (Answered t (if ok then maybe (Left "gone") Right (head found) else Left "down") (Just w.now)) w1
            -- The host's write: the page read again and compared with the
            -- base, then saved; a page saved since is told with its text,
            -- or, on every other save's version, without it (a conflict
            -- of the save itself).
            SetTasks t page d base ticks ->
              let c = calendarOfPage page
                  answer = case Map.lookup c w.server of
                    _ | not ok -> (NotSaved "down", w1)
                    Just (KeptDays editable ds) -> case Map.lookup d ds of
                      Just kept@(v, es)
                        | pageOf c d /= page -> (ChangedTo Nothing, w1)
                        | versionTime v /= base -> (if even v then ChangedTo Nothing else ChangedTo (Just (dayRead kept)), w1)
                        | not editable -> (NotSaved "You may not edit this page.", w1)
                        | otherwise ->
                            let es' = [(e {task = maybe e.task (\k -> head [want | (at, want) <- reverse ticks, at == k] <|> e.task) n} :: DayEntry) | (e, n) <- indexed es]
                                saved = (w1.saves, es')
                             in (Saved (dayRead saved), w1 {server = Map.insert c (KeptDays editable (Map.insert d saved ds)) w1.server, saves = w1.saves + 1, written = w1.written + 1})
                      Nothing -> (ChangedTo Nothing, w1)
                    _ -> (ChangedTo Nothing, w1)
               in stepWith (Wrote t (fst answer) (Just w.now)) (snd answer)
            WakeAt t at _
              | at <= w.now -> stepWith (Clock (Just t) w.now) (stepWith' (Woke t) w1)
              | otherwise -> w
            ReadClock t -> stepWith (Clock (Just t) w.now) w1
            StopWake -> w1
  -- The server handles the ask, and its answer is lost: a write of ticks
  -- is saved all the same.
  Lose i -> case drop i [(j, x) | (j, x) <- zip [0 :: Int ..] w.asks, not (isWakeAsk x)] of
    (j, SetTasks t _ _ _ _) : _ ->
      let handled = play w (Answer i True)
          -- The write's own answer, taken out, and a failure in its place.
          back = handled {model = w.model, asks = take j w.asks <> drop (j + 1) w.asks, faults = w.faults}
       in if handled.written > w.written
            then stepWith (Wrote t (NotSaved "The answer was lost.") (Just w.now)) back {server = handled.server, saves = handled.saves, written = handled.written}
            else play w (Answer i False)
    _ -> play w (Answer i False)
  -- Every save gives the page a version no page had: a page deleted and
  -- made again is not at its old version.
  Edit c back es -> (withDays c (Map.insert (addDays (negate back) (localDay w.now)) (w.saves, es))) {saves = w.saves + 1}
  Delete c back -> withDays c (Map.delete (addDays (negate back) (localDay w.now)))
  Later minutes ->
    let w1 = w {now = addLocalTime (fromIntegral minutes * 60) w.now}
     in case [t | WakeAt t at _ <- w1.asks, at <= w1.now] of
          t : _ -> stepWith (Clock (Just t) w1.now) (stepWith' (Woke t) w1 {asks = [x | x <- w1.asks, not (isWakeOf t x)]})
          [] -> w1
  TryAgain -> stepWith Retry w
  NewReader -> stepWith (Inputs w.model.input {reader = w.model.input.reader + 1} (Just w.now)) w
  Subscribe places -> stepWith (Inputs w.model.input {calendars = [(calendarAt i, Just (SpaceId "s")) | i <- ordNub places]} (Just w.now)) w
  Settle -> stepWith (Inputs w.model.input {settled = True} (Just w.now)) w
  -- The box shown, set to the other state than it shows.
  Click k -> case drop k [l | l <- tasksShown (shown w.model), isJust l.index] of
    l : _ -> stepWith (Tick l.dayPage l.base (fromMaybe 0 l.index) (not (fromMaybe (l.entry.task == Just True) l.pending))) w
    [] -> w
  where
    withDays c f = case Map.lookup (calendarAt c) w.server of
      Just (KeptDays editable ds) -> w {server = Map.insert (calendarAt c) (KeptDays editable (f ds)) w.server}
      _ -> w
    isWakeOf t = \case
      WakeAt t' _ _ -> t' == t
      _ -> False
    isWakeAsk = \case
      WakeAt {} -> True
      _ -> False

-- | A step whose effect is a read of the clock, answered at once.
stepWith' :: Event PageId -> World -> World
stepWith' e w = let w1 = stepWith e w in w1 {asks = [x | x <- w1.asks, not (isClock x)]}
  where
    isClock = \case
      ReadClock _ -> True
      _ -> False

-- | Every ask answered, without failures, and the failures tried again,
-- until nothing is out; the wake left for its time.
drain :: World -> World
drain w0 = go (100 :: Int) (play w0 TryAgain)
  where
    go 0 w = w {faults = w.faults <> ["never quiet"]}
    go n w
      | any (not . isWake) w.asks = go (n - 1) (play w (Answer 0 True))
      | otherwise = w
    isWake = \case
      WakeAt {} -> True
      _ -> False

-- | What "Today" should show, from the server alone, at the time of the
-- run: today's entries as (calendar, label, missed), whole-day ones first,
-- then by start; the earlier days' highlighted tasks not done; the
-- calendars without a page today; and those not listed.
expected :: World -> ([(Text, Text, Maybe Bool, Bool)], [(Day, [(Text, Text)])], [Text], [(PageId, Unlisted)])
expected w =
  let now = fromMaybe w.now w.model.present
      t = localDay now
      subs = map fst w.model.input.calendars
      listed = [(c, ds) | c <- subs, Just (KeptDays _ ds) <- [Map.lookup c w.server]]
      onDay d = [(nameOf c, e) | (c, ds) <- listed, Just (_, es) <- [Map.lookup d ds], e <- es]
      key e = case e.time of
        AllDay -> Nothing
        At s -> Just s
        Span s _ -> Just s
      today' = [(n, e.label, e.task, missed t now e) | (n, e) <- sortOn (key . snd) (onDay t)]
      earlier' = [(d, xs) | back <- reverse [1 .. daysBack], let d = addDays (negate back) t, let xs = [(n, e.label) | (n, e) <- sortOn (key . snd) (onDay d), e.highlight, e.task == Just False], not (null xs)]
      noPage' = [nameOf c | (c, ds) <- listed, not (Map.member t ds)]
      unlisted' =
        [ (c, u)
        | c <- subs
        , Just u <- [case Map.findWithDefault KeptGone c w.server of KeptGone -> Just Gone; KeptPlain -> Just (NotCalendar (nameOf c)); KeptLocked -> Just (Locked "locked"); KeptDays _ _ -> Nothing]
        ]
   in (today', earlier', noPage', unlisted')

-- | What the machine shows, in the same terms.
actual :: Model PageId -> ([(Text, Text, Maybe Bool, Bool)], [(Day, [(Text, Text)])], [Text], [(PageId, Unlisted)])
actual m =
  let s = shown m
   in ([(l.calendar, l.entry.label, l.entry.task, l.missedNow) | l <- s.today], [(d, [(l.calendar, l.entry.label) | l <- ls]) | (d, ls) <- s.earlier], map fst s.noPage, s.unlisted)

runOf :: Map PageId Kept -> [Move] -> World
runOf server moves = foldl' play (start server) (Settle : moves)

-- | The lines of tasks shown, today's then those still to do.
tasksShown :: Shown r -> [Line r]
tasksShown s = s.today <> concatMap snd s.earlier

spec :: Spec
spec = describe "Wiki.App.Plugin.Calendar.Brief.Machine" $ do
  modifyMaxSuccess (const 2000) . prop "keeps its rules over any order of answers, edits, readers and time, and shows what the server holds once quiet" $
    forAll (Map.fromList . zip calendarIds <$> vectorOf 3 genKept) $ \server ->
      forAll (scale (* 3) (listOf genMove)) $ \moves ->
        let w = runOf server moves
            quietWorld = drain w
            counted = moves
         in checkCoverage
              . cover 50 (any (\case Answer _ False -> True; _ -> False) counted) "a failure"
              . cover 40 (NewReader `elem` counted) "another reader"
              . cover 50 (any (\case Edit {} -> True; _ -> False) counted) "an edit elsewhere"
              . cover 30 (any (\case Later n -> n > 900; _ -> False) counted) "past midnight"
              . cover 50 (inFlightOf w.model > 0) "asks still out at the end"
              . cover 40 (not (null (shown quietWorld.model).earlier)) "something still to do"
              . cover 10 (not (null (shown quietWorld.model).today)) "something for today"
              . cover 20 (w.written > 0) "a tick saved"
              . cover 5 (w.written > 1) "two ticks saved"
              . cover 5 (any (\case Click _ -> True; _ -> False) counted && NewReader `elem` counted) "a tick and another reader"
              . cover 3 (w.failedWrites > 0) "a write that failed"
              . cover 1 (w.changedAway > 0) "a write answered that its page changed, without it"
              . cover 5 (w.waitedBehind > 0) "a tick waiting behind a write"
              . cover 1 (any (\(_, said) -> said == "The page changed; tick again.") (Map.toList quietWorld.model.notes) || "The page changed; tick again." `elem` Map.elems w.model.notes) "ticks dropped for a changed page"
              . cover 5 w.retriedWhileListing "Try again while a list is out"
              $ counterexample (toS (unlines w.faults))
              $ (w.faults === [])
                .&&. counterexample "shown once quiet" (actual quietWorld.model === expected quietWorld)
                .&&. (quietWorld.faults === [])

  it "asks nothing before the start page has settled" $ do
    let w = foldl' play (start (Map.fromList [(c, KeptDays True (Map.singleton day0 (1, []))) | c <- calendarIds])) []
    w.asks `shouldSatisfy` all (\case List {} -> False; ReadDay {} -> False; _ -> True)

  it "lists once, then reads today's pages, and the days before newest first, four at a time, once today's are read" $ do
    let days c = KeptDays True (Map.fromList [(addDays (negate b) day0, (1, [])) | b <- [0 .. 3], c /= PageId "cal-3" || b == 0])
        w = play (start (Map.fromList [(c, days c) | c <- calendarIds])) Settle
        reads' x = [(page, d) | ReadDay _ page d <- x.asks]
        back b c = (pageOf (PageId c) (addDays (negate b) day0), addDays (negate b) day0)
    [() | List {} <- w.asks] `shouldBe` [()]
    let listed = play w (Answer 0 True)
    reads' listed `shouldBe` [(pageOf c day0, day0) | c <- calendarIds]
    -- One of today's still out: no day before is read.
    let twoRead = play (play listed (Answer 0 True)) (Answer 0 True)
    reads' twoRead `shouldBe` [(pageOf (PageId "cal-3") day0, day0)]
    reads' (play twoRead (Answer 0 True)) `shouldBe` [back 1 "cal-1", back 1 "cal-2", back 2 "cal-1", back 2 "cal-2"]

  it "keeps a failed read until the reader tries again, and then reads it once" $ do
    let w0 = play (play (start (Map.fromList [(PageId "cal-1", KeptDays True (Map.singleton day0 (1, [])))])) Settle) (Answer 0 True)
        failed = play w0 (Answer 0 False)
    [() | ReadDay {} <- failed.asks] `shouldBe` []
    (shown failed.model).unread `shouldBe` 1
    -- "Try again" lists the calendars first, and reads the day from the
    -- new list.
    let tried = play failed TryAgain
    [() | ReadDay {} <- tried.asks] `shouldBe` []
    length [() | List {} <- tried.asks] `shouldBe` 1
    let listed = play tried (Answer 0 True)
    length [() | ReadDay {} <- listed.asks] `shouldBe` 1

  describe "writes ticks" $ do
    -- Two calendars with two tasks and one, today, each page at version 1:
    -- the first editable, the second not.
    let task place named = DayEntry {place, task = Just False, highlight = False, time = AllDay, label = named}
        server = Map.fromList [(PageId "cal-1", KeptDays True (Map.singleton day0 (1, [task 0 "a", task 1 "b"]))), (PageId "cal-2", KeptDays False (Map.singleton day0 (1, [task 0 "c"])))]
        -- Listed and both pages read.
        readAll w0 = foldl' play w0 [Settle, Answer 0 True, Answer 0 True, Answer 0 True]
        page1 = pageOf (PageId "cal-1") day0
        writes w = [(page, ticks) | SetTasks _ page _ _ ticks <- w.asks]
    it "sends one write at a time; two clicks on its page meanwhile go together after it, on the version it saved" $ do
      let w1 = play (readAll (start server)) (Click 0)
      writes w1 `shouldBe` [(page1, [(0, True)])]
      let w2 = foldl' play w1 [Click 1, Click 1, Click 1]
      writes w2 `shouldBe` [(page1, [(0, True)])]
      let w3 = play w2 (Answer 0 True)
      -- The three clicks, in the order made.
      writes w3 `shouldBe` [(page1, [(1, True), (1, False), (1, True)])]
      [base | SetTasks _ _ _ base _ <- w3.asks] `shouldBe` [versionTime 2]
      let w4 = play w3 (Answer 0 True)
      [l.entry.task | l <- (shown w4.model).today] `shouldBe` [Just True, Just True, Just False]
      w4.faults `shouldBe` []
    it "says to tick again when the page changed and the host could not read it, ticks waiting or not" $ do
      -- Version 2 of the page, saved elsewhere: the host answers that it
      -- changed, without it.
      let w1 = foldl' play (readAll (start server)) [Click 0, Edit 0 0 [task 0 "a", task 1 "b"], Answer 0 True]
      Map.toList w1.model.notes `shouldBe` [(page1, "The page changed; tick again.")]
      w1.faults `shouldBe` []
    it "keeps the entries read when the read after a failed write fails too" $ do
      let w1 = foldl' play (readAll (start server)) [Click 0, Answer 0 False]
      [() | ReadDay {} <- w1.asks] `shouldBe` [()]
      let w2 = play w1 (Answer 0 False)
      [l.entry.label | l <- (shown w2.model).today] `shouldBe` ["a", "b", "c"]
      Map.toList w2.model.notes `shouldBe` [(page1, "down")]
      w2.faults `shouldBe` []
    it "keeps a listing of another version that answered while the write was out" $ do
      -- A save elsewhere (version 2), listed; another (version 3); then the
      -- write's answer, with the page as it is now.
      let w1 = foldl' play (readAll (start server)) [Click 0, Edit 0 0 [task 0 "a", task 1 "b"], TryAgain, Answer 1 True, Edit 0 0 [task 0 "a", task 1 "b"], Answer 0 True]
      [l.version | Right c <- Map.elems w1.model.lists, l <- Map.elems c.days, l.page == page1] `shouldBe` [Version (versionTime 2)]
      w1.faults `shouldBe` []
    it "takes no click on a calendar the reader may not edit" $ do
      let w = play (readAll (start server)) (Click 2)
      writes w `shouldBe` []
    it "drops the ticks waiting for a page saved elsewhere, with a note, and reads its text from the answer" $ do
      let w1 = foldl' play (readAll (start server)) [Click 0, Edit 0 0 [task 0 "a", task 1 "b"], Edit 0 0 [task 0 "a", task 1 "b"], Click 1, Answer 0 True]
      writes w1 `shouldBe` []
      Map.toList w1.model.notes `shouldBe` [(page1, "The page changed; tick again.")]
      [() | ReadDay {} <- w1.asks] `shouldBe` []
      baseOf page1 w1.model `shouldBe` Just (versionTime 3)
      w1.faults `shouldBe` []
    it "drops the ticks waiting, and the answer of the write out, when another reader signs in" $ do
      let w1 = foldl' play (readAll (start server)) [Click 0, Click 1, NewReader]
      w1.model.waiting `shouldBe` mempty
      ((\x -> x.wanted) <$> w1.model.writing) `shouldBe` Just False
      let w2 = play w1 (Answer 0 True)
      writes w2 `shouldBe` []
      w2.faults `shouldBe` []

  describe "is shown able to fail, rule by rule" $ do
    let task place named = DayEntry {place, task = Just False, highlight = False, time = AllDay, label = named}
        server = Map.fromList [(PageId "cal-1", KeptDays True (Map.singleton day0 (1, [task 0 "a", task 1 "b"]))), (PageId "cal-2", KeptDays False (Map.singleton day0 (1, [task 0 "c"])))]
        readAll w0 = foldl' play w0 [Settle, Answer 0 True, Answer 0 True, Answer 0 True]
        fails faulty moves rule = do
          let w = foldl' play (readAll (start server) {stepper = faulty}) moves
          w.faults `shouldSatisfy` any (T.isInfixOf rule)
          -- And the same run with the real step keeps every rule.
          (foldl' play (readAll (start server)) moves).faults `shouldBe` []
    it "a write only with edit rights: a tick taken on a calendar the reader may not edit" $
      fails
        (\e m -> case e of Tick {} -> step e m {lists = Map.map (fmap (\c -> c {mayEdit = True})) m.lists}; _ -> step e m)
        [Click 2]
        "may not edit"
    it "no tick survives a change of base: the ticks waiting kept when the write answers that the page changed" $
      fails
        (\e m -> case e of Wrote {} -> first (\m' -> m' {waiting = m.waiting}) (step e m); _ -> step e m)
        [Click 0, Edit 0 0 [task 0 "a", task 1 "b"], Edit 0 0 [task 0 "a", task 1 "b"], Click 1, Answer 0 True]
        "a base the page's text read no longer has"
    it "a failed write's page read again: a write that failed, its page neither marked nor read" $
      fails
        ( \e m -> case (e, m.writing) of
            (Wrote _ (NotSaved _) _, Just w) ->
              let (m', effects) = step e m
               in (m' {reread = Set.delete w.page m'.reread, out = Map.filter (\a -> a.page /= w.page) m'.out}, [x | x <- effects, case x of ReadDay {} -> False; _ -> True])
            _ -> step e m
        )
        [Click 0, Lose 0]
        "not read again after a write of it failed"
