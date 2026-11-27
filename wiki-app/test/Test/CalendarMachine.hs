-- | The rules of the calendar's reads of its days' pages
-- ("Wiki.App.Plugin.Calendar.Machine"), over generated orders of the
-- ranges the month shows, answers of the reads (in any order, failed or
-- not), and changes on the server and in the input, against a model of the
-- server: two calendars with pages under them, each page with a text and a
-- version that every change of the page makes new; a second reader who may
-- not view the first calendar; and a list of the pages the input gives,
-- which follows the server only when it is read again.
--
-- At every step: at most 'outAtOnce' reads out, never two of one page;
-- each read of a day in the range shown, listed, and not read at its
-- version; a page read once at a version under one reader and calendar,
-- and once more after each "Try again" that found its read failed, and
-- after each answer dropped for a version the list no longer gave; a read
-- kept only from the answer to its own ticket, under the reader and the
-- calendar of now, at the version it was asked for; nothing kept in the
-- step that changes the reader or the calendar; and the month told the
-- entries each time they change. Once the events stop, the list is read
-- again and the reader tries again: each failed day in the range is read
-- exactly once more, and every day in the range holds what the server
-- holds now, drawn with the tasks missed at the present time.
module Test.CalendarMachine (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, LocalTime (..), TimeOfDay (..), UTCTime (..), addDays, addUTCTime, dayOfWeek, fromGregorian, toGregorian)
import Data.Time.Format.ISO8601 (iso8601Show)
import Protolude hiding (Read)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
import Wiki.App.Plugin.Calendar.Machine
import Wiki.Core.Id (PageId (..))
import Wiki.Core.Markdown.Day (DayEntry (..), dayOfTitle, missed)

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
            . cover 20 (any (\e -> e.missed) sim.lastDraw) "a missed task drawn"
            $ conjoin (reverse checks)

  it "reads nothing before the month is drawn, then the days of its range in their order, four at a time" $ do
    let input = inputOf (serverOf startPages) 0 CalA Nothing
        (m0, e0) = step (Inputs input {present = Just noon}) (initial input)
    e0 `shouldBe` []
    let (m1, e1) = step (Ranged (rangeOf Month 0)) m0
    e1 `shouldBe` [ReadDay (Ticket n) p | (n, p) <- zip [0 ..] (take outAtOnce (pagesIn (rangeOf Month 0) input))]
    Map.size m1.out `shouldBe` outAtOnce

  it "keeps a failed read until the reader tries again, and then reads it once" $ do
    let input = inputOf (serverOf startPages) 0 CalA Nothing
        dayRange = rangeOf OneDay 2
        (m1, e1) = step (Ranged dayRange) (initial input)
        page = case e1 of
          [ReadDay _ p] -> p
          other -> panic (show other)
        (m2, e2) = step (Answered (Ticket 0) (Left "unreachable")) m1
    e2 `shouldBe` []
    failedInRange m2 `shouldBe` [dayAt 2]
    step (Ranged (rangeOf Week 2)) m2 `shouldSatisfy` (notElem page . concatMap readOf . snd)
    snd (step Retry m2) `shouldBe` [ReadDay (Ticket 1) page]

  it "drops what was read and what is out when the reader changes, and an answer for the reader before" $ do
    let input = inputOf (serverOf startPages) 0 CalB Nothing
        (m1, _) = step (Ranged (rangeOf Month 0)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Right [entryAt])) m1
    m2.drawn `shouldSatisfy` (not . null)
    let (m3, e3) = step (Inputs input {reader = 1}) m2
    (m3.reads, Map.keys m3.out) `shouldBe` (mempty, [Ticket 3, Ticket 4, Ticket 5])
    e3 `shouldSatisfy` elem (Draw [])
    snd (step (Answered (Ticket 1) (Right [entryAt])) m3) `shouldBe` []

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
      , "{.day}\n- [ ] 06:00 Early\n- [x] ! 18:00 Done\n- [ ] 21:00 Evening\n"
      , "# Long\n\n" <> T.replicate 9000 "word word\n"
      ]

-- | What the server answers a read of a page under a reader: the page's
-- entries, or a refusal for a page deleted, or under the first calendar
-- for the second reader, who may not view it.
answerOf :: Server -> Int -> PageId -> Either Text [DayEntry]
answerOf server who page = case Map.lookup page server.pages of
  Nothing -> Left "not found"
  Just p
    | who == 1 && p.cal == CalA -> Left "not found"
    | otherwise -> maybe (Left "no text") snd (atMay texts p.body)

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
inputOf :: Server -> Int -> Cal -> Maybe LocalTime -> Input
inputOf server who c present =
  Input
    { reader = who
    , calendar = calendarPage c
    , days =
        if who == 1 && c == CalA
          then mempty
          else Map.fromListWith (\_ earlier -> earlier) [(d, Listed {page = pid, version = versionOf p.revision}) | (pid, p) <- Map.toAscList server.pages, p.cal == c, Just d <- [dayOfTitle p.title]]
    , present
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

-- | The pages of the days of a range, in the order of the days.
pagesIn :: Range -> Input -> [PageId]
pagesIn range input = [l.page | (d, l) <- Map.toAscList input.days, inRange range d]

readOf :: Effect -> [PageId]
readOf = \case
  ReadDay _ p -> [p]
  Draw _ -> []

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
-- clock moves; or the reader tries the failed reads again.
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
  | Tick Int Int
  | Again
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
    , (1, Tick <$> choose (0, 60) <*> choose (0, 23))
    , (1, pure Again)
    ]

-- | 'Sent' is a read out, on the test's side: under which reader and
-- calendar ('epoch'), of which page, at which version.
data Sent = Sent
  { sentEra :: Int
  , sentBy :: Int
  , page :: PageId
  , version :: Version
  }
  deriving stock (Show)

-- | What the test knows as the moves are played: the model; the server;
-- the reader, the calendar and the present time the input was last given;
-- the number of the reader and calendar ('epoch'), new at each change of
-- either; the reads out, and every read sent, by ticket; how many times each page was read at each
-- version under each epoch, and how many more reads "Try again" allowed;
-- the entries the month was last told; and counts for the coverage.
data Sim = Sim
  { model :: Model
  , server :: Server
  , signedIn :: Int
  , shown :: Cal
  , clock :: Maybe LocalTime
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
  }

start :: (Sim, [Property])
start =
  ( Sim
      { model = initial (inputOf server0 0 CalA Nothing)
      , server = server0
      , signedIn = 0
      , shown = CalA
      , clock = Nothing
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
      }
  , []
  )
  where
    server0 = serverOf startPages

-- | The input of the moment: the server's list as the reader reads it now.
given :: Sim -> Input
given sim = inputOf sim.server sim.signedIn sim.shown sim.clock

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
     in stepped sim {rangeWithOut = sim.rangeWithOut + (if Just r /= sim.model.range && not (null sim.pending) then 1 else 0)} checks (Ranged r)
  Answer n ok -> case splitAt (n `mod` max 1 (length sim.pending)) sim.pending of
    (earlier, (ticket, sent) : later) ->
      let answer = if ok then answerOf sim.server sent.sentBy sent.page else Left "unreachable"
          listed = [l.version | l <- Map.elems sim.model.input.days, l.page == sent.page]
          counted =
            sim
              { pending = earlier <> later
              , staleEpoch = sim.staleEpoch + (if sent.sentEra /= sim.era then 1 else 0)
              , oldVersion = sim.oldVersion + (if sent.sentEra == sim.era && listed /= [sent.version] then 1 else 0)
              }
       in stepped counted checks (Answered ticket answer)
    _ -> (sim, checks)
  Edit n t -> (maybe sim (\pid -> changed sim pid (\p -> p {body = t})) (pageAt sim n), checks)
  Add c offset t ->
    let s = sim.server
        pid = pageIdOf (1000 + Map.size s.pages + s.versions)
     in (sim {server = s {pages = Map.insert pid ServerPage {cal = c, title = dateTitle (dayAt offset), body = t, revision = s.versions} s.pages, versions = s.versions + 1}}, checks)
  Rename n target -> (maybe sim (\pid -> changed sim pid (\p -> p {title = maybe "Notes" (dateTitle . dayAt) target})) (pageAt sim n), checks)
  Delete n -> (maybe sim (\pid -> sim {server = (sim.server) {pages = Map.delete pid sim.server.pages}}) (pageAt sim n), checks)
  Refresh -> stepped sim checks (Inputs (given sim))
  Reader r -> told sim {signedIn = r} checks
  Calendar c -> told sim {shown = c} checks
  Tick offset hour -> stepped sim {clock = Just (LocalTime (dayAt offset) (TimeOfDay hour 30 0))} checks (Inputs (given sim {clock = Just (LocalTime (dayAt offset) (TimeOfDay hour 30 0))}))
  Again ->
    let failed = [(sim.era, l.page, stampOf l.version) | d <- failedInRange sim.model, Just l <- [Map.lookup d sim.model.input.days]]
     in stepped sim {allowed = foldl' (\m k -> Map.insertWith (+) k 1 m) sim.allowed failed, retried = sim.retried + length failed} checks Retry
  where
    -- A new reader or calendar, with the list of the pages as it reads
    -- them: a new epoch when either changed.
    told s cs =
      let epochChanged = s.signedIn /= sim.signedIn || s.shown /= sim.shown
          s' = if epochChanged then s {era = s.era + 1, epochWithOut = s.epochWithOut + (if null s.pending then 0 else 1)} else s
       in stepped s' cs (Inputs (given s'))

-- | Step the machine with an event, carry out its effects on the test's
-- side, and check them.
stepped :: Sim -> [Property] -> Event -> (Sim, [Property])
stepped sim checks event =
  let prior = sim.model
      (model, effects) = step event prior
      sim' = foldl' (carry model) sim {model} effects
      reads' = [ReadDay t p | ReadDay t p <- effects]
      changedReads = [(p, r) | (p, r) <- Map.toList model.reads, Map.lookup p prior.reads /= Just r]
      epochChanged = model.input.reader /= prior.input.reader || model.input.calendar /= prior.input.calendar
      when' = "after " <> show event
      newChecks =
        [ counterexample ("at most " <> show outAtOnce <> " reads out, never two of one page, " <> when') $
            let pages = map (\a -> a.page) (Map.elems model.out) in Map.size model.out <= outAtOnce && length pages == Set.size (Set.fromList pages)
        , counterexample ("each read of a listed day in the range shown, not read at its version, out under its ticket, " <> when') $
            conjoin
              [ case [(d, l) | (d, l) <- Map.toList model.input.days, l.page == p] of
                  [(d, l)] ->
                    counterexample (show (d, l, model.range)) $
                      maybe False (`inRange` d) model.range
                        && ((\r -> r.version) <$> Map.lookup p model.reads) /= Just l.version
                        && Map.lookup t model.out == Just Asked {page = p, version = l.version}
                  other -> counterexample (show other) False
              | ReadDay t p <- reads'
              ]
        , counterexample ("a page read once at a version under one reader and calendar, and once more for each try again or answer dropped, " <> when') $
            conjoin [counterexample (show k) (n <= 1 + Map.findWithDefault 0 k sim'.allowed) | (k, n) <- Map.toList sim'.readCounts]
        , counterexample ("a read kept only from its own answer, under the reader and calendar of now, at its version, " <> when') $
            conjoin
              [ case event of
                  Answered t answer
                    | Just sent <- Map.lookup t sim.sentLog ->
                        (sent.sentEra, sent.page, sent.version, answer) === (sim'.era, p, r.version, r.entries)
                  _ -> counterexample (show (p, r)) False
              | (p, r) <- changedReads
              ]
        , counterexample ("nothing kept in the step that changes the reader or the calendar, " <> when') $
            not epochChanged || (null model.reads && all (`elem` [t | ReadDay t _ <- reads']) (Map.keys model.out))
        , counterexample ("the month told the entries when they change, and only then, " <> when') $
            ([d | Draw d <- effects], sim'.lastDraw) === ([model.drawn | model.drawn /= prior.drawn], model.drawn)
        ]
      -- An answer dropped for a version the list no longer gives lets the
      -- page be read once more at that version, should the list give it
      -- again.
      dropped =
        [ (sent.sentEra, sent.page, stampOf sent.version)
        | Answered t _ <- [event]
        , Map.member t prior.out
        , Just sent <- [Map.lookup t sim.sentLog]
        , [l.version | l <- Map.elems prior.input.days, l.page == sent.page] /= [sent.version]
        ]
   in ( sim'
          { allowed = foldl' (\m k -> Map.insertWith (+) k 1 m) sim'.allowed dropped
          , atBound = sim'.atBound + (if Map.size model.out == outAtOnce then 1 else 0)
          , failedKept = sim'.failedKept + length [() | (_, Read {entries = Left _}) <- changedReads]
          , tooLong = sim'.tooLong + length [() | (_, Read {entries = Left e}) <- changedReads, "too long" `T.isInfixOf` e]
          }
      , newChecks <> checks
      )

-- | Carry out an effect on the test's side: a read sent under the reader
-- and calendar of the moment, at the version the model asked it at, or
-- the entries told to the month.
carry :: Model -> Sim -> Effect -> Sim
carry model sim = \case
  ReadDay t p ->
    let version = maybe (Version (UTCTime day0 0)) (\a -> a.version) (Map.lookup t model.out)
        sent = Sent {sentEra = sim.era, sentBy = sim.signedIn, page = p, version}
     in sim
          { pending = sim.pending <> [(t, sent)]
          , sentLog = Map.insert t sent sim.sentLog
          , readCounts = Map.insertWith (+) (sim.era, p, stampOf version) 1 sim.readCounts
          }
  Draw entries -> sim {lastDraw = entries}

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
      expected = Map.fromList [(l.page, Read {version = l.version, entries = answerOf sim.server sim.signedIn l.page}) | (_, l) <- inRangeDays]
      expectedDrawn =
        [ Entry {date = d, time = e.time, label = e.label, highlight = e.highlight, task = e.task, missed = maybe False (\now -> missed d now e) input.present}
        | (d, l) <- inRangeDays
        , Right es <- [answerOf sim.server sim.signedIn l.page]
        , e <- es
        ]
      final =
        [ counterexample "each failed day in the range read exactly once more after trying again" $
            conjoin [counterexample (show p) (readsAfter p === 1) | p <- toList retriedNow]
        , counterexample "every day in the range holds what the server holds now" $
            Map.restrictKeys sim.model.reads (Map.keysSet expected) === expected
        , counterexample "the month draws the entries of the days in the range, with the tasks missed now" $
            filter (\e -> maybe False (`inRange` e.date) sim.model.range) sim.lastDraw === expectedDrawn
        ]
   in (sim, final <> checks)
  where
    answerAll (s, cs)
      | null s.pending = (s, cs)
      | otherwise = answerAll (play (s, cs) (Answer 0 True))
