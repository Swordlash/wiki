-- | The start page's "Today" ("Wiki.App.Plugin.Calendar.Brief") as a
-- machine: a pure 'step' over 'Event's, which the section runs and whose
-- 'Effect's it carries out. Nothing of Halogen is imported here, so the
-- rules are tested over any order of events and answers
-- ("Test.CalendarBriefMachine"). The machine is polymorphic in @ref@, the
-- host's reference of a page ("Wiki.App.Plugin"'s @PageRef@), which it
-- only keeps and hands back.
--
-- "Today" shows, for the calendars the reader subscribed to, the entries
-- of today's page of each, and the highlighted tasks missed on the
-- 'daysBack' days before today ("Wiki.Core.Markdown.Day"). It lists the
-- calendars' pages, reads the days' pages, keeps what they gave, and says
-- what is shown ('shown').
--
-- The rules:
--
-- * Nothing is asked before the start page has settled and the time has
--   been read ('Input''s @settled@, 'Clock'): the page the server renders
--   asks nothing, and the program asks nothing before it has taken over
--   that page.
-- * The calendars are listed in one ask ('List'), with at most one list
--   out. A list wanted while one is out (the subscriptions changed, the
--   day changed, "Try again") is asked when that one answers.
-- * The days' pages are read after the lists: today's page of every
--   calendar first, in the order of the subscriptions, then the days before
--   today, newest first, none of them while one of today's is out or not
--   read yet. Only days that have a page are read. At most
--   'outAtOnce' asks are out, the list among them, and never two reads of
--   one page.
-- * A read is matched to its answer by its 'Ticket', and kept by page with
--   the version it was asked for. It is kept only while the page is still
--   listed under that date at that version. A page listed at another
--   version is read again.
-- * A failure, of a read or of the list, is kept until the reader asks to
--   try again ('Retry'). A calendar that is gone, no longer a calendar, or
--   locked is no failure: it is said, and not listed again until the next
--   list.
-- * A change of reader empties the lists and the reads in the step that
--   takes it. The asks out are still in flight: they count among the
--   'outAtOnce', a page of theirs is not read again until they answer, and
--   their answers are dropped ('dropped', 'stale').
-- * The present time is the last one read. There is one wake out, at the
--   earlier of the next moment a task of today shown turns missed and the
--   next midnight. At midnight "today" moves on, and the calendars are
--   listed again (a page for the new day may have been made since).
module Wiki.App.Plugin.Calendar.Brief.Machine
  ( -- * The model
    Model (..)
  , Input (..)
  , Calendar (..)
  , Listed (..)
  , Under (..)
  , Unlisted (..)
  , Read (..)
  , Asked (..)
  , initial
  , daysBack
  , today

    -- * The step
  , Event (..)
  , Effect (..)
  , step

    -- * What is shown
  , Shown (..)
  , Known (..)
  , Line (..)
  , shown
  , quiet
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (Day, LocalTime (..), NominalDiffTime, addDays, diffLocalTime, midnight)
import Protolude hiding (Read)
import Wiki.App.Plugin.Calendar.Machine (Ticket (..), Version (..), Wake (..), longestPause, nextMissed, outAtOnce)
import Wiki.Core.Id (PageId, SpaceId)
import Wiki.Core.Markdown.Day (DayEntry (..), EntryTime (..), dayOfTitle, missed)

-- | How many days before today "Still to do" looks back for highlighted
-- tasks missed (the owner, 2026-11-30).
daysBack :: Integer
daysBack = 14

-- | 'Input' is what the section tells the machine of its input: the
-- reader's session (the shell's number of it), whether the start page has
-- settled, and the calendars subscribed to, in their order, each with the
-- space it was last known in.
data Input = Input
  { reader :: Int
  , settled :: Bool
  , calendars :: [(PageId, Maybe SpaceId)]
  }
  deriving stock (Eq, Show)

-- | 'Under' is a page directly under a calendar, as its list gives it: its
-- id, its title, whether it is a template, the version the list gives it,
-- and the host's reference to it.
data Under ref = Under
  { page :: PageId
  , title :: Text
  , template :: Bool
  , version :: Version
  , ref :: ref
  }
  deriving stock (Eq, Show)

-- | 'Listed' is a day's page of a calendar: the first page under it titled
-- with the date, in the space's order, as a calendar's page links a date.
data Listed ref = Listed
  { page :: PageId
  , version :: Version
  , ref :: ref
  }
  deriving stock (Eq, Show)

-- | 'Calendar' is a calendar as its list gave it: its name, the host's
-- reference to its page, and its days' pages by date.
data Calendar ref = Calendar
  { name :: Text
  , ref :: ref
  , days :: Map Day (Listed ref)
  }
  deriving stock (Eq, Show)

-- | 'Unlisted' is why a calendar is not listed: gone (deleted, or where
-- the reader may not see it); no longer a calendar, with its title; in an
-- encrypted space that asks for a passkey or the password each time it is
-- opened, which the start page never asks; in an encrypted space this
-- browser cannot open without the reader, with why; or its list failed,
-- with why, until "Try again".
data Unlisted = Gone | NotCalendar Text | Gated | Locked Text | Failed Text
  deriving stock (Eq, Show)

-- | 'Read' is what a read of a day's page gave: the version and the date
-- it was asked for, and the page's entries, or why they could not be read.
data Read = Read
  { version :: Version
  , date :: Day
  , entries :: Either Text [DayEntry]
  }
  deriving stock (Eq, Show)

-- | 'Asked' is a read out: the page, the version and the date it was asked
-- for.
data Asked = Asked
  { page :: PageId
  , version :: Version
  , date :: Day
  }
  deriving stock (Eq, Show)

-- | 'Model' is what the machine knows: the input; the present time last
-- read; each calendar's list, by the calendar's page; the list out, if one
-- is, with the calendars it asked for, and whether its answer is still
-- wanted (not when the reader changed since it was asked); whether another
-- list is wanted; the reads kept, by page; the pages whose failed reads are
-- read again only from the list asked after "Try again" ('afterList'); the
-- reads out, by ticket; the reads of a reader before, still in flight; the
-- next ticket; and the wake out.
data Model ref = Model
  { input :: Input
  , present :: Maybe LocalTime
  , lists :: Map PageId (Either Unlisted (Calendar ref))
  , listing :: Maybe (Ticket, [PageId], Bool)
  , relist :: Bool
  , reads :: Map PageId Read
  , afterList :: Set PageId
  , out :: Map Ticket Asked
  , dropped :: Map Ticket PageId
  , next :: Ticket
  , wake :: Maybe Wake
  }
  deriving stock (Eq, Show)

-- | A machine that has read nothing.
initial :: Input -> Model r
initial input = Model {input, present = Nothing, lists = mempty, listing = Nothing, relist = True, reads = mempty, afterList = mempty, out = mempty, dropped = mempty, next = Ticket 0, wake = Nothing}

-- | The day the present time is in, once it has been read.
today :: Model r -> Maybe Day
today m = localDay <$> m.present

data Event ref
  = -- | The section's input, as it is now, with the time read as it came
    -- ('Nothing' where there is no clock): both taken in one step, so that
    -- nothing is asked under the input before at the new time, or under
    -- the new input at the time before. An input equal to the one before
    -- changes only the time.
    Inputs Input (Maybe LocalTime)
  | -- | The answer of the list with this ticket: for each calendar, its
    -- name, reference and the pages under it, or why it is not listed.
    Lists Ticket (Map PageId (Either Unlisted (Text, ref, [Under ref])))
  | -- | The answer of the read with this ticket, and the time read once it
    -- came.
    Answered Ticket (Either Text [DayEntry]) (Maybe LocalTime)
  | -- | The reader asked to try the failures again.
    Retry
  | -- | The time, read from the reader's clock: as the section starts or
    -- its input changes ('Nothing'), or after the wake with this ticket.
    Clock (Maybe Ticket) LocalTime
  | -- | The pause of the wake with this ticket is over.
    Woke Ticket
  | -- | The clock could not be read after a wake: nothing changes.
    Unclocked
  deriving stock (Eq, Show)

data Effect ref
  = -- | List these calendars, under this ticket: its answer is 'Lists'.
    List Ticket [(PageId, Maybe SpaceId)]
  | -- | Read the day's page with this reference, for this date, under this
    -- ticket, and parse it: its answer is 'Answered'.
    ReadDay Ticket ref Day
  | -- | Wake under this ticket at this moment, as the calendar's machine
    -- does ("Wiki.App.Plugin.Calendar.Machine"'s @WakeAt@).
    WakeAt Ticket LocalTime NominalDiffTime
  | -- | Stop the wake out.
    StopWake
  | -- | Read the clock for the wake with this ticket.
    ReadClock Ticket
  deriving stock (Eq, Show)

step :: Event r -> Model r -> (Model r, [Effect r])
step event m = case event of
  Inputs input time -> settle (withInput input (maybe identity withTime time m))
  Lists ticket answer -> case m.listing of
    Just (t, asked, stillWanted)
      | t == ticket ->
          -- The days held back by "Try again" wait for a list asked after
          -- it: not this one, when another is wanted.
          let freed = m {listing = Nothing, afterList = if m.relist then m.afterList else mempty}
              -- Only the calendars the list asked for, and still
              -- subscribed: one subscribed since waits for its own list.
              wanted' = Set.intersection (Set.fromList asked) (Set.fromList (map fst m.input.calendars))
           in settle $
                if stillWanted
                  then freed {lists = Map.union (Map.fromList [(p, calendarOf <$> Map.findWithDefault (Left Gone) p answer) | p <- Set.toList wanted']) m.lists}
                  else freed
    _ -> (m, [])
  Answered ticket answer time -> case Map.lookup ticket m.out of
    Nothing
      | Map.member ticket m.dropped -> settle (maybe identity withTime time m {dropped = Map.delete ticket m.dropped})
      | otherwise -> (m, [])
    Just asked ->
      let freed = maybe identity withTime time m {out = Map.delete ticket m.out}
          stillListed = any (\c -> ((\l -> (l.page, l.version)) <$> Map.lookup asked.date c.days) == Just (asked.page, asked.version)) (calendars freed)
       in settle $
            if stillListed
              then freed {reads = Map.insert asked.page Read {version = asked.version, date = asked.date, entries = answer} freed.reads}
              else freed
  -- The calendars are listed again first, and the days whose reads
  -- failed are read from that list: a day moved or deleted since the list
  -- before is not read at a place it has left.
  Retry ->
    let failedReads = Map.keysSet (Map.filter (isLeft . (\r -> r.entries)) m.reads)
     in settle m {reads = Map.withoutKeys m.reads failedReads, afterList = Set.union m.afterList failedReads, relist = True}
  Clock which time -> case which of
    Nothing -> settle (withTime time m)
    Just ticket
      | ((\w -> w.ticket) <$> m.wake) == Just ticket -> settle (withTime time m {wake = Nothing})
      | otherwise -> (m, [])
  Woke ticket
    | ((\w -> w.ticket) <$> m.wake) == Just ticket -> (m, [ReadClock ticket])
    | otherwise -> (m, [])
  Unclocked -> (m, [])

-- | The model with the section's input. Another reader: nothing listed or
-- read is theirs, and what is out stays in flight. Other subscriptions:
-- the calendars no longer subscribed to are forgotten, and the calendars
-- are listed again.
withInput :: Input -> Model r -> Model r
withInput input m
  | input == m.input = m
  | input.reader /= m.input.reader =
      m
        { input
        , lists = mempty
        , reads = mempty
        , afterList = mempty
        , out = mempty
        , dropped = m.dropped <> map (\a -> a.page) m.out
        , listing = (\(t, asked, _) -> (t, asked, False)) <$> m.listing
        , relist = True
        }
  | input.calendars /= m.input.calendars = m {input, lists = Map.restrictKeys m.lists (Set.fromList (map fst input.calendars)), relist = True}
  | otherwise = m {input}

-- | The model with a new present time, from wherever it comes (the clock
-- read as the section starts, with its input, after a wake, or with a
-- read's answer): the one place a new day lists the calendars again.
withTime :: LocalTime -> Model r -> Model r
withTime time m
  | (localDay <$> m.present) /= Just (localDay time) && isJust m.present = m {present = Just time, relist = True}
  | otherwise = m {present = Just time}

-- | A calendar's days from the pages under it: for each date, the first
-- page titled with it that is not a template.
calendarOf :: (Text, r, [Under r]) -> Calendar r
calendarOf (name, ref, under) =
  Calendar {name, ref, days = Map.fromListWith (\_ first' -> first') [(d, Listed {page = u.page, version = u.version, ref = u.ref}) | u <- under, not u.template, Just d <- [dayOfTitle u.title]]}

-- | The calendars listed, in the order of the subscriptions.
calendars :: Model r -> [Calendar r]
calendars m = [c | (p, _) <- m.input.calendars, Just (Right c) <- [Map.lookup p m.lists]]

-- | Whether the machine may ask: the start page has settled and the time
-- is known.
ready :: Model r -> Bool
ready m = m.input.settled && isJust m.present && not (null m.input.calendars)

-- | The model after a step, with the list and the reads it sends, and the
-- wake for the next moment something shown changes.
settle :: Model r -> (Model r, [Effect r])
settle m0 =
  let (m1, listed) = sendList m0
      (m2, sent) = fill m1
      (m3, wakes) = rewake m2
   in (m3, listed <> sent <> wakes)

-- | Send the list when one is wanted and none is out.
sendList :: Model r -> (Model r, [Effect r])
sendList m
  | ready m && m.relist && isNothing m.listing && inFlight m < outAtOnce =
      let Ticket n = m.next
       in (m {next = Ticket (n + 1), listing = Just (m.next, map fst m.input.calendars, True), relist = False}, [List m.next m.input.calendars])
  | otherwise = (m, [])

-- | How many asks are in flight: the list, the reads out, and the reads
-- of a reader before.
inFlight :: Model r -> Int
inFlight m = maybe 0 (const 1) m.listing + Map.size m.out + Map.size m.dropped

-- | The days' pages wanted, in the order they are read: today's of each
-- calendar, then each day before, newest first.
wanted :: Model r -> [(Day, Listed r)]
wanted m = case today m of
  Nothing -> []
  Just t ->
    [ (d, l)
    | back <- [0 .. daysBack]
    , let d = addDays (negate back) t
    , c <- calendars m
    , Just l <- [Map.lookup d c.days]
    ]

-- | Send the reads wanted while fewer than 'outAtOnce' asks are in flight:
-- of each day's page not in flight and not read at the version listed.
fill :: Model r -> (Model r, [Effect r])
fill m
  | not (ready m) = (m, [])
  | otherwise =
      let busy = Set.fromList (map (\a -> a.page) (Map.elems m.out) <> Map.elems m.dropped) <> m.afterList
          readAt l = ((\r -> r.version) <$> Map.lookup l.page m.reads) == Just l.version
          todo = [(d, l) | (d, l) <- ordNubOn (\(_, l) -> l.page) (wanted m), not (Set.member l.page busy), not (readAt l)]
          -- Today's pages first, all of them: no day before is read while
          -- one of today's is out or not read at its version (a failed
          -- read is a read).
          isToday d = Just d == today m
          -- A list out or wanted may bring today's pages (at midnight, the
          -- new day's): it counts as one of today's owed.
          todayOwed = isJust m.listing || m.relist || any (\(d, l) -> isToday d && not (readAt l)) (wanted m) || any (\a -> isToday a.date) (Map.elems m.out)
          sendable = if todayOwed then filter (isToday . fst) todo else todo
       in foldl' send (m, []) (take (outAtOnce - inFlight m) sendable)
  where
    send (x, effects) (d, l) =
      let Ticket n = x.next
       in (x {next = Ticket (n + 1), out = Map.insert x.next Asked {page = l.page, version = l.version, date = d} x.out}, effects <> [ReadDay x.next l.ref d])
    ordNubOn f = go Set.empty
      where
        go _ [] = []
        go seen (x : xs)
          | Set.member (f x) seen = go seen xs
          | otherwise = x : go (Set.insert (f x) seen) xs

-- | The wake for the earlier of the next moment a task of today shown
-- turns missed and the next midnight: made when that moment differs from
-- the wake out's, which is stopped. None before the machine may ask.
rewake :: Model r -> (Model r, [Effect r])
rewake m = case (m.present, guard (ready m) *> m.present) of
  (Just now, Just _) ->
    let midnightNext = LocalTime (addDays 1 (localDay now)) midnight
        tasks = [(localDay now, e) | Line {date, entry = e} <- (shown m).today, date == localDay now]
        at = maybe midnightNext (min midnightNext) (nextMissed now tasks)
     in if ((\w -> w.at) <$> m.wake) == Just at
          then (m, [])
          else
            let Ticket n = m.next
             in ( m {next = Ticket (n + 1), wake = Just Wake {ticket = m.next, at}}
                , [StopWake | isJust m.wake] <> [WakeAt m.next at (min longestPause (diffLocalTime at now))]
                )
  _ -> (m {wake = Nothing}, [StopWake | isJust m.wake])

-- | 'Line' is an entry as "Today" shows it: its calendar's name and
-- reference, the date and the reference of its day's page, its place among
-- the entries of that page, the entry, and whether it is a missed task.
data Line ref = Line
  { calendar :: Text
  , calendarRef :: ref
  , date :: Day
  , dayRef :: ref
  , place :: Int
  , entry :: DayEntry
  , missedNow :: Bool
  }
  deriving stock (Eq, Show)

-- | 'Shown' is what "Today" shows: today's entries, as one list, the entries
-- for the whole day first (by calendar, in the order of the page), then
-- the others by their start (and by calendar, and by page, at one time);
-- for each day before today with any, its highlighted tasks missed, oldest
-- day first; the calendars listed that have no page for today; the
-- calendars not listed, and why; and how many days' pages could not be
-- read.
data Shown ref = Shown
  { today :: [Line ref]
  , earlier :: [(Day, [Line ref])]
  , noPage :: [(Text, ref)]
  , unlisted :: [(PageId, Unlisted)]
  , unread :: Int
  , todayKnown :: Known
  }
  deriving stock (Eq, Show)

-- | 'Known' is what is known of today: every subscribed calendar listed
-- and today's page of each read, with no failure and no calendar locked
-- ('AllKnown': an empty list then says there is nothing for today); some
-- of it still being listed or read ('Pending'); or what is not known will
-- not be until the reader does something, a failure or a calendar this
-- browser cannot open ('Unknowable').
data Known = AllKnown | Pending | Unknowable
  deriving stock (Eq, Show)

-- | What "Today" shows, from what was listed and read and the present time.
shown :: Model r -> Shown r
shown m = case today m of
  Nothing -> Shown {today = [], earlier = [], noPage = [], unlisted = unlistedOnes, unread = 0, todayKnown = Pending}
  Just t ->
    let linesOn d = ordered [line c d l p e | c <- calendars m, Just l <- [Map.lookup d c.days], Just r <- [Map.lookup l.page m.reads], r.date == d, Right es <- [r.entries], (p, e) <- zip [0 ..] es]
        line c d l p e = Line {calendar = c.name, calendarRef = c.ref, date = d, dayRef = l.ref, place = p, entry = e, missedNow = maybe False (\now -> missed d now e) m.present}
        backDays = [addDays (negate back) t | back <- reverse [1 .. daysBack]]
        stillToDo d = [x | x <- linesOn d, x.entry.highlight, x.entry.task == Just False, x.missedNow]
        failedOn = [() | (_, l) <- wanted m, Just r <- [Map.lookup l.page m.reads], r.version == l.version, isLeft r.entries]
     in Shown
          { today = linesOn t
          , earlier = [(d, xs) | d <- backDays, let xs = stillToDo d, not (null xs)]
          , noPage = [(c.name, c.ref) | c <- calendars m, not (Map.member t c.days)]
          , unlisted = unlistedOnes
          , unread = length failedOn
          , todayKnown =
              let todays = [l | c <- calendars m, Just l <- [Map.lookup t c.days]]
                  readNow l = case Map.lookup l.page m.reads of
                    Just r | r.version == l.version -> Just r.entries
                    _ -> Nothing
                  listedAll = all (\(p, _) -> Map.member p m.lists) m.input.calendars
                  blocked = not (null [() | (_, u) <- unlistedOnes, u /= Gone, not (isNotCalendar u)]) || any (\l -> maybe False isLeft (readNow l)) todays
                  known
                    | blocked = Unknowable
                    | listedAll && isNothing m.listing && not m.relist && all (isJust . readNow) todays = AllKnown
                    | otherwise = Pending
               in known
          }
  where
    unlistedOnes = [(p, u) | (p, _) <- m.input.calendars, Just (Left u) <- [Map.lookup p m.lists]]
    isNotCalendar = \case
      NotCalendar _ -> True
      _ -> False
    -- The order of the subscriptions, kept by the stable sort.
    ordered xs = sortOn (\x -> timeKey x.entry.time) xs
    timeKey = \case
      AllDay -> Nothing
      At start -> Just start
      Span start _ -> Just start

-- | Whether nothing is out or waits: the lists answered, and every day's
-- page wanted read at the version listed. The section says so to whoever
-- waits for what it shows (a test).
quiet :: Model r -> Bool
quiet m =
  ready m
    && isNothing m.listing
    && not m.relist
    && Map.null m.out
    && all (\(_, l) -> ((\r -> r.version) <$> Map.lookup l.page m.reads) == Just l.version) (wanted m)
