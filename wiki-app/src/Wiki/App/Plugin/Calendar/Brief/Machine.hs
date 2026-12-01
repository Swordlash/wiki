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
-- * A task's box is ticked only in a calendar the reader may edit, on a
--   day's page read, and the tick names the page, the version of its text
--   the box was read from (its base) and the task's index ('Tick'). One
--   write is out at a time for the whole section ('SetTasks'), never
--   while a read of its page is out, and no read of its page goes while
--   it is out. Ticks on a page made while a write is out wait, all of that
--   page's together, and go as one write after it. A tick is written only
--   against the base it was made on: a page whose base changed since (the
--   write answered that the page changed, or a read brought a newer text)
--   drops its waiting ticks with a note, and they are never moved to the
--   newer text by their places. The section's own save moves its page's
--   waiting ticks to the version it saved, which they were made beside.
--   The answer of a write is the page's new read ('Saved', 'ChangedTo'
--   with the page), with no second request; a change the host could not
--   read lists the calendars again. A failure puts the box back, with a
--   note, and its page is read again: a save whose answer was lost may
--   have been made. A change of reader drops the waiting ticks and the answer of the
--   write out; the write itself cannot be taken back, and the next reader
--   sees what it saved when the day's page is read.
module Wiki.App.Plugin.Calendar.Brief.Machine
  ( -- * The model
    Model (..)
  , Input (..)
  , Calendar (..)
  , Listed (..)
  , Under (..)
  , Unlisted (..)
  , Read (..)
  , DayRead (..)
  , Asked (..)
  , Writing (..)
  , Waiting (..)
  , Outcome (..)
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
import Data.Time (Day, LocalTime (..), NominalDiffTime, UTCTime, addDays, diffLocalTime, midnight)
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
-- reference to its page, whether the reader may edit its days' pages, and
-- its days' pages by date.
data Calendar ref = Calendar
  { name :: Text
  , ref :: ref
  , mayEdit :: Bool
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
-- it was asked for, and the page's text read, or why it could not be read.
data Read = Read
  { version :: Version
  , date :: Day
  , entries :: Either Text DayRead
  }
  deriving stock (Eq, Show)

-- | 'DayRead' is a day's page read: the version of its text (its own
-- @updatedAt@, the base a tick is made on), and its entries, each with
-- the index of its task among the page's tasks, if it is one
-- ("Wiki.Core.Markdown.Day"'s 'Wiki.Core.Markdown.Day.pageDayTasks').
data DayRead = DayRead
  { base :: UTCTime
  , entries :: [(DayEntry, Maybe Int)]
  }
  deriving stock (Eq, Show)

-- | 'Writing' is the write of ticks out: its ticket, its page, the base it
-- was made on, the clicks, each a task's index and the state given it, in
-- the order they were made, and whether its answer is still
-- wanted (not when the reader changed since it was sent).
data Writing = Writing
  { ticket :: Ticket
  , page :: PageId
  , base :: UTCTime
  , ticks :: [(Int, Bool)]
  , wanted :: Bool
  }
  deriving stock (Eq, Show)

-- | 'Waiting' is the ticks of one page that wait for the write out: the
-- base they were made on, and the clicks, in the order they were made.
data Waiting = Waiting
  { base :: UTCTime
  , ticks :: [(Int, Bool)]
  }
  deriving stock (Eq, Show)

-- | 'Outcome' is the answer of a write of ticks: the page as saved, read
-- as the day's page; the page saved since the base, as it is now if the
-- host read it; or why nothing was saved.
data Outcome
  = Saved DayRead
  | ChangedTo (Maybe DayRead)
  | NotSaved Text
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
-- write of ticks out; the ticks waiting for it, by page; the notes about
-- ticks, by page; the pages to read again after a write that failed; the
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
  , writing :: Maybe Writing
  , waiting :: Map PageId Waiting
  , notes :: Map PageId Text
  , reread :: Set PageId
  , next :: Ticket
  , wake :: Maybe Wake
  }
  deriving stock (Eq, Show)

-- | A machine that has read nothing.
initial :: Input -> Model r
initial input = Model {input, present = Nothing, lists = mempty, listing = Nothing, relist = True, reads = mempty, afterList = mempty, out = mempty, dropped = mempty, writing = Nothing, waiting = mempty, notes = mempty, reread = mempty, next = Ticket 0, wake = Nothing}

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
    -- name, reference, whether the reader may edit its days, and the pages
    -- under it, or why it is not listed.
    Lists Ticket (Map PageId (Either Unlisted (Text, ref, Bool, [Under ref])))
  | -- | The answer of the read with this ticket, and the time read once it
    -- came.
    Answered Ticket (Either Text DayRead) (Maybe LocalTime)
  | -- | The reader set the box of the task with this index, on the day's
    -- page, as read with this base, to this state.
    Tick PageId UTCTime Int Bool
  | -- | The answer of the write of ticks with this ticket, and the time
    -- read once it came.
    Wrote Ticket Outcome (Maybe LocalTime)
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
  | -- | Set these boxes, by task index, on the day's page with this
    -- reference, for this date, on this base, under this ticket: its
    -- answer is 'Wrote'.
    SetTasks Ticket ref Day UTCTime [(Int, Bool)]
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
          held = Map.lookup asked.page freed.reads
          keptRead = isLeft answer && maybe False (\r -> r.version == asked.version && r.date == asked.date && isRight r.entries) held
          taken
            | not stillListed = freed
            -- A failed read of a version read before: what was read stays
            -- shown (a read again after a write that failed).
            | keptRead = freed
            -- A newer text of the page, or none read: the ticks waiting on
            -- it were made on an older one.
            | otherwise =
                (either (const (dropWaiting asked.page)) (\got -> rebased asked.page got.base) answer)
                  freed {reads = Map.insert asked.page Read {version = asked.version, date = asked.date, entries = answer} freed.reads}
       in settle taken
  Tick page base index want -> case tickable page base index m of
    Just True ->
      let earlier = case Map.lookup page m.waiting of
            Just w | w.base == base -> w.ticks
            _ -> mempty
       in settle m {waiting = Map.insert page Waiting {base, ticks = earlier <> [(index, want)]} m.waiting, notes = Map.delete page m.notes}
    -- A box drawn from a text the page no longer has.
    Just False -> (m {notes = Map.insert page pageChanged m.notes}, [])
    Nothing -> (m, [])
  Wrote ticket outcome time -> case m.writing of
    Just w
      | w.ticket == ticket ->
          let freed = maybe identity withTime time m {writing = Nothing}
           in settle $
                if not w.wanted
                  then freed
                  else case outcome of
                    -- The page as saved is its read. The ticks made on it
                    -- while the write was out were made beside this
                    -- write, on the same text: they go on the new one.
                    -- A page no longer listed is not read, and its ticks
                    -- go.
                    Saved got
                      | isNothing (dayOf w.page freed) -> dropWaiting w.page freed
                      | otherwise -> (newRead w.page w.base got freed) {waiting = Map.adjust (\x -> if x.base == w.base then Waiting {base = got.base, ticks = x.ticks} else x) w.page freed.waiting}
                    ChangedTo (Just got) -> rebased w.page got.base (newRead w.page w.base got freed) {notes = Map.insert w.page pageChanged freed.notes}
                    -- The reader's tick went back: they are told to tick
                    -- again, waiting ticks or not.
                    ChangedTo Nothing -> (dropWaiting w.page freed) {relist = True, notes = Map.insert w.page pageChanged freed.notes}
                    NotSaved why -> freed {notes = Map.insert w.page why freed.notes, reread = Set.insert w.page freed.reread}
    _ -> (m, [])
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
        , -- The write out stays out, and counts, until it answers; its
          -- answer is not taken.
          writing = (\w -> w {wanted = False}) <$> m.writing
        , waiting = mempty
        , notes = mempty
        , reread = mempty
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

-- | What a note says of ticks dropped because their page changed.
pageChanged :: Text
pageChanged = "The page changed; tick again."

-- | Whether a tick of this page's task, on this base, is taken: 'Nothing'
-- when it is not (no such task on a page read, a calendar the reader may
-- not edit, or the machine may not ask); 'Just' 'False' when the page's
-- text read is another than the base; 'Just' 'True' when it is taken.
tickable :: PageId -> UTCTime -> Int -> Model r -> Maybe Bool
tickable page base index m = do
  guard (ready m)
  (_, c, _, _) <- dayOf page m
  guard c.mayEdit
  r <- Map.lookup page m.reads
  got <- rightToMaybe r.entries
  if got.base /= base
    then pure False
    else True <$ guard (Just index `elem` map snd got.entries)

-- | The calendar (its page, and as listed), the date and the listed day of
-- a day's page, while it is listed.
dayOf :: PageId -> Model r -> Maybe (PageId, Calendar r, Day, Listed r)
dayOf page m = head [(cp, c, d, l) | (cp, _) <- m.input.calendars, Just (Right c) <- [Map.lookup cp m.lists], (d, l) <- Map.toList c.days, l.page == page]

-- | The model with a write's answer as the read of its page, at the version
-- of the text read. Its listed day moves to that version, so that it is
-- not read again, only while the list still names the version the write
-- was made on: a list that answered since with another version (another
-- editor's save) stays, and that version is read.
newRead :: PageId -> UTCTime -> DayRead -> Model r -> Model r
newRead page writtenOn got m = case dayOf page m of
  Nothing -> m
  Just (cp, _, d, _) ->
    let version = Version got.base
        moved l = if l.version == Version writtenOn then Listed {page = l.page, version, ref = l.ref} else l
     in m
          { lists = Map.adjust (fmap (\c -> c {days = Map.adjust moved d c.days})) cp m.lists
          , reads = Map.insert page Read {version, date = d, entries = Right got} m.reads
          }

-- | The model with a page's text read on this base: ticks waiting on
-- another base are dropped, with a note.
rebased :: PageId -> UTCTime -> Model r -> Model r
rebased page base m = case Map.lookup page m.waiting of
  Just w | w.base /= base -> dropWaiting page m
  _ -> m

-- | The model without a page's waiting ticks, with a note when it had any.
dropWaiting :: PageId -> Model r -> Model r
dropWaiting page m
  | Map.member page m.waiting = m {waiting = Map.delete page m.waiting, notes = Map.insert page pageChanged m.notes}
  | otherwise = m

-- | A calendar's days from the pages under it: for each date, the first
-- page titled with it that is not a template.
calendarOf :: (Text, r, Bool, [Under r]) -> Calendar r
calendarOf (name, ref, mayEdit, under) =
  Calendar {name, ref, mayEdit, days = Map.fromListWith (\_ first' -> first') [(d, Listed {page = u.page, version = u.version, ref = u.ref}) | u <- under, not u.template, Just d <- [dayOfTitle u.title]]}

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
      (m1', written) = sendWrite m1
      (m2, sent) = fill m1'
      (m3, wakes) = rewake m2
   in (m3, listed <> written <> sent <> wakes)

-- | Send the ticks of the first page that has some waiting, when no write
-- is out, no read of that page is out, and fewer than 'outAtOnce' asks are
-- in flight. Ticks of a page no longer listed are dropped, with a note.
sendWrite :: Model r -> (Model r, [Effect r])
sendWrite m
  | ready m && isNothing m.writing && inFlight m < outAtOnce =
      let reading = Set.fromList (map (\a -> a.page) (Map.elems m.out) <> Map.elems m.dropped)
       in case [(p, w) | (p, w) <- Map.toList m.waiting, not (Set.member p reading)] of
            [] -> (m, [])
            (p, w) : _ -> case dayOf p m of
              Nothing -> sendWrite (dropWaiting p m)
              Just (_, _, d, l) ->
                let Ticket n = m.next
                 in ( m {next = Ticket (n + 1), writing = Just Writing {ticket = m.next, page = p, base = w.base, ticks = w.ticks, wanted = True}, waiting = Map.delete p m.waiting}
                    , [SetTasks m.next l.ref d w.base w.ticks]
                    )
  | otherwise = (m, [])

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
inFlight m = maybe 0 (const 1) m.listing + Map.size m.out + Map.size m.dropped + maybe 0 (const 1) m.writing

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
      let busy = Set.fromList (map (\a -> a.page) (Map.elems m.out) <> Map.elems m.dropped <> map (\w -> w.page) (maybeToList m.writing)) <> m.afterList
          owed l = Set.member l.page m.reread || ((\r -> r.version) <$> Map.lookup l.page m.reads) /= Just l.version
          todo = [(d, l) | (d, l) <- ordNubOn (\(_, l) -> l.page) (wanted m), not (Set.member l.page busy), owed l]
          -- Today's pages first, all of them: no day before is read while
          -- one of today's is out or not read at its version (a failed
          -- read is a read).
          isToday d = Just d == today m
          -- A list out or wanted may bring today's pages (at midnight, the
          -- new day's): it counts as one of today's owed.
          todayOwed = isJust m.listing || m.relist || any (\(d, l) -> isToday d && owed l) (wanted m) || any (\a -> isToday a.date) (Map.elems m.out)
          sendable = if todayOwed then filter (isToday . fst) todo else todo
       in foldl' send (m, []) (take (outAtOnce - inFlight m) sendable)
  where
    send (x, effects) (d, l) =
      let Ticket n = x.next
       in (x {next = Ticket (n + 1), out = Map.insert x.next Asked {page = l.page, version = l.version, date = d} x.out, reread = Set.delete l.page x.reread}, effects <> [ReadDay x.next l.ref d])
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
-- reference, the date, the page and the reference of its day's page, its
-- place among the entries of that page, the entry, and whether it is a
-- missed task; for a task, its index among the page's tasks, the base of
-- the text it was read from, whether the reader may tick it, and the state
-- a tick not answered yet gives its box.
data Line ref = Line
  { calendar :: Text
  , calendarRef :: ref
  , date :: Day
  , dayPage :: PageId
  , dayRef :: ref
  , place :: Int
  , entry :: DayEntry
  , missedNow :: Bool
  , index :: Maybe Int
  , base :: UTCTime
  , mayTick :: Bool
  , pending :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'Shown' is what "Today" shows: today's entries, as one list, the entries
-- for the whole day first (by calendar, in the order of the page), then
-- the others by their start (and by calendar, and by page, at one time);
-- for each day before today with any, its highlighted tasks missed, oldest
-- day first; the calendars listed that have no page for today; the
-- calendars not listed, and why; how many days' pages could not be
-- read; and the notes about ticks, each with the calendar's name and the
-- date of its page while it is listed.
--
-- What is shown is drawn from the reads alone: a tick not answered yet
-- changes its box's state ('pending'), and nothing else, so a task leaves
-- "Still to do" when the write's answer comes.
data Shown ref = Shown
  { today :: [Line ref]
  , earlier :: [(Day, [Line ref])]
  , noPage :: [(Text, ref)]
  , unlisted :: [(PageId, Unlisted)]
  , unread :: Int
  , todayKnown :: Known
  , tickNotes :: [(Maybe (Text, Day), Text)]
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
  Nothing -> Shown {today = [], earlier = [], noPage = [], unlisted = unlistedOnes, unread = 0, todayKnown = Pending, tickNotes = notesShown}
  Just t ->
    let linesOn d = ordered [line c d l got p e i | c <- calendars m, Just l <- [Map.lookup d c.days], Just r <- [Map.lookup l.page m.reads], r.date == d, Right got <- [r.entries], (p, (e, i)) <- zip [0 ..] got.entries]
        line c d l got p e i =
          Line
            { calendar = c.name
            , calendarRef = c.ref
            , date = d
            , dayPage = l.page
            , dayRef = l.ref
            , place = p
            , entry = e
            , missedNow = maybe False (\now -> missed d now e) m.present
            , index = i
            , base = got.base
            , mayTick = c.mayEdit && isJust i
            , pending = i >>= pendingOf l.page
            }
        backDays = [addDays (negate back) t | back <- reverse [1 .. daysBack]]
        stillToDo d = [x | x <- linesOn d, x.entry.highlight, x.entry.task == Just False, x.missedNow]
        failedOn = [() | (_, l) <- wanted m, Just r <- [Map.lookup l.page m.reads], r.version == l.version, isLeft r.entries]
     in Shown
          { today = linesOn t
          , earlier = [(d, xs) | d <- backDays, let xs = stillToDo d, not (null xs)]
          , noPage = [(c.name, c.ref) | c <- calendars m, not (Map.member t c.days)]
          , unlisted = unlistedOnes
          , unread = length failedOn
          , tickNotes = notesShown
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
    notesShown = [((\(_, c, d, _) -> (c.name, d)) <$> dayOf p m, said) | (p, said) <- Map.toList m.notes]
    -- The last state the reader gave a box, waiting or being written.
    pendingOf p i =
      (Map.lookup p m.waiting >>= \w -> lastClick i w.ticks)
        <|> (m.writing >>= \w -> guard (w.wanted && w.page == p) *> lastClick i w.ticks)
    lastClick i clicks = head [v | (j, v) <- reverse clicks, j == i]
    isNotCalendar = \case
      NotCalendar _ -> True
      _ -> False
    -- The order of the subscriptions, kept by the stable sort.
    ordered xs = sortOn (\x -> timeKey x.entry.time) xs
    timeKey = \case
      AllDay -> Nothing
      At start -> Just start
      Span start _ -> Just start

-- | Whether nothing is out or waits: the lists answered, no write out or
-- waiting, and every day's page wanted read at the version listed. The section says so to whoever
-- waits for what it shows (a test).
quiet :: Model r -> Bool
quiet m =
  ready m
    && isNothing m.listing
    && not m.relist
    && Map.null m.out
    && isNothing m.writing
    && Map.null m.waiting
    && Set.null (Set.intersection m.reread (Set.fromList [l.page | (_, l) <- wanted m]))
    && all (\(_, l) -> ((\r -> r.version) <$> Map.lookup l.page m.reads) == Just l.version) (wanted m)
