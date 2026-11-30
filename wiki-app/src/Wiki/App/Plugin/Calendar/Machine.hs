-- | The calendar's reads of its days' pages, as a machine: a pure 'step'
-- over 'Event's, which the calendar's surface ("Wiki.App.Plugin.Calendar")
-- runs and whose 'Effect's it carries out. Nothing of Halogen is imported
-- here, so the rules are tested over any order of events and answers
-- ("Test.CalendarMachine").
--
-- The calendar shows the entries of its days ("Wiki.Core.Markdown.Day"):
-- the items of the day's lists on each day's page. The surface reads a
-- day's page through the host, which gives the page's text as the page
-- view gets it, decrypted in an encrypted space, and parses it in the
-- browser ('entriesOf'). The machine decides which day's page is read and
-- when, keeps what was read, and tells the month what to draw.
--
-- The rules:
--
-- * A day's page is read only while its day is in the range the month
--   shows ('Ranged'). Before the month is drawn, nothing is read: the page
--   the server renders ahead of the program, and a month whose library
--   could not be loaded, ask nothing.
-- * What was read is kept by page, with the version of the page it was
--   asked for ('Version'): the time of the page's latest version, as the
--   list of the space's pages gives it. It is kept while the surface is
--   mounted, for a page that is no longer one of the days too (renamed,
--   or another page now first for its date), until the reader or the
--   calendar changes. A page is read again when the list gives it another
--   version. A read kept from an older version is still
--   drawn until the newer one answers, but only under the date it was
--   read for: a page moved to another date shows nothing there until it
--   is read again.
-- * At most 'outAtOnce' reads are out, and never two of one page: a page
--   whose version changes while its read is out is read again once that
--   read answers.
-- * An answer is matched to its read by its 'Ticket'. It is kept only if
--   the page is still a day of the calendar at the version it was asked
--   for, whether its day is still in the range shown or not. Any other
--   answer is dropped.
-- * A read that failed is kept as failed, and the page is not read again
--   at the same version, until the reader asks to try again ('Retry').
-- * A change of the reader or of the calendar empties what was read and
--   what is out, in the step that takes it ('Inputs'): an answer still out
--   then matches no read. Those reads are still in flight, though: until
--   they answer they count among the 'outAtOnce', and their pages are not
--   read again ('dropped').
-- * A page is read for the date it was listed under, and its answer taken
--   only while its title still names that date ('entriesOfDay'): a page
--   renamed in another tab since the list was read counts as a day that
--   could not be read, until the list is read again.
-- * The month is told the entries it shows ('shownEntries'), with the
--   range they are for ('Draw'): those of the days in the range shown, and
--   of those the ones its view shows ('shownIn'): in the month the
--   highlighted ones, in the weeks and the day every one. It is told each
--   time they or the range change, with the tasks missed at the present
--   time ('Wiki.Core.Markdown.Day.missed'). So what the month is told, and
--   draws again, is bounded by what is on the screen, not by every page
--   read since the calendar was opened. A change of range, the reader
--   paging or changing the view, is told in the step that takes it, drawn
--   from what was read. The rule of which entries a view shows is here
--   only: the month draws what it is told.
-- * A wake is for the entries shown too: a hidden task's time wakes
--   nothing. A change of view comes as a 'Ranged' with the new view, and
--   the wake is made again in the step that takes it.
-- * The present time is the one last read from the reader's clock. The
--   surface reads it when it starts, and before it tells a change of its
--   input or of the range ('Clock'); a read's answer brings the time read
--   with it ('Answered'). So every step that changes the entries drawn
--   knows the time as it is then, and nothing is read on a timer.
-- * A missed task can also appear with time alone, when its hour passes.
--   For that one moment, the earliest at which a task of the range shown
--   turns missed ('nextMissed'), the machine keeps one wake out
--   ('WakeAt'): a pause, after which the time is read again and the marks
--   drawn by it. A pause is at most 'longestPause'; a wake that ends
--   before its moment reads the time, and is made again for the rest. Each time the entries or the time change, the wake is
--   made again if that moment changed, and the one out before is stopped
--   ('StopWake'); its late answer, matched by its 'Ticket', is dropped.
--   When no task can turn missed (all done, all missed already, or none),
--   no wake is out.
module Wiki.App.Plugin.Calendar.Machine
  ( -- * The model
    Model (..)
  , Input (..)
  , Listed (..)
  , Version (..)
  , Range (..)
  , View (..)
  , Read (..)
  , Asked (..)
  , Entry (..)
  , Ticket (..)
  , Wake (..)
  , initial
  , outAtOnce
  , longestPause
  , inRange
  , failedInRange

    -- * The step
  , Event (..)
  , Effect (..)
  , step

    -- * A day's page read
  , entriesOfDay
  , entriesOf
  , longestDay

    -- * When a task turns missed
  , nextMissed
  , shownEntries
  , shownIn
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, LocalTime, NominalDiffTime, UTCTime, diffLocalTime)
import Protolude hiding (Read)
import Wiki.Core.Id (PageId)
import Wiki.Core.Markdown.Ast (parseMarkdown)
import Wiki.Core.Markdown.Day (DayEntry (..), EntryTime, dayOfTitle, missed, nextChange, pageDayEntries)

-- | 'Version' is the version of a page a read was asked for: the time of
-- the page's latest version, as the list of the space's pages gives it.
-- Every save of a page gives it a time later than the one before, on
-- both backends and in an encrypted space, so two versions of a page never
-- share one. It is compared for equality only: a different version is a
-- reason to read the page again, whichever of the two is later.
newtype Version = Version UTCTime
  deriving stock (Eq, Show)

-- | 'Ticket' is the number of one read or one wake: its answer comes back
-- with it. No two reads or wakes of one surface get the same ticket.
newtype Ticket = Ticket Int
  deriving stock (Eq, Ord, Show)

-- | 'View' is how the month shows its range: a month, a week of five days,
-- a week of seven, or a day.
data View = Month | WorkWeek | Week | OneDay
  deriving stock (Eq, Show, Enum, Bounded)

-- | 'Range' is what the month shows, as it tells it: its view, and its
-- days from 'start' to the day before 'end'.
data Range = Range
  { view :: View
  , start :: Day
  , end :: Day
  }
  deriving stock (Eq, Show)

-- | 'Listed' is a day's page as the calendar's input lists it: its id, and
-- the version the list gives it.
data Listed = Listed
  { page :: PageId
  , version :: Version
  }
  deriving stock (Eq, Show)

-- | 'Input' is what the surface tells the machine of its input: the
-- reader's session (the shell's number of it), the calendar's page, and
-- its days (for each date, the first page under the calendar titled with
-- it, the page a click on the date opens).
data Input = Input
  { reader :: Int
  , calendar :: PageId
  , days :: Map Day Listed
  }
  deriving stock (Eq, Show)

-- | 'Read' is what a read of a day's page gave: the version it was asked
-- for, the date it was read for, and the page's entries, or why they could
-- not be read. Its entries are drawn under that date only: a page the
-- list moves to another date (renamed) shows nothing there until it is
-- read again.
data Read = Read
  { version :: Version
  , date :: Day
  , entries :: Either Text [DayEntry]
  }
  deriving stock (Eq, Show)

-- | 'Asked' is a read out: the page, the version it was asked for, and
-- the date it was asked for.
data Asked = Asked
  { page :: PageId
  , version :: Version
  , date :: Day
  }
  deriving stock (Eq, Show)

-- | 'Entry' is an entry as the month draws it: its date, its place among
-- the entries of its day (from 0, in the order of the page's text: with
-- the date, what the month knows the entry by from one drawing to the
-- next), its time, its label, whether it is highlighted, its task box, and
-- whether it is a missed task.
data Entry = Entry
  { date :: Day
  , place :: Int
  , time :: EntryTime
  , label :: Text
  , highlight :: Bool
  , task :: Maybe Bool
  , missed :: Bool
  }
  deriving stock (Eq, Show)

-- | 'Wake' is the wake out: its ticket, and the moment it is for.
data Wake = Wake
  { ticket :: Ticket
  , at :: LocalTime
  }
  deriving stock (Eq, Show)

-- | 'Model' is what the machine knows: the input; the range the month
-- shows, once it has told one; what was read, by page; the reads out, by
-- ticket; the next ticket; the entries the month was last told to draw,
-- and the range they were for; the present time last read ('Nothing' before the first read, and
-- always where there is no clock); the wake out, if one is; and the reads
-- of a reader or a calendar before, still out ('dropped').
data Model = Model
  { input :: Input
  , range :: Maybe Range
  , reads :: Map PageId Read
  , out :: Map Ticket Asked
  , dropped :: Map Ticket PageId
  -- ^ The reads asked for a reader or a calendar before this one, by
  -- ticket, with their pages, until they answer. They are still in
  -- flight, so they count among the 'outAtOnce' reads out, and a page of
  -- theirs is not read again until it answers; their answers are dropped.
  , next :: Ticket
  , drawn :: [Entry]
  , drawnFor :: Maybe Range
  , present :: Maybe LocalTime
  , wake :: Maybe Wake
  }
  deriving stock (Eq, Show)

-- | The model of a surface that has read nothing, and whose month has not
-- been drawn.
initial :: Input -> Model
initial input = Model {input, range = Nothing, reads = mempty, out = mempty, dropped = mempty, next = Ticket 0, drawn = [], drawnFor = Nothing, present = Nothing, wake = Nothing}

-- | How many reads are out at most. A month shows six weeks, so up to 42
-- days with a page; one read at a time would wait for 42 answers in turn.
-- Four overlap the waits for the network, and keep a reader who pages
-- quickly from leaving many reads behind.
outAtOnce :: Int
outAtOnce = 4

-- | The longest pause of a wake, in seconds: twelve hours, as the page
-- view's timer of a day's page waits ("Wiki.App.View.Page"'s
-- @longestWait@, which a plugin cannot import). A wake for a later moment
-- ends early, reads the time, and is made again for the rest. A browser's
-- timer keeps at most about 24 days, and one asked for longer ends at
-- once; and a pause measured on the computer's clock does not follow a
-- change of the wall clock (summer time, the clock set by hand), which
-- this bounds.
longestPause :: NominalDiffTime
longestPause = 12 * 3600

data Event
  = -- | The surface's input, as it is now. Told at every render; one equal
    -- to the input before changes nothing.
    Inputs Input
  | -- | The month was drawn with this range: first, and each time the
    -- reader pages or changes the view.
    Ranged Range
  | -- | The answer of the read with this ticket: the page's entries, or why
    -- they could not be read, and the time read once they were ('Nothing'
    -- where there is no clock).
    Answered Ticket (Either Text [DayEntry]) (Maybe LocalTime)
  | -- | The reader asked to try the failed reads again.
    Retry
  | -- | The time, read from the reader's clock: when the surface starts
    -- ('Nothing'), before it tells a change of its input or its range
    -- ('Nothing'), or after the wake with this ticket.
    Clock (Maybe Ticket) LocalTime
  | -- | The pause of the wake with this ticket is over.
    Woke Ticket
  | -- | The clock could not be read after a wake. A wake is made only
    -- where there is a clock, so it does not happen; nothing changes.
    Unclocked
  deriving stock (Eq, Show)

data Effect
  = -- | Read the day's page with this id, under this ticket, for this
    -- date, and parse it ('entriesOfDay'): its answer is 'Answered'.
    ReadDay Ticket PageId Day
  | -- | Tell the month to draw these entries, those it shows of this
    -- range ('shownEntries'), in the place of those it drew.
    Draw Range [Entry]
  | -- | Wake under this ticket for this moment, its answer 'Woke'. The
    -- runner asks the reader's clock how long it is until the moment, at
    -- most 'longestPause'; the time given here, from the present time last
    -- read to the moment (at most 'longestPause' too), is what is waited
    -- when the clock answers that the moment has passed already (in the
    -- hour that repeats when the clocks go back), so that the wake does
    -- not end at once and again.
    WakeAt Ticket LocalTime NominalDiffTime
  | -- | Stop the wake out: its answer never comes.
    StopWake
  | -- | Read the reader's clock for the wake with this ticket: the answer
    -- is 'Clock' with the ticket.
    ReadClock Ticket
  deriving stock (Eq, Show)

step :: Event -> Model -> (Model, [Effect])
step event model = case event of
  Inputs input
    | input == model.input -> (model, [])
    -- Another reader, or another calendar: nothing read or asked before
    -- is theirs. The reads out are dropped, but still in flight.
    | input.reader /= model.input.reader || input.calendar /= model.input.calendar ->
        settle model {input, reads = mempty, out = mempty, dropped = model.dropped <> map (\a -> a.page) model.out}
    -- What was read stays, of pages no longer among the days too: such a
    -- page that comes back at the same version is not read again. A page
    -- listed at another version is read again.
    | otherwise -> settle model {input}
  Ranged range
    | Just range == model.range -> (model, [])
    | otherwise -> settle model {range = Just range}
  Answered ticket answer time -> case Map.lookup ticket model.out of
    -- A read of a reader or a calendar before: its turn is free again.
    Nothing
      | Map.member ticket model.dropped -> settle model {dropped = Map.delete ticket model.dropped}
      | otherwise -> (model, [])
    Just asked ->
      let freed = model {out = Map.delete ticket model.out, present = time <|> model.present}
       in settle $
            if listedVersion freed.input asked.page == Just asked.version
              then freed {reads = Map.insert asked.page Read {version = asked.version, date = asked.date, entries = answer} freed.reads}
              else freed
  Retry ->
    let failed = Set.fromList [l.page | (_, l) <- failedListed model]
     in settle model {reads = Map.withoutKeys model.reads failed}
  Clock which time -> case which of
    Nothing -> settle model {present = Just time}
    -- The time read after the wake out: the wake is over.
    Just ticket
      | ((\w -> w.ticket) <$> model.wake) == Just ticket -> settle model {present = Just time, wake = Nothing}
      | otherwise -> (model, [])
  -- The wake's pause is over: the time is read again. A wake stopped since
  -- reads nothing.
  Woke ticket
    | ((\w -> w.ticket) <$> model.wake) == Just ticket -> (model, [ReadClock ticket])
    | otherwise -> (model, [])
  Unclocked -> (model, [])

-- | The model after a step, with the reads it sends, the entries it tells
-- the month when they or the range shown changed, and the wake for the
-- next moment a task of the range shown turns missed, when that moment
-- changed.
settle :: Model -> (Model, [Effect])
settle model =
  let (filled, sent) = fill model
      entries = drawnOf filled
      (woken, wakes) = rewake filled {drawn = entries, drawnFor = filled.range}
   in (woken, [Draw r entries | Just r <- [filled.range], (entries, filled.range) /= (model.drawn, model.drawnFor)] <> sent <> wakes)

-- | The wake for the next moment a task of the range shown turns missed,
-- by the present time last read: made when that moment differs from the
-- one of the wake out, which is stopped; none when no task can turn
-- missed, or no time was read.
rewake :: Model -> (Model, [Effect])
rewake model = case (model.present, model.present >>= \now -> nextMissed now [(d, e) | (d, _, e) <- shownEntries model]) of
  (Just now, Just at)
    | ((\w -> w.at) <$> model.wake) == Just at -> (model, [])
    | otherwise ->
        let Ticket n = model.next
         in ( model {next = Ticket (n + 1), wake = Just Wake {ticket = model.next, at}}
            , [StopWake | isJust model.wake] <> [WakeAt model.next at (min longestPause (diffLocalTime at now))]
            )
  _ -> (model {wake = Nothing}, [StopWake | isJust model.wake])

-- | The entries the month shows: of the days in the range shown whose
-- pages were read, in the order of the days and of each page's text, those
-- the view shows ('shownIn'), each with its date and its place among all
-- the entries of its page. A read kept from an older version of the page
-- is shown until the newer one answers, under the date it was read for
-- only.
shownEntries :: Model -> [(Day, Int, DayEntry)]
shownEntries model =
  [ (d, place, e)
  | Just range <- [model.range]
  , (d, l) <- Map.toAscList model.input.days
  , inRange range d
  , Just r <- [Map.lookup l.page model.reads]
  , r.date == d
  , Right es <- [r.entries]
  , (place, e) <- zip [0 ..] es
  , shownIn range.view e
  ]

-- | Whether a view shows an entry: the month its highlighted entries only,
-- the weeks and the day every entry. The month draws what it is told
-- ('Draw'), so this is the one place of the rule.
shownIn :: View -> DayEntry -> Bool
shownIn view e = case view of
  Month -> e.highlight
  _ -> True

-- | The earliest moment after @now@ at which one of these entries, of
-- several days, turns missed: the earliest of each entry's next change, as
-- a day's page has it ("Wiki.Core.Markdown.Day"'s 'nextChange': a task's
-- deadline still to come, from which on it is missed).
nextMissed :: LocalTime -> [(Day, DayEntry)] -> Maybe LocalTime
nextMissed now entries = minimumMay [at | (d, e) <- entries, Just at <- [nextChange d now [e]]]

-- | Send the reads wanted, in the order of the days, while fewer than
-- 'outAtOnce' are in flight (out, or dropped and not answered yet): of
-- each day in the range shown whose page is not in flight and has not
-- been read at the version listed.
fill :: Model -> (Model, [Effect])
fill model = case model.range of
  Nothing -> (model, [])
  Just range ->
    let busy = Set.fromList (map (\a -> a.page) (Map.elems model.out) <> Map.elems model.dropped)
        wanted =
          [ (d, l)
          | (d, l) <- Map.toAscList model.input.days
          , inRange range d
          , not (Set.member l.page busy)
          , ((\r -> r.version) <$> Map.lookup l.page model.reads) /= Just l.version
          ]
     in foldl' send (model, []) (take (outAtOnce - Map.size model.out - Map.size model.dropped) wanted)
  where
    send (m, effects) (d, l) =
      let Ticket n = m.next
       in (m {next = Ticket (n + 1), out = Map.insert m.next Asked {page = l.page, version = l.version, date = d} m.out}, effects <> [ReadDay m.next l.page d])

-- | The version the input lists a page at, if the page is one of its days.
listedVersion :: Input -> PageId -> Maybe Version
listedVersion input page = head [l.version | l <- Map.elems input.days, l.page == page]

-- | The entries the month shows ('shownEntries'), as it draws them, with
-- the tasks missed at the present time.
drawnOf :: Model -> [Entry]
drawnOf model =
  [ Entry {date = d, place, time = e.time, label = e.label, highlight = e.highlight, task = e.task, missed = maybe False (\now -> missed d now e) model.present}
  | (d, place, e) <- shownEntries model
  ]

-- | Whether a day is in a range.
inRange :: Range -> Day -> Bool
inRange range d = range.start <= d && d < range.end

-- | The days in the range shown whose page's read failed at the version
-- listed, with their pages: what "Try again" reads again ('Retry').
failedListed :: Model -> [(Day, Listed)]
failedListed model =
  [ (d, l)
  | Just range <- [model.range]
  , (d, l) <- Map.toAscList model.input.days
  , inRange range d
  , Just Read {version, entries = Left _} <- [Map.lookup l.page model.reads]
  , version == l.version
  ]

-- | The days in the range shown whose entries could not be read, for the
-- line under the month that says so.
failedInRange :: Model -> [Day]
failedInRange = map fst . failedListed

-- | The longest text of a day's page the calendar parses, in characters.
-- The parser takes about 4 ms a kilobyte in the browser, during which the
-- page does not respond: a longer page is not read for its entries.
longestDay :: Int
longestDay = 64 * 1024

-- | The entries of a day's page read for a date, from its title and text:
-- none, and the reason, when its title names that date no more (the page
-- was renamed since the calendar's list of pages was read: its entries are
-- not of that day; the line under the month counts it until the list is
-- read again); else its entries ('entriesOf').
entriesOfDay :: Day -> Text -> Text -> Either Text [DayEntry]
entriesOfDay day title body
  | dayOfTitle title /= Just day = Left "The day's page has another title now."
  | otherwise = entriesOf body

-- | The entries of a day's page, from its text: those of its day's lists
-- ('pageDayEntries'). A text longer than 'longestDay' is not parsed.
entriesOf :: Text -> Either Text [DayEntry]
entriesOf body
  | T.length body > longestDay = Left "The day's page is too long to read for the calendar."
  | otherwise = bimap (const "The day's page could not be read.") pageDayEntries (parseMarkdown body)
