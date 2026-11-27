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
--   drawn until the newer one answers.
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
--   then matches no read.
-- * The month is told the entries of every page read ('Draw'), each time
--   they change, with the tasks missed at the present time
--   ('Wiki.Core.Markdown.Day.missed'). The month itself shows those of the
--   range it shows, and in the month view the highlighted ones only.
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
  , initial
  , outAtOnce
  , inRange
  , failedInRange

    -- * The step
  , Event (..)
  , Effect (..)
  , step

    -- * A day's page read
  , entriesOf
  , longestDay
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, LocalTime, UTCTime)
import Protolude hiding (Read)
import Wiki.Core.Id (PageId)
import Wiki.Core.Markdown.Ast (parseMarkdown)
import Wiki.Core.Markdown.Day (DayEntry (..), EntryTime, missed, pageDayEntries)

-- | 'Version' is the version of a page a read was asked for: the time of
-- the page's latest version, as the list of the space's pages gives it.
-- Every save of a page gives it a time later than the one before, on
-- both backends and in an encrypted space, so two versions of a page never
-- share one. It is compared for equality only: a different version is a
-- reason to read the page again, whichever of the two is later.
newtype Version = Version UTCTime
  deriving stock (Eq, Show)

-- | 'Ticket' is the number of one read: its answer comes back with it. No
-- two reads of one surface get the same ticket.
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
-- reader's session (the shell's number of it), the calendar's page, its
-- days (for each date, the first page under the calendar titled with it,
-- the page a click on the date opens), and the present time in the
-- reader's time zone, which the page view reads once a minute ('Nothing'
-- before it first reads it).
data Input = Input
  { reader :: Int
  , calendar :: PageId
  , days :: Map Day Listed
  , present :: Maybe LocalTime
  }
  deriving stock (Eq, Show)

-- | 'Read' is what a read of a day's page gave: the version it was asked
-- for, and the page's entries, or why they could not be read.
data Read = Read
  { version :: Version
  , entries :: Either Text [DayEntry]
  }
  deriving stock (Eq, Show)

-- | 'Asked' is a read out: the page, and the version it was asked for.
data Asked = Asked
  { page :: PageId
  , version :: Version
  }
  deriving stock (Eq, Show)

-- | 'Entry' is an entry as the month draws it: its date, its time, its
-- label, whether it is highlighted, its task box, and whether it is a
-- missed task.
data Entry = Entry
  { date :: Day
  , time :: EntryTime
  , label :: Text
  , highlight :: Bool
  , task :: Maybe Bool
  , missed :: Bool
  }
  deriving stock (Eq, Show)

-- | 'Model' is what the machine knows: the input; the range the month
-- shows, once it has told one; what was read, by page; the reads out, by
-- ticket; the next read's ticket; and the entries the month was last told
-- to draw.
data Model = Model
  { input :: Input
  , range :: Maybe Range
  , reads :: Map PageId Read
  , out :: Map Ticket Asked
  , next :: Ticket
  , drawn :: [Entry]
  }
  deriving stock (Eq, Show)

-- | The model of a surface that has read nothing, and whose month has not
-- been drawn.
initial :: Input -> Model
initial input = Model {input, range = Nothing, reads = mempty, out = mempty, next = Ticket 0, drawn = []}

-- | How many reads are out at most. A month shows six weeks, so up to 42
-- days with a page; one read at a time would wait for 42 answers in turn.
-- Four overlap the waits for the network, and keep a reader who pages
-- quickly from leaving many reads behind.
outAtOnce :: Int
outAtOnce = 4

data Event
  = -- | The surface's input, as it is now. Told at every render; one equal
    -- to the input before changes nothing.
    Inputs Input
  | -- | The month was drawn with this range: first, and each time the
    -- reader pages or changes the view.
    Ranged Range
  | -- | The answer of the read with this ticket: the page's entries, or why
    -- they could not be read.
    Answered Ticket (Either Text [DayEntry])
  | -- | The reader asked to try the failed reads again.
    Retry
  deriving stock (Eq, Show)

data Effect
  = -- | Read the day's page with this id, under this ticket, and parse it
    -- ('entriesOf'): its answer is 'Answered'.
    ReadDay Ticket PageId
  | -- | Tell the month to draw these entries, in the place of those it
    -- drew.
    Draw [Entry]
  deriving stock (Eq, Show)

step :: Event -> Model -> (Model, [Effect])
step event model = case event of
  Inputs input
    | input == model.input -> (model, [])
    -- Another reader, or another calendar: nothing read or asked before
    -- is theirs.
    | input.reader /= model.input.reader || input.calendar /= model.input.calendar ->
        settle model {input, reads = mempty, out = mempty}
    -- What was read stays, of pages no longer among the days too: such a
    -- page that comes back at the same version is not read again. A page
    -- listed at another version is read again.
    | otherwise -> settle model {input}
  Ranged range
    | Just range == model.range -> (model, [])
    | otherwise -> settle model {range = Just range}
  Answered ticket answer -> case Map.lookup ticket model.out of
    Nothing -> (model, [])
    Just asked ->
      let freed = model {out = Map.delete ticket model.out}
       in settle $
            if listedVersion freed.input asked.page == Just asked.version
              then freed {reads = Map.insert asked.page Read {version = asked.version, entries = answer} freed.reads}
              else freed
  Retry ->
    let failed = Set.fromList [l.page | (_, l) <- failedListed model]
     in settle model {reads = Map.withoutKeys model.reads failed}

-- | The model after a step, with the reads it sends and the entries it
-- tells the month, when they changed.
settle :: Model -> (Model, [Effect])
settle model =
  let (filled, sent) = fill model
      entries = drawnOf filled
   in (filled {drawn = entries}, [Draw entries | entries /= model.drawn] <> sent)

-- | Send the reads wanted, in the order of the days, while fewer than
-- 'outAtOnce' are out: of each day in the range shown whose page is not
-- out and has not been read at the version listed.
fill :: Model -> (Model, [Effect])
fill model = case model.range of
  Nothing -> (model, [])
  Just range ->
    let busy = Set.fromList (map (\a -> a.page) (Map.elems model.out))
        wanted =
          [ l
          | (d, l) <- Map.toAscList model.input.days
          , inRange range d
          , not (Set.member l.page busy)
          , ((\r -> r.version) <$> Map.lookup l.page model.reads) /= Just l.version
          ]
     in foldl' send (model, []) (take (outAtOnce - Map.size model.out) wanted)
  where
    send (m, effects) l =
      let Ticket n = m.next
       in (m {next = Ticket (n + 1), out = Map.insert m.next Asked {page = l.page, version = l.version} m.out}, effects <> [ReadDay m.next l.page])

-- | The version the input lists a page at, if the page is one of its days.
listedVersion :: Input -> PageId -> Maybe Version
listedVersion input page = head [l.version | l <- Map.elems input.days, l.page == page]

-- | The entries of every day whose page was read, in the order of the
-- days and of each page's text, with the tasks missed at the present time.
-- A read kept from an older version of the page is drawn until the newer
-- one answers.
drawnOf :: Model -> [Entry]
drawnOf model =
  [ Entry {date = d, time = e.time, label = e.label, highlight = e.highlight, task = e.task, missed = maybe False (\now -> missed d now e) model.input.present}
  | (d, l) <- Map.toAscList model.input.days
  , Just r <- [Map.lookup l.page model.reads]
  , Right es <- [r.entries]
  , e <- es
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

-- | The entries of a day's page, from its text: those of its day's lists
-- ('pageDayEntries'). A text longer than 'longestDay' is not parsed.
entriesOf :: Text -> Either Text [DayEntry]
entriesOf body
  | T.length body > longestDay = Left "The day's page is too long to read for the calendar."
  | otherwise = bimap (const "The day's page could not be read.") pageDayEntries (parseMarkdown body)
