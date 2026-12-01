-- | The budget sheet's reads of its months' pages, as a machine: a pure
-- 'step' over 'Event's, which the sheet's surface ("Wiki.App.Plugin.Budget")
-- runs and whose 'Effect's it carries out. Nothing of Halogen is imported
-- here, so the rules are tested over any order of events and answers
-- ("Test.BudgetMachine").
--
-- A sheet's months are the pages directly under it titled with a month
-- ("Wiki.Core.Budget.Sums"'s 'monthOfTitle'), each holding a table of
-- expenses ("Wiki.Core.Budget"). Two pages of one title are both a month's
-- (two readers made the month's first page at once), and both are read.
-- The surface reads a month's page through the host, which gives the
-- page's text as the page view gets it, decrypted in an encrypted space,
-- and parses it in the read's work ('monthOfPage'). The machine decides
-- which page is read and when, and keeps what was read.
--
-- The rules:
--
-- * The sheet shows one period: the week, the month or the year of today
--   ('View', 'Wiki.Core.Budget.Sums.periodOf'). Today is the day last read
--   from the reader's clock: when the surface starts ('Clock'), and with
--   each change of its input or of the view, in the event that tells the
--   change ('Inputs', 'Viewed'). So the step that takes a new input or
--   view takes the day as it is then too, and asks its reads under both:
--   no read is asked under the input or the period before. Before the day
--   is read, there is no period and nothing is read: the page the server
--   renders ahead of the program has no clock.
-- * A month's page is read only while its month is one the period covers
--   ('Wiki.Core.Budget.Sums.monthsOf'), so a change of view asks only the
--   months it covers that are not read yet.
-- * What was read is kept by page, with the address the page was read
--   at, the version of the page, the month and the sheet's settings it was
--   read under: the settings decide how a row is read (an amount followed
--   by the sheet's currency code). A read is made at the page's address
--   ('Address'), and a page moved keeps its version: a read made at the
--   address the page left fails, and says nothing of the page. A read is
--   held, and shown, only while all four are those the input lists now
--   ('held'); a page listed at another address, at another version, under
--   another title, or under changed settings is read again, and until its
--   answer it is being read.
-- * What is kept is of what the input lists now. In the step that takes
--   an input, a read kept of a page the input lists otherwise (at another
--   address, month or version, or under other settings), or not at all,
--   is forgotten, whatever its answer. So a page listed again as it was
--   before is read again, and no answer from an earlier listing is shown.
--   The price is one more read when a page leaves the list and comes
--   back.
-- * At most 'outAtOnce' reads are out, and never two of one page: a page
--   whose address or version changes while its read is out is read again
--   once that read answers.
-- * An answer is matched to its read by its 'Ticket', and kept only if
--   the input still lists the page at the address, month and version it
--   was asked for, under the same settings. Any other answer is dropped,
--   and the page is read again if the period still covers it.
-- * A read is of what was listed when it was asked. In the step that
--   takes an input, a read out whose page the input lists otherwise (at
--   another address, month or version, or under other settings) or not
--   at all is dropped ('dropped'): it still counts among the reads in
--   flight, and its answer is never kept, even if a later input lists the
--   page as asked again. A page that moves away and back between two
--   inputs, with no input told while it was away, cannot be told from a
--   page that never moved: a read that failed while it was away is kept,
--   until "Try again".
-- * A read that failed is kept as failed, and the page is not read again
--   at the same version, until the reader asks to try again ('Retry'), or
--   an input lists the page otherwise.
-- * A change of the reader or of the sheet empties what was read and what
--   is out, in the step that takes it ('Inputs'). Those reads are still in
--   flight, though: until they answer they count among the 'outAtOnce',
--   and their pages are not read again ('dropped').
-- * Versions are compared for equality only, never by their order in
--   time.
module Wiki.App.Plugin.Budget.Machine
  ( -- * The model
    Model (..)
  , Input (..)
  , Listed (..)
  , Address (..)
  , Version (..)
  , Read (..)
  , Asked (..)
  , Ticket (..)
  , Summary (..)
  , initial
  , outAtOnce

    -- * The step
  , Event (..)
  , Effect (..)
  , step

    -- * What is shown
  , period
  , listedIn
  , MonthState (..)
  , stateOf
  , Shown (..)
  , shown

    -- * A month's page read
  , monthOfPage
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (Day, UTCTime)
import Protolude hiding (Read)
import Wiki.Core.Budget (Expense (..), Month (..), Row (..), Settings (..), YearMonth, monthName, readMonth)
import Wiki.Core.Budget.Sums (Period, SortBy (..), Sums, View (..), inPeriod, monthOfTitle, monthsOf, periodOf, sortedBy, sums)
import Wiki.Core.Id (PageId)

-- | 'Version' is the version of a page a read was asked for: the time of
-- the page's latest version, as the list of the space's pages gives it.
-- It is compared for equality only: a different version is a reason to
-- read the page again, whichever of the two is later.
newtype Version = Version UTCTime
  deriving stock (Eq, Show)

-- | 'Address' is where a month's page is read: the address of its page,
-- as the sheet's input gives it. The surface reads a page at its address,
-- not by its id, so a read made before the page moved fails, or finds
-- another page there. A move does not change the page's 'Version'. The
-- machine only compares two addresses for equality.
newtype Address = Address Text
  deriving stock (Eq, Show)

-- | 'Ticket' is the number of one read: its answer comes back with it. No
-- two reads of one surface get the same ticket.
newtype Ticket = Ticket Int
  deriving stock (Eq, Ord, Show)

-- | 'Listed' is a month's page as the sheet's input lists it: its id, its
-- address, the month its title names, and the version the list gives it.
data Listed = Listed
  { page :: PageId
  , address :: Address
  , month :: YearMonth
  , version :: Version
  }
  deriving stock (Eq, Show)

-- | 'Input' is what the surface tells the machine of its input: the
-- reader's session (the shell's number of it), the sheet's page, its
-- months' pages in the space's order, and the settings read from the
-- sheet's text.
data Input = Input
  { reader :: Int
  , sheet :: PageId
  , months :: [Listed]
  , settings :: Settings
  }
  deriving stock (Eq, Show)

-- | 'Read' is what a read of a month's page gave: the address it was
-- read at, the month, the version and the settings it was read for, and
-- the page's table, or why it could not be read.
data Read = Read
  { address :: Address
  , month :: YearMonth
  , version :: Version
  , settings :: Settings
  , answer :: Either Text Month
  }
  deriving stock (Eq, Show)

-- | 'Asked' is a read out: the page, and the address, month, version and
-- settings it was asked for.
data Asked = Asked
  { page :: PageId
  , address :: Address
  , month :: YearMonth
  , version :: Version
  , settings :: Settings
  }
  deriving stock (Eq, Show)

-- | 'Summary' is what the summary sums apart: the categories, or the
-- stretches of the period (the days of a week, the weeks of a month, the
-- months of a year).
data Summary = PerCategory | PerStretch
  deriving stock (Eq, Show, Enum, Bounded)

-- | 'Model' is what the machine knows: the input; today, as last read
-- from the reader's clock ('Nothing' before the first read, and always
-- where there is no clock); the view, the order and the summary the
-- reader chose; what was read, by page; the reads out, by ticket; the
-- reads dropped and still out ('dropped'); and the next
-- ticket.
data Model = Model
  { input :: Input
  , today :: Maybe Day
  , view :: View
  , sortBy :: SortBy
  , summary :: Summary
  , reads :: Map PageId Read
  , out :: Map Ticket Asked
  , dropped :: Map Ticket PageId
  -- ^ The reads asked for a reader or a sheet before this one, or of a
  -- page an input has listed otherwise since, by ticket, with their pages,
  -- until they answer. They are still in flight, so
  -- they count among the 'outAtOnce' reads out, and a page of theirs is
  -- not read again until it answers; their answers are dropped.
  , next :: Ticket
  }
  deriving stock (Eq, Show)

-- | The model of a surface that has read nothing and knows no day yet: the
-- month, listed by date, summed per category.
initial :: Input -> Model
initial input = Model {input, today = Nothing, view = MonthView, sortBy = ByDate, summary = PerCategory, reads = mempty, out = mempty, dropped = mempty, next = Ticket 0}

-- | How many reads are out at most. A year reads up to twelve months, more
-- where a month has two pages; four overlap the waits for the network, as
-- the calendar's reads do.
outAtOnce :: Int
outAtOnce = 4

data Event
  = -- | The surface's input, as it is now, and today, read from the
    -- reader's clock just before ('Nothing' where there is no clock). Told
    -- at every change of the input; one equal to the input before, on the
    -- same day, changes nothing.
    Inputs Input (Maybe Day)
  | -- | Today, read from the reader's clock when the surface starts.
    Clock Day
  | -- | The reader chose a view; and today, read from the reader's clock
    -- just before ('Nothing' where there is no clock).
    Viewed View (Maybe Day)
  | -- | The reader chose an order.
    Sorted SortBy
  | -- | The reader chose what the summary sums apart.
    Summed Summary
  | -- | The answer of the read with this ticket: the page's table, or why
    -- it could not be read.
    Answered Ticket (Either Text Month)
  | -- | The reader asked to try the failed reads again.
    Retry
  deriving stock (Eq, Show)

data Effect
  = -- | Read the month's page with this id, under this ticket, for this
    -- month, and parse it under these settings ('monthOfPage'): its answer
    -- is 'Answered'.
    ReadMonth Ticket PageId YearMonth Settings
  deriving stock (Eq, Show)

step :: Event -> Model -> (Model, [Effect])
step event model = case event of
  Inputs input day
    | input == model.input && dated.today == model.today -> (model, [])
    -- Another reader, or another sheet: nothing read or asked before is
    -- theirs. The reads out are dropped, but still in flight.
    | input.reader /= model.input.reader || input.sheet /= model.input.sheet ->
        fill dated {input, reads = mempty, out = mempty, dropped = model.dropped <> map (\a -> a.page) model.out}
    -- A read, kept or out, is of the page as it was listed when it was
    -- asked. One whose page the new input lists otherwise, or not at all,
    -- is of another listing: a read kept is forgotten, and a read out is
    -- dropped. Either may tell of the page as it was listed before, even
    -- if a later input lists the page as asked again.
    | otherwise ->
        let (still, obsolete) = Map.partition (asListed input) model.out
         in fill
              dated
                { input
                , reads = Map.filterWithKey (readListed input) model.reads
                , out = still
                , dropped = model.dropped <> map (\a -> a.page) obsolete
                }
    where
      dated = onDay day model
  Clock day
    | Just day == model.today -> (model, [])
    | otherwise -> fill model {today = Just day}
  Viewed view day
    | view == model.view && dated.today == model.today -> (model, [])
    | otherwise -> fill dated {view}
    where
      dated = onDay day model
  Sorted by -> (model {sortBy = by}, [])
  Summed summary -> (model {summary}, [])
  Answered ticket answer -> case Map.lookup ticket model.out of
    -- A read of a reader or a sheet before: its turn is free again.
    Nothing
      | Map.member ticket model.dropped -> fill model {dropped = Map.delete ticket model.dropped}
      | otherwise -> (model, [])
    Just asked ->
      let freed = model {out = Map.delete ticket model.out}
       in fill $
            if asListed freed.input asked
              then freed {reads = Map.insert asked.page Read {address = asked.address, month = asked.month, version = asked.version, settings = asked.settings, answer} freed.reads}
              else freed
  Retry ->
    let failed = Set.fromList [l.page | (l, Failed _) <- map (\l -> (l, stateOf model l)) (listedIn model)]
     in fill model {reads = Map.withoutKeys model.reads failed}

-- | Whether an input lists a page as a read kept of it was made for: at
-- the same address, month and version, under the same settings.
readListed :: Input -> PageId -> Read -> Bool
readListed input page r =
  r.settings == input.settings
    && any (\l -> l.page == page && l.address == r.address && l.month == r.month && l.version == r.version) input.months

-- | Whether an input lists a read's page as the read was asked for: at
-- the same address, month and version, under the same settings.
asListed :: Input -> Asked -> Bool
asListed input asked =
  asked.settings == input.settings
    && any (\l -> l.page == asked.page && l.address == asked.address && l.month == asked.month && l.version == asked.version) input.months

-- | The model on the day read with an event, if one was read: without a
-- clock, today stays unknown.
onDay :: Maybe Day -> Model -> Model
onDay day model = model {today = day <|> model.today}

-- | Send the reads wanted, in the order of the months and of the space's
-- list, while fewer than 'outAtOnce' are in flight (out, or dropped and not
-- answered yet): of each page of a month the period covers that is not in
-- flight and not held ('held').
fill :: Model -> (Model, [Effect])
fill model =
  let busy = Set.fromList (map (\a -> a.page) (Map.elems model.out) <> Map.elems model.dropped)
      wanted = [l | l <- listedIn model, not (Set.member l.page busy), isNothing (held model l)]
   in foldl' send (model, []) (take (outAtOnce - Map.size model.out - Map.size model.dropped) wanted)
  where
    send (m, effects) l =
      let Ticket n = m.next
          asked = Asked {page = l.page, address = l.address, month = l.month, version = l.version, settings = m.input.settings}
       in (m {next = Ticket (n + 1), out = Map.insert m.next asked m.out}, effects <> [ReadMonth m.next l.page l.month m.input.settings])

-- | The period shown: the view's around today, once today is known.
period :: Model -> Maybe Period
period model = periodOf model.view <$> model.today

-- | The pages of the months the period covers, in the order of the
-- months, and of the space's list within a month. None before today is
-- known.
listedIn :: Model -> [Listed]
listedIn model = case period model of
  Nothing -> []
  Just p -> [l | m <- monthsOf p, l <- model.input.months, l.month == m]

-- | The read kept of a listed page, when it is of the address, the
-- version and the month listed, under the sheet's settings of now.
held :: Model -> Listed -> Maybe Read
held model l = case Map.lookup l.page model.reads of
  Just r | r.address == l.address, r.version == l.version, r.month == l.month, r.settings == model.input.settings -> Just r
  _ -> Nothing

-- | 'MonthState' is what the sheet shows of a month's page: its table, why
-- it could not be read, or that it is being read (asked, or waiting for a
-- turn among the reads out).
data MonthState = Got Month | Failed Text | Reading
  deriving stock (Eq, Show)

-- | What the sheet shows of a listed page: what is held of it, else that
-- it is being read. A read of another version is never shown.
stateOf :: Model -> Listed -> MonthState
stateOf model l = case (\r -> r.answer) <$> held model l of
  Just (Right m) -> Got m
  Just (Left why) -> Failed why
  Nothing -> Reading

-- | 'Shown' is what the sheet shows of its period: the period; each page
-- of its months with what is shown of it; the rows to list, in the order
-- chosen, each with its page (the readable rows dated in the period, and
-- every row that cannot be read of the pages read, last); the lines
-- outside each page's table that look like rows; the pages read that hold
-- no table of expenses ('Wiki.Core.Budget.Month''s @table@ is 'Nothing':
-- no table, or one whose header misses a column's name), whose rows, if
-- any, are not counted; the sums, once no page is being read ('Nothing'
-- while one is); the pages that could not be read, whose expenses the sums
-- leave out; and the months that have more than one page.
data Shown = Shown
  { period :: Period
  , pages :: [(Listed, MonthState)]
  , rows :: [(Listed, Row)]
  , outside :: [(Listed, (Int, Text))]
  , noTable :: [Listed]
  , sums :: Maybe Sums
  , failed :: [(Listed, Text)]
  , doubled :: [(YearMonth, [Listed])]
  }
  deriving stock (Eq, Show)

-- | What the sheet shows, once today is known.
shown :: Model -> Maybe Shown
shown model = do
  p <- period model
  let pages = [(l, stateOf model l) | l <- listedIn model]
      got = [(l, m) | (l, Got m) <- pages]
      settings = model.input.settings
      listedRows = [(l, r) | (l, m) <- got, r <- m.rows, either (const True) (\e -> inPeriod p e.day) r.reading]
  pure
    Shown
      { period = p
      , pages
      , rows = sortedBy settings model.sortBy (\(_, r) -> r.reading) listedRows
      , outside = [(l, o) | (l, m) <- got, o <- m.outside]
      , noTable = [l | (l, m) <- got, isNothing m.table]
      , sums = if any (\(_, s) -> s == Reading) pages then Nothing else Just (sums settings p [r.reading | (_, r) <- listedRows])
      , failed = [(l, why) | (l, Failed why) <- pages]
      , doubled = [(m, ls) | m <- monthsOf p, let ls = [l | l <- model.input.months, l.month == m], length ls > 1]
      }

-- | A month's page read for a month, from its title and text: none, and
-- the reason, when its title names that month no more (the page was
-- renamed since the sheet's list of pages was read); else its table, read
-- under the sheet's settings ("Wiki.Core.Budget"'s 'readMonth').
monthOfPage :: Settings -> YearMonth -> Text -> Text -> Either Text Month
monthOfPage settings m title body
  | monthOfTitle title /= Just m = Left (monthName m <> "'s page has another title now.")
  | otherwise = readMonth settings m body
