-- | The budget sheet's reads of its months' pages, as a machine: a pure
-- 'step' over 'Event's, which the sheet's surface ("Wiki.App.Plugin.Budget")
-- runs and whose 'Effect's it carries out. Nothing of Halogen is imported
-- here, so the rules are tested over any order of events and answers
-- ("Test.BudgetMachine").
--
-- A sheet's months are the pages directly under it titled with a month
-- ("Wiki.Plugin.Budget.Sums"'s 'monthOfTitle'), each holding a table of
-- expenses ("Wiki.Plugin.Budget.Format"). Two pages of one title are both a month's
-- (two readers made the month's first page at once), and both are read.
-- The surface reads a month's page through the host, which gives the
-- page's text as the page view gets it, decrypted in an encrypted space,
-- and parses it in the read's work ('monthOfPage'). The machine decides
-- which page is read and when, and keeps what was read.
--
-- The rules:
--
-- * The sheet shows one period: the week, the month or the year of today
--   ('View', 'Wiki.Plugin.Budget.Sums.periodOf'). Today is the day last read
--   from the reader's clock: when the surface starts ('Clock'), and with
--   each change of its input or of the view, in the event that tells the
--   change ('Inputs', 'Viewed'). So the step that takes a new input or
--   view takes the day as it is then too, and asks its reads under both:
--   no read is asked under the input or the period before. Before the day
--   is read, there is no period and nothing is read: the page the server
--   renders ahead of the program has no clock.
-- * A month's page is read only while its month is one the period covers
--   ('Wiki.Plugin.Budget.Sums.monthsOf'), so a change of view asks only the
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
-- * What is kept is of what is listed now: the input's list, in which
--   the version of a page a write made is the write's until the input
--   says something new of the page, and a page a write made that the
--   input does not list yet is listed as the write's answer gave it (the
--   writes' rules, below). In the step that takes an
--   input, a read kept of a page listed otherwise (at another address,
--   month or version, or under other settings), or not at all, is
--   forgotten, whatever its answer. So a page listed again as it was
--   before is read again, and no answer from an earlier listing is shown;
--   and a page just made, which the input does not list yet, keeps its
--   read. The price is one more read when a page leaves the list and
--   comes back.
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
--
-- The machine also runs the expenses the reader adds ('Submitted'). Each
-- is written by the host, which appends it to the first page of its
-- month under the sheet, or makes that page ("Wiki.App.Plugin"'s
-- @PageWrite@). The rules of the writes:
--
-- * The expenses are kept in the order asked, each with a 'WriteTicket':
--   waiting for its turn, out, made, or refused with why ('Adding').
-- * One write is out at a time, whatever page it writes, and the next is
--   sent when the one out answers, whatever its answer. So two writes of
--   one month's page are never out together. A write out for a reader or
--   a sheet before still holds the turn until it answers ('writeAway').
-- * A write made answers the page written, its address, its new version,
--   and what the surface reads it through (@c@). A write never moves a
--   page, so the answer tells of the page's version, and of the page
--   itself while the input does not list it. Where the input lists the
--   page, its address and its month are the input's, always: the page may
--   have moved between the write and its answer. Its version is the
--   write's ('made') until the input says something new of the page. A
--   page the input does not list is listed as the answer gave it until
--   the input lists it. The read kept of the page is dropped, and a read
--   of it out is moved among the dropped reads, so that the page is read
--   again, once, after the write ('Added'). A page made that is deleted
--   before any input lists it stays so: an input without it says nothing
--   new of it. Its read is shown until a later read of it fails.
-- * An expense made stays among those being added until a read of its
--   page asked after the write is kept, or until the period shown does
--   not cover its page's month (no read of it would come). The rows shown
--   then come from the page.
-- * A refused expense stays, with why, until the reader tries it again
--   (the same expense, under a new ticket, at the end of the queue) or
--   discards it.
-- * An expense whose write's answer did not arrive ('Unconfirmed') may be
--   on its page. It stays, with what happened, until the reader adds it
--   again or discards it, as a refused one does; the machine never sends
--   it again by itself. The pages listed for its month are read again, as
--   after a write made: the read kept of each is dropped, and a read of it
--   out is moved among the dropped reads. The write may have made a page
--   that is not listed: none may be listed for the month, or the page
--   listed may have been deleted before the write made another. So the
--   host is asked to list the pages again ('ListAgain'), whatever is
--   listed. A read of the page never takes the expense out: a row equal
--   to it may be another expense, since two equal expenses are allowed.
--   For the state told, it counts with the refused ones ('WritesNow''s
--   @notAdded@).
-- * A change of the reader or of the sheet forgets every expense, the
--   waiting ones unsent, in the step that takes it. The answer of a write
--   out for the reader before changes nothing but the turn: the write
--   cannot be recalled.
-- * Each change of 'writesNow' is told ('TellWrites'): the counts of the
--   write out, of those waiting unsent, and of those refused or
--   unconfirmed, each a fact of its own. The step that forgets expenses
--   not made, for another reader or sheet, tells 'TellDropped' in its
--   place. The host is asked
--   to list the pages again ('ListAgain'), after every other effect of the
--   step, by an add made whose page the input does not list, by a write
--   answered whose page the input lists at another address than the
--   answer's (a correction that wrote nothing included), and by every
--   unconfirmed add.
--   The list has no answer of its own: it comes back as a new input. A
--   list that fails changes nothing, and the machine does not ask again.
--
-- The machine also runs the corrections and the deletes of an expense
-- the reader makes from the list ('Saved', 'Confirmed'). Each is a write
-- of the host's too, of exactly the row's page ("Wiki.App.Plugin"'s
-- @Exactly@), in the same queue as the expenses added: one write out at a
-- time, in the order asked, whatever its kind ('Change'). The rules:
--
-- 1. /Which row, and which text./ The row the reader opens ('EditOpened',
--    'DeleteAsked') is taken from the read kept of its page in the step
--    that takes the click: the row must be shown then, readable, from a
--    read held now. Never by its place in the sorted list. The open row
--    ('RowRef') keeps the read it came from: the page's id, the month,
--    the page's text and the version the read gave with it, the sheet's
--    settings the text was read under, and the row's key
--    ("Wiki.Plugin.Budget.Format"'s @RowKey@: its exact line, the number of equal
--    rows before it, the number of equal rows in the table). A correction
--    or a delete is made on that version of the page, whose text is that
--    text, under those settings, or not at all (the host's @ExactlyAt@,
--    'rowChange'): equal values are not identity, nor is equal text, and
--    inside that text the key finds the line exactly. One
--    row is open at a time ('open'): a click on another closes the first.
--    The open row closes, and the surface says why ('notice',
--    'closeOpen'), when the read kept of its page is not the one it was
--    opened on: another text or version, the sheet's settings changed, the page
--    read under another title (renamed), or the page no longer among the
--    sheet's months for that month (deleted, moved away, renamed). It
--    closes without a word when
--    the period shown no longer holds its day (the reader chose another
--    view, or the day moved on), and at a change of the reader or the
--    sheet. While its page is being read again, or after a read of it
--    that failed, it stays open. The notice stays until the reader opens
--    a row, or closes or saves the open one, or another reader or sheet
--    comes.
-- 2. /The reader's own writes./ Every write of a page changes, or may
--    change, its text, and a correction bound to the text before would be
--    refused. So Edit and Delete are offered on a page's rows
--    ('editable') only while no write of that page, an add included,
--    waits, is out, is made and its page not read since, or is refused
--    and shown ('writePages': an add holds the pages listed for its month
--    until its answer names the page it wrote). Nor are they offered on
--    the page of a correction or a delete still out for a reader or a
--    sheet before ('awayPage'), and that page is read again once it
--    answers. A click on a row that is not offered is ignored in the step
--    that takes it. An unconfirmed write holds the page only until a read
--    of the page is kept: its answer drops the reads of the page. A form
--    already open when an add of its page is asked stays, and may be
--    saved: its write waits behind the add, and is refused if the add
--    changed the text; the read after the add closes the form.
-- 3. /Refusals./ A correction or a delete refused ('Refused') drops the
--    read kept of its page, and the page is read again: the refusal may
--    say the page changed since the read. "Try again" sends the same
--    write, bound to the same read, so it is offered only while the read
--    kept of the page is that read: the same text at the same version,
--    under the same settings ('mayAddAgain'). Until the page is read again, and when the
--    new read is of another text, only "Discard" is: the reader discards
--    the write and opens the row again. A step that asks to try again
--    what is not offered changes nothing.
-- 4. /When a correction or a delete leaves the list of writes./ Not when
--    the rows shown look like it: equal rows are allowed, and a deleted
--    row's equal twin would look like the delete undone. It leaves, as an
--    expense added does, once the write is made and a read of its page
--    asked after the write's answer is kept. Until then the rows shown
--    come from the reads kept; the writes are never drawn into the rows
--    or the sums ('shown' does not read them). A correction answered at
--    the version it was bound to wrote nothing (every field kept): it
--    leaves at once, and the page is not read again. Its answer still
--    gives the page's address now, and the pages are listed again when
--    the input lists the page at another address, as for a write made.
-- 5. /Lost answers./ A correction or a delete whose answer did not arrive
--    ('Unconfirmed') stays, with what happened, until the reader discards
--    it. It is never sent again, by the machine or by the reader
--    ('AddAgain' ignores it): the page, read again, shows whether it was
--    made. Its page is read again; it cannot have made a page, so the
--    pages are not listed again for it. Should its request reach the
--    server only after that read, a correction bound to that read is
--    refused, since the late write changed the text.
-- 6. /Made./ A correction or a delete made never makes a page. Its
--    answer gives the page's new version, and the page's reads are
--    dropped, only while the sheet still lists the page ('months'): a
--    page the input stopped listing before the answer stays unlisted.
-- 7. The counts told ('WritesNow') count the corrections and the deletes
--    with the expenses added.
--
-- Accepted from the start (WP5.142): text typed into an open edit form is
-- not guarded when the page is left, only writes are; moving an expense
-- to another month is a delete and an add; a row that cannot be read is
-- corrected on its page; a delete is not undone from the sheet.
module Wiki.Plugin.Budget.Machine
  ( -- * The model
    Model (..)
  , Input (..)
  , Listed (..)
  , Address (..)
  , Version (..)
  , Read (..)
  , Answer (..)
  , answerState
  , Asked (..)
  , Ticket (..)
  , Summary (..)
  , WriteTicket (..)
  , Adding (..)
  , Change (..)
  , RowRef (..)
  , Open (..)
  , Asking (..)
  , AddState (..)
  , Failure (..)
  , Made (..)
  , WritesNow (..)
  , atRest
  , initial
  , outAtOnce

    -- * The step
  , Event (..)
  , Effect (..)
  , step

    -- * What is shown
  , period
  , months
  , listedIn
  , writesNow
  , editable
  , mayAddAgain
  , monthOfWrite
  , MonthState (..)
  , stateOf
  , Shown (..)
  , shown

    -- * A month's page read
  , monthOfPage

    -- * A correction's or a delete's write
  , rowChange
  , pageChanged

    -- * Why an open row closed
  , rowGone
  , pageChangedSince
  , notThisMonth
  )
where

import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (Day, UTCTime)
import Data.Time.Calendar (DayPeriod (..))
import Protolude hiding (Read)
import Wiki.Core.Id (PageId)
import Wiki.Plugin.Budget.Format (Expense (..), Month (..), Row (..), RowKey (..), Settings (..), YearMonth, deleteRow, monthName, readMonth, replaceRow, rowKey, writeErrorText)
import Wiki.Plugin.Budget.Sums (Period, SortBy (..), Sums, View (..), inPeriod, monthOfTitle, monthsOf, periodOf, sortedBy, sums)

-- | 'Version' is the version of a page: the time of the page's latest
-- version, as the list of the space's pages gives it (a read is asked for
-- it), or as a read of the page gives it with the page's text (a
-- correction or a delete is bound to it, 'RowRef'). It is compared for
-- equality only: a different version is a reason to read the page again,
-- whichever of the two is later.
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
-- its 'Answer'.
data Read = Read
  { address :: Address
  , month :: YearMonth
  , version :: Version
  , settings :: Settings
  , answer :: Answer
  }
  deriving stock (Eq, Show)

-- | 'Answer' is what a read of a month's page answers. 'Table' is the
-- page's text, the version the read gave with it, and the table read from
-- the text. The text and the version are kept because a correction or a
-- delete is bound to them: the write is made on that version of the page,
-- whose text is that text, or not at all ('RowRef', 'rowChange'). 'Renamed' is a page that was
-- read under a title that no longer names this month, with why.
-- 'Unreadable' is a page whose text cannot be read as a month, with why.
-- 'NotRead' is a read that failed, with why. It says nothing of the page.
--
-- The failures are apart because an open row's form closes on the first
-- two, each with its own words, and stays on the third ('closeOpen'). A
-- page that was read and is not this month's readable page cannot hold
-- the text the form was opened on, since that text was read as one. A
-- read that merely failed proves nothing.
data Answer = Table Text Version Month | Renamed Text | Unreadable Text | NotRead Text
  deriving stock (Eq, Show)

-- | What the sheet shows of an answer: its table, or why there is none.
answerState :: Answer -> MonthState
answerState = \case
  Table _ _ m -> Got m
  Renamed why -> Failed why
  Unreadable why -> Failed why
  NotRead why -> Failed why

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

-- | 'WriteTicket' is the number of one write of an expense: its answer
-- comes back with it. No two writes of one surface get the same ticket.
newtype WriteTicket = WriteTicket Int
  deriving stock (Eq, Ord, Show)

-- | 'Adding' is a write the reader asked: an expense to add, a row to
-- correct or a row to delete ('Change'), with its write's ticket and where
-- its write is.
data Adding = Adding
  { ticket :: WriteTicket
  , expense :: Expense
  -- ^ The expense to add, or the row's new values for a correction, or
  -- the row's values as read for a delete: what the list of writes shows.
  , change :: Change
  , state :: AddState
  }
  deriving stock (Eq, Show)

-- | 'Change' is what a write does: add its expense to the first page of
-- its month ('Append'), write the row again with the expense's values
-- ('Replace'), or take the row out ('Remove').
data Change = Append | Replace RowRef | Remove RowRef
  deriving stock (Eq, Show)

-- | 'RowRef' names the row a correction or a delete writes, and the read
-- it was taken from. The read is kept when the reader clicks, in the same
-- step. It gives the month's page by id, the month that page was listed
-- for, the page's text, the version the read gave with that text, the
-- sheet's settings the text was read under, and the row's key
-- ("Wiki.Plugin.Budget.Format"'s 'RowKey').
--
-- The write is bound to that read: it is made on that version of the
-- page, under those settings, or refused. The host refuses another
-- version ("Wiki.App.Plugin"'s @ExactlyAt@), and 'rowChange' refuses
-- another text or other settings. Equal values are not identity. A key
-- made of values matches again after someone deletes the row and adds an
-- identical one, and a row whose text did not change reads otherwise
-- after someone swaps two headers. Equal text is not identity either: a
-- month ending with two equal rows, the first deleted and an equal one
-- added at the end, has the same text again, and "the first of the two"
-- is now the other expense. A version that did not change has none of
-- these problems, and inside its text the key finds the row's line
-- exactly.
data RowRef = RowRef
  { page :: PageId
  , month :: YearMonth
  , key :: RowKey
  , text :: Text
  -- ^ The month's page's text, as the read gave it. A month's page is at
  -- most "Wiki.Plugin.Budget.Format"'s @longestMonth@ long, and the text is shared
  -- with the read kept.
  , version :: Version
  -- ^ The page's version, as the read gave it with the text: the version
  -- the server compares at a save, not the listing's.
  , settings :: Settings
  -- ^ The sheet's settings the read was made under.
  }
  deriving stock (Eq, Show)

-- | 'Open' is the row the reader opened ('EditOpened', 'DeleteAsked'): its
-- number, which the surface keys the form's fields by and the reader's
-- answer comes back with; the row; its values as read; and whether it is
-- the form to correct it or the question whether to delete it.
data Open = Open
  { number :: Int
  , row :: RowRef
  , was :: Expense
  , asking :: Asking
  }
  deriving stock (Eq, Show)

-- | 'Asking' is what an open row shows: the form to correct the expense,
-- or the question whether to delete it.
data Asking = Editing | Deleting
  deriving stock (Eq, Show)

-- | 'AddState' is where an expense's write is: waiting for its turn
-- ('Waiting'), out ('Sending'), made on the page with this id and waiting
-- for a read of it ('Added'), or answered with no page ('NotAdded'): why,
-- in the reader's words.
data AddState = Waiting | Sending | Added PageId | NotAdded Failure
  deriving stock (Eq, Show)

-- | 'Failure' is why a write answered no page, in the reader's words:
-- nothing was written, for certain ('Refused'); or the write was sent and
-- its answer did not arrive, so the page may hold the expense
-- ('Unconfirmed'). The host's @WriteFailure@ ("Wiki.App.Plugin") as the
-- machine keeps it.
data Failure = Refused Text | Unconfirmed Text
  deriving stock (Eq, Show)

-- | 'Made' is a month's page as a write's answer gives it: listed at the
-- version the write made, and what the surface reads it through, since
-- the input may not list it yet.
data Made c = Made
  { listed :: Listed
  , child :: c
  }
  deriving stock (Eq, Show)

-- | 'WritesNow' is the state of the writes as the surface tells it, as
-- counts: the write out ('sending', 0 or 1); the expenses waiting their
-- turn, not sent ('waiting'); and those refused or unconfirmed
-- ('notAdded'). Each count is a fact the host needs apart: a write out
-- may still be made, one waiting is lost if the sheet goes, one refused
-- is lost and shown. All three are 0 when every expense asked was made,
-- or none was asked ('atRest').
data WritesNow = WritesNow
  { sending :: Int
  , waiting :: Int
  , notAdded :: Int
  }
  deriving stock (Eq, Show)

-- | No write out, none waiting, none refused.
atRest :: WritesNow
atRest = WritesNow {sending = 0, waiting = 0, notAdded = 0}

-- | 'Model' is what the machine knows: the input; today, as last read
-- from the reader's clock ('Nothing' before the first read, and always
-- where there is no clock); the view, the order and the summary the
-- reader chose; what was read, by page; the reads out, by ticket; the
-- reads dropped and still out ('dropped'); and the next ticket. And the
-- writes: the expenses being added, in the order asked; the pages writes
-- made, as their answers gave them ('made'); the write out for a reader or
-- a sheet before ('writeAway'); and the next write's
-- ticket.
--
-- @c@ is what the surface reads a page through: the host's @Child@ in the
-- surface, a plain value in the tests.
data Model c = Model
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
  , adding :: [Adding]
  , made :: Map PageId (Made c)
  -- ^ The pages writes made, by id, as their answers gave them, until the
  -- input says something new of the page: the page's version in the
  -- listing ('months'), and the page itself while the input does not
  -- list it.
  --
  -- Only an add's answer puts a page here that the sheet does not list:
  -- a correction or a delete changes the version of a page listed, and
  -- nothing else (rule 6).
  --
  -- A known gap: a page an add wrote that someone else deletes, or moves
  -- out from under the sheet, before the add's answer comes, and that an
  -- input stopped listing before the answer, is put back by the answer
  -- among the pages made. An input that lists it no more again says
  -- nothing new of it, so it stays, until its read fails.
  --
  -- A known gap of the same kind: a page a write made, and read since,
  -- that someone else deletes or moves out from under the sheet before
  -- the list is read again, keeps its read: it stays among the pages made,
  -- with its rows, until the sheet is opened again.
  , writeAway :: Maybe WriteTicket
  -- ^ A write asked for a reader or a sheet before this one, still out:
  -- no write is sent until it answers, and its answer changes nothing
  -- else.
  , nextWrite :: WriteTicket
  , awayPage :: Maybe PageId
  -- ^ The page of the write out for a reader or a sheet before
  -- ('writeAway'), when that write is a correction or a delete: its rows
  -- are not offered until it answers, and the page is read again then,
  -- since the write may have changed its text (rule 2).
  , open :: Maybe Open
  -- ^ The row the reader opened to correct or delete, if any.
  , nextOpen :: Int
  -- ^ The number the next row opened gets.
  , notice :: Maybe Text
  -- ^ Why the row the reader had open was closed, until the reader opens,
  -- closes or saves a row, or another reader or sheet comes.
  }
  deriving stock (Eq, Show)

-- | The model of a surface that has read nothing and knows no day yet: the
-- month, listed by date, summed per category; nothing being added.
initial :: Input -> Model c
initial input = Model {input, today = Nothing, view = MonthView, sortBy = ByDate, summary = PerCategory, reads = mempty, out = mempty, dropped = mempty, next = Ticket 0, adding = [], made = mempty, writeAway = Nothing, nextWrite = WriteTicket 0, awayPage = Nothing, open = Nothing, nextOpen = 0, notice = Nothing}

-- | How many reads are out at most. A year reads up to twelve months, more
-- where a month has two pages; four overlap the waits for the network, as
-- the calendar's reads do.
outAtOnce :: Int
outAtOnce = 4

data Event c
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
  | -- | The answer of the read with this ticket.
    Answered Ticket Answer
  | -- | The reader asked to try the failed reads again.
    Retry
  | -- | The reader asked to add this expense.
    Submitted Expense
  | -- | The answer of the write with this ticket: the page written, its
    -- address, its new version, and what the surface reads it through; or why it
    -- answered no page ('Failure').
    Wrote WriteTicket (Either Failure (PageId, Address, Version, c))
  | -- | The reader asked to add a refused or unconfirmed expense again.
    AddAgain WriteTicket
  | -- | The reader discarded a refused or unconfirmed expense.
    Discarded WriteTicket
  | -- | The reader clicked "Edit" on the row of this page with this key.
    EditOpened PageId RowKey
  | -- | The reader clicked "Delete" on the row of this page with this key.
    DeleteAsked PageId RowKey
  | -- | The reader closed the open row with this number ("Cancel").
    Closed Int
  | -- | The reader saved the form of the open row with this number: the
    -- expense its fields hold.
    Saved Int Expense
  | -- | The reader confirmed the delete of the open row with this number.
    Confirmed Int
  deriving stock (Eq, Show)

data Effect
  = -- | Read the month's page with this id, under this ticket, for this
    -- month, and parse it under these settings ('monthOfPage'): its answer
    -- is 'Answered'.
    ReadMonth Ticket PageId YearMonth Settings
  | -- | Ask the host to add this expense to its month's page, under this
    -- ticket: its answer is 'Wrote'.
    WriteExpense WriteTicket Expense
  | -- | Ask the host to write the row again with this expense's values, on
    -- exactly the row's page, under this ticket: its answer is 'Wrote'.
    WriteChange WriteTicket RowRef Expense
  | -- | Ask the host to take the row out of exactly the row's page, under
    -- this ticket: its answer is 'Wrote'.
    WriteDelete WriteTicket RowRef
  | -- | Tell the page view the state of the writes, which changed.
    TellWrites WritesNow
  | -- | Tell the page view that expenses not made were forgotten, for
    -- another reader or sheet: nothing is pending now ('atRest'), but
    -- they were not saved, so a route held back for them is not followed
    -- as though they were.
    TellDropped
  | -- | Ask the host to list the sheet's pages again: an add's answer
    -- names a page the input does not list, or a write's answer a page it
    -- lists at another address, or an add's answer did not arrive. Its
    -- answer is a new input; a list that fails
    -- has none.
    ListAgain
  deriving stock (Eq, Show)

-- | The step: an event's own rule ('stepOnly'), then the expenses made
-- whose page was read since taken out ('settle'), the state of the writes
-- told when it changed ('TellDropped' when expenses not made were forgotten),
-- and last the ask to list the pages again, if the step asks it.
step :: Event c -> Model c -> (Model c, [Effect])
step event model =
  let (stepped, effects) = stepOnly event model
      after = settle stepped
      (lists, others) = partition (== ListAgain) effects
      another = after.input.reader /= model.input.reader || after.input.sheet /= model.input.sheet
      dropped = another && any (\a -> not (isAdded a.state)) model.adding
      told
        | dropped = [TellDropped]
        | otherwise = [TellWrites (writesNow after) | writesNow after /= writesNow model]
   in (after, others <> told <> take 1 lists)
  where
    isAdded = \case
      Added _ -> True
      _ -> False

stepOnly :: Event c -> Model c -> (Model c, [Effect])
stepOnly event model = case event of
  Inputs input day
    | input == model.input && dated.today == model.today -> (model, [])
    -- Another reader, or another sheet: nothing read or asked before is
    -- theirs. The reads out are dropped, but still in flight. The expenses
    -- being added are forgotten, the waiting ones unsent; a write out
    -- holds the turn until it answers.
    | input.reader /= model.input.reader || input.sheet /= model.input.sheet ->
        fill
          dated
            { input
            , reads = mempty
            , out = mempty
            , dropped = model.dropped <> map (\a -> a.page) model.out
            , adding = []
            , made = mempty
            , writeAway = model.writeAway <|> head [a.ticket | a <- model.adding, a.state == Sending]
            , awayPage = case (model.writeAway, find (\a -> a.state == Sending) model.adding) of
                (Nothing, Just a) -> (\r -> r.page) <$> rowOf a.change
                _ -> model.awayPage
            , open = Nothing
            , notice = Nothing
            }
    -- A read, kept or out, is of the page as it was listed when it was
    -- asked. One whose page the model lists otherwise now, or not at all,
    -- is of another listing: a read kept is forgotten, and a read out is
    -- dropped. Either may tell of the page as it was listed before, even
    -- if a later input lists the page as asked again. The model's listing
    -- is the input's with the pages writes made ('months'): a page a
    -- write made stands for itself until the input says something new of
    -- it, so an input that does not list it yet forgets none of its reads.
    | otherwise ->
        let listed = dated {input, made = Map.filterWithKey (\p _ -> listingOf p model.input == listingOf p input) model.made}
            (still, obsolete) = Map.partition (asListed listed) model.out
         in fill
              listed
                { reads = Map.filterWithKey (readListed listed) model.reads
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
    -- A read of a reader or a sheet before, or of a page written since it
    -- was asked: its turn is free again.
    Nothing
      | Map.member ticket model.dropped -> fill model {dropped = Map.delete ticket model.dropped}
      | otherwise -> (model, [])
    Just asked ->
      let freed = model {out = Map.delete ticket model.out}
       in fill $
            if asListed freed asked
              then freed {reads = Map.insert asked.page Read {address = asked.address, month = asked.month, version = asked.version, settings = asked.settings, answer} freed.reads}
              else freed
  Retry ->
    let failed = Set.fromList [l.page | (l, Failed _) <- map (\l -> (l, stateOf model l)) (listedIn model)]
     in fill model {reads = Map.withoutKeys model.reads failed}
  Submitted expense -> queued expense Append model
  Wrote ticket answer
    -- The write out for a reader or a sheet before: the turn is free. A
    -- correction or a delete may have changed its page's text: the page
    -- is read again, the reads before dropped, still in flight.
    | model.writeAway == Just ticket ->
        fill (readAgain (maybe Set.empty Set.singleton model.awayPage) model {writeAway = Nothing, awayPage = Nothing})
    | otherwise -> case find (\a -> a.ticket == ticket && a.state == Sending) model.adding of
        Nothing -> (model, [])
        Just a -> case answer of
          -- An add refused changed no page. A correction or a delete refused
          -- may have been refused because its page changed since its read:
          -- its page is read again (rule 3).
          Left why@(Refused _) -> case rowOf a.change of
            Nothing -> fill (setState ticket (NotAdded why) model)
            Just r -> fill (readAgain (Set.singleton r.page) (setState ticket (NotAdded why) model))
          -- The page may hold the write: the pages it may have written
          -- are read again. For an add, those are the pages listed for
          -- its month, and the write may have made a page, though one is
          -- listed (the page listed may have been deleted since): the
          -- pages are listed again. A correction or a delete writes its
          -- row's page only, and makes none.
          Left why@(Unconfirmed _) ->
            let pages = case a.change of
                  Append -> Set.fromList [l.page | l <- months model, l.month == monthOfWrite a]
                  Replace r -> Set.singleton r.page
                  Remove r -> Set.singleton r.page
                (filled, effects) = fill (readAgain pages (setState ticket (NotAdded why) model))
             in (filled, effects <> [ListAgain | a.change == Append])
          -- A correction answered at the version it was bound to wrote
          -- nothing: every field was kept ("Wiki.Plugin.Budget.Format"'s
          -- @replaceRow@ gives the text back), and the host saved
          -- nothing. The read kept is still the page: the write leaves at
          -- once, and nothing is read again. The answer still gives the
          -- page's address now: an input that lists the page at another
          -- address is older than a move, and the pages are listed again.
          Right (page, address, version, _)
            | Just r <- rowOf a.change
            , version == r.version ->
                let (filled, effects) = fill model {adding = filter (\x -> x.ticket /= ticket) model.adding}
                 in (filled, effects <> [ListAgain | listedElsewhere page address])
          Right (page, address, version, c) ->
            let listed = Listed {page, address, month = monthOfWrite a, version}
                -- An add's page is the answer's, listed or not. A
                -- correction or a delete makes no page: its answer tells
                -- the version of a page the sheet still lists, and of no
                -- other (rule 6).
                kept = a.change == Append || any (\l -> l.page == page) (months model)
                written =
                  readAgain
                    (Set.fromList [page | kept])
                    (setState ticket (Added page) model)
                      { made = if kept then Map.insert page Made {listed, child = c} model.made else model.made
                      }
                (filled, effects) = fill written
                -- The input does not list the page, or lists it elsewhere:
                -- the page was made, or moved since the write. A page a
                -- correction or a delete wrote that the input does not
                -- list is none of the sheet's now.
                listAgain = case a.change of
                  Append -> [l.address | l <- model.input.months, l.page == page] /= [address]
                  _ -> listedElsewhere page address
             in (filled, effects <> [ListAgain | listAgain])
  -- A refused write, or an add whose answer did not arrive, sent again at
  -- the end of the queue, when it is offered ('mayAddAgain').
  AddAgain ticket -> case find (\a -> a.ticket == ticket && mayAddAgain model a) model.adding of
    Just a -> queued a.expense a.change model {adding = filter (\x -> x.ticket /= ticket) model.adding}
    Nothing -> (model, [])
  Discarded ticket -> (model {adding = filter (\a -> a.ticket /= ticket || not (refused a)) model.adding}, [])
  -- A row opened: the row of that key among the rows shown, from a read
  -- held now, readable, on a page whose rows are offered ('editable').
  -- Any other click changes nothing.
  EditOpened page key -> opened Editing page key
  DeleteAsked page key -> opened Deleting page key
  Closed number
    | Just o <- model.open, o.number == number -> (model {open = Nothing, notice = Nothing}, [])
    | otherwise -> (model, [])
  -- The open row's write, bound to the read the row was opened from. It
  -- is queued even while another write holds the page ('editable'): an
  -- open row is always of the read kept, or of a page being read again
  -- ('closeOpen'), and the bound write is refused if the text changed
  -- before it runs.
  Saved number expense
    | Just o <- model.open
    , o.number == number
    , o.asking == Editing ->
        queued expense (Replace o.row) model {open = Nothing, notice = Nothing}
    | otherwise -> (model, [])
  Confirmed number
    | Just o <- model.open
    , o.number == number
    , o.asking == Deleting ->
        queued o.was (Remove o.row) model {open = Nothing, notice = Nothing}
    | otherwise -> (model, [])
  where
    setState ticket new m = m {adding = [if a.ticket == ticket then a {state = new} else a | a <- m.adding]}
    refused a = case a.state of
      NotAdded _ -> True
      _ -> False
    -- Whether the input lists a page that a write's answer names at
    -- another address than the answer's: the page moved since the input's
    -- list was read.
    listedElsewhere page address = let listedAt = [l.address | l <- model.input.months, l.page == page] in not (null listedAt) && listedAt /= [address]
    opened asking page key = case [(l, e, t, v, rd.settings) | (l, r, e) <- rowsShown model, l.page == page, rowKey r == key, Just rd <- [held model l], Table t v _ <- [rd.answer]] of
      (l, e, text, version, settings) : _
        | editable model page ->
            ( model
                { open = Just Open {number = model.nextOpen, row = RowRef {page, month = l.month, key, text, version, settings}, was = e, asking}
                , nextOpen = model.nextOpen + 1
                , notice = Nothing
                }
            , []
            )
      _ -> (model, [])

-- | The model with the reads of these pages to make again: the reads kept
-- dropped, and the reads out moved among the dropped reads, still in
-- flight, so that each page is read once more after them ('fill' asks).
readAgain :: Set PageId -> Model c -> Model c
readAgain pages model =
  let outOfPages = Map.filter (\x -> Set.member x.page pages) model.out
   in model
        { reads = Map.withoutKeys model.reads pages
        , out = Map.difference model.out outOfPages
        , dropped = model.dropped <> map (\x -> x.page) outOfPages
        }

-- | Whether the reader is offered to send a write again ("Try again", "Add
-- again"): a refused add, always; an add whose answer did not arrive; a
-- refused correction or delete only while the read kept of its page is
-- the read the write is bound to (rule 3, 'boundHeld'). A correction or a
-- delete whose answer did not arrive, never (rule 5).
mayAddAgain :: Model c -> Adding -> Bool
mayAddAgain model a = case a.state of
  NotAdded (Refused _) -> maybe True (boundHeld model) (rowOf a.change)
  NotAdded (Unconfirmed _) -> a.change == Append
  _ -> False

-- | Whether the read held of a row's page, as the page is listed for the
-- row's month, is the read the row was taken from: the same text at the
-- same version, under the same settings. 'held' asks for the settings of now, so those must
-- be the row's too.
boundHeld :: Model c -> RowRef -> Bool
boundHeld model r =
  r.settings == model.input.settings
    && or
      [ t == r.text && v == r.version
      | l <- months model
      , l.page == r.page
      , l.month == r.month
      , Just Read {answer = Table t v _} <- [held model l]
      ]

-- | Whether a read of the page is held, as the page is listed now.
readHeld :: Model c -> PageId -> Bool
readHeld model page = any (\l -> l.page == page && isJust (held model l)) (months model)

-- | A write asked, last in the queue under a new ticket, and sent if its
-- turn has come.
queued :: Expense -> Change -> Model c -> (Model c, [Effect])
queued expense change model =
  let WriteTicket n = model.nextWrite
   in fill model {adding = model.adding <> [Adding {ticket = model.nextWrite, expense, change, state = Waiting}], nextWrite = WriteTicket (n + 1)}

-- | The row a correction or a delete writes.
rowOf :: Change -> Maybe RowRef
rowOf = \case
  Append -> Nothing
  Replace r -> Just r
  Remove r -> Just r

-- | The month a write writes: an added expense's day's, or the month its
-- row's page was listed for.
monthOfWrite :: Adding -> YearMonth
monthOfWrite a = case a.change of
  Append -> dayPeriod a.expense.day
  Replace r -> r.month
  Remove r -> r.month

-- | Whether the reader is offered to correct or delete the rows of this
-- page (rule 2 of the module's header): no write of the page, an add
-- included, waits, is out, is made and the page not read since, or is
-- refused and shown; and one whose answer did not arrive has a read of
-- the page kept since. Each of them changes, or may change, the text a
-- new correction would be bound to, and that correction would be refused.
editable :: Model c -> PageId -> Bool
editable model page = model.awayPage /= Just page && not (any holds model.adding)
  where
    holds a =
      page `elem` writePages model a && case a.state of
        NotAdded (Unconfirmed _) -> not (readHeld model page)
        _ -> True

-- | The pages a write may change: the page its answer named, once made;
-- else its row's page, for a correction or a delete; else, for an add,
-- every page the sheet lists for its month, since the host writes the
-- first it finds. An add to a month with no page holds no page until its
-- answer names the page it made.
writePages :: Model c -> Adding -> [PageId]
writePages model a = case (a.state, a.change) of
  (Added p, _) -> [p]
  (_, Replace r) -> [r.page]
  (_, Remove r) -> [r.page]
  (_, Append) -> [l.page | l <- months model, l.month == monthOfWrite a]

-- | The readable rows shown, each with its page and expense.
rowsShown :: Model c -> [(Listed, Row, Expense)]
rowsShown model = [(l, r, e) | Just s <- [shown model], (l, r) <- s.rows, Right e <- [r.reading]]

-- | The listing of a page in an input, if it lists it: its address, month
-- and version.
listingOf :: PageId -> Input -> Maybe (Address, YearMonth, Version)
listingOf p input = head [(l.address, l.month, l.version) | l <- input.months, l.page == p]

-- | The expenses made whose page was read since their write, or whose
-- page's month the period does not cover, taken out: the rows shown come
-- from the page. A read kept of a page made was asked after its write,
-- since the write's answer dropped the reads before it.
--
-- And the open row closed when the read it was opened on is no longer the
-- one kept (rule 1 of the module's header, 'closeOpen').
settle :: Model c -> Model c
settle model = closeOpen model {adding = filter (not . done) model.adding}
  where
    shownPages = Set.fromList (map (\l -> l.page) (listedIn model))
    done a = case a.state of
      Added p -> Map.member p model.reads || not (Set.member p shownPages)
      _ -> False

-- | The open row closed when the read it was opened on is no longer the
-- one kept ('settle'), with words that say what the machine knows:
--
-- * 'notThisMonth' when its page is no longer listed for its month
--   (deleted, moved away, renamed), or was read under another title
--   ('Renamed').
-- * 'rowGone' when the read held of its page is another read (another
--   text or another version), and has no readable row of the open row's
--   line at all.
-- * 'pageChangedSince' when the read held is another read that still has
--   a readable row of that line (with other counts of equal rows, maybe:
--   an equal row added or taken out), or a text that cannot be read as a
--   month ('Unreadable'), or when the sheet's settings are no longer those
--   of its read. The reader's own add to the page is one such change.
--
-- It closes without a word when the period shown does not hold its day.
-- It stays while its page is being read, and while the read held is one
-- that failed ('NotRead'), which says nothing of the text. A write saved
-- from it is still refused if the text changed.
closeOpen :: Model c -> Model c
closeOpen model = case model.open of
  Nothing -> model
  Just o
    | not (any (\l -> l.page == o.row.page && l.month == o.row.month) (months model)) -> closed notThisMonth
    | not (maybe False (\p -> inPeriod p o.was.day) (period model)) -> model {open = Nothing}
    | o.row.settings /= model.input.settings -> closed pageChangedSince
    | otherwise -> case [rd.answer | l <- listedIn model, l.page == o.row.page, Just rd <- [held model l]] of
        Table t v m : _
          | t == o.row.text && v == o.row.version -> model
          | any (\r -> r.source == o.row.key.source && isRight r.reading) m.rows -> closed pageChangedSince
          | otherwise -> closed rowGone
        Renamed _ : _ -> closed notThisMonth
        Unreadable _ : _ -> closed pageChangedSince
        _ -> model
  where
    closed why = model {open = Nothing, notice = Just why}

-- | Why an open row closed: the new read of its page has no row of its
-- key.
rowGone :: Text
rowGone = "This expense was changed or deleted since you saw it."

-- | Why an open row closed: its page's text or the sheet's settings
-- changed since the read it was opened on, and the row may still be
-- there.
pageChangedSince :: Text
pageChangedSince = "This expense's page changed since you saw it. Open the expense again to change it."

-- | Why an open row closed: its page is no longer the sheet's page of the
-- row's month.
notThisMonth :: Text
notThisMonth = "This expense's page is no longer this month's page."

-- | The state of the writes, as the surface tells it: the counts of the
-- expenses out, waiting and not added. A write out for a reader or sheet
-- before ('writeAway') is not counted: nothing of it is shown.
writesNow :: Model c -> WritesNow
writesNow model =
  WritesNow
    { sending = count (== Sending)
    , waiting = count (== Waiting)
    , notAdded = count (\case NotAdded _ -> True; _ -> False)
    }
  where
    count p = length (filter (p . (\a -> a.state)) model.adding)

-- | Whether the model lists a page as a read kept of it was made for
-- ('months': as the input lists it, or as a write made it): at the same
-- address, month and version, under the same settings.
readListed :: Model c -> PageId -> Read -> Bool
readListed model page r =
  r.settings == model.input.settings
    && any (\l -> l.page == page && l.address == r.address && l.month == r.month && l.version == r.version) (months model)

-- | Whether the model lists a read's page as the read was asked for
-- ('months': as the input lists it, or as a write made it): at the same
-- address, month and version, under the same settings.
asListed :: Model c -> Asked -> Bool
asListed model asked =
  asked.settings == model.input.settings
    && any (\l -> l.page == asked.page && l.address == asked.address && l.month == asked.month && l.version == asked.version) (months model)

-- | The model on the day read with an event, if one was read: without a
-- clock, today stays unknown.
onDay :: Maybe Day -> Model c -> Model c
onDay day model = model {today = day <|> model.today}

-- | Send the write whose turn it is, and the reads wanted ('fillReads').
-- A write is sent when none is out, of this reader and sheet or of one
-- before: the first waiting.
fill :: Model c -> (Model c, [Effect])
fill model =
  let (m, writes) = case (model.writeAway, any (\a -> a.state == Sending) model.adding, find (\a -> a.state == Waiting) model.adding) of
        (Nothing, False, Just a) -> (model {adding = [if x.ticket == a.ticket then x {state = Sending} else x | x <- model.adding]}, [writeOf a])
        _ -> (model, [])
      writeOf a = case a.change of
        Append -> WriteExpense a.ticket a.expense
        Replace r -> WriteChange a.ticket r a.expense
        Remove r -> WriteDelete a.ticket r
      (m', reads') = fillReads m
   in (m', writes <> reads')

-- | Send the reads wanted, in the order of the months and of the space's
-- list, while fewer than 'outAtOnce' are in flight (out, or dropped and not
-- answered yet): of each page of a month the period covers that is not in
-- flight and not held ('held').
fillReads :: Model c -> (Model c, [Effect])
fillReads model =
  let busy = Set.fromList (map (\a -> a.page) (Map.elems model.out) <> Map.elems model.dropped)
      wanted = [l | l <- listedIn model, not (Set.member l.page busy), isNothing (held model l)]
   in foldl' send (model, []) (take (outAtOnce - Map.size model.out - Map.size model.dropped) wanted)
  where
    send (m, effects) l =
      let Ticket n = m.next
          asked = Asked {page = l.page, address = l.address, month = l.month, version = l.version, settings = m.input.settings}
       in (m {next = Ticket (n + 1), out = Map.insert m.next asked m.out}, effects <> [ReadMonth m.next l.page l.month m.input.settings])

-- | The period shown: the view's around today, once today is known.
period :: Model c -> Maybe Period
period model = periodOf model.view <$> model.today

-- | The sheet's months' pages: as the input lists them, at the version a
-- write gave a page since ('made'), and after them the pages writes made
-- that the input does not list yet, as the writes' answers gave them.
-- The address and the month of a page the input lists are the input's: a
-- write moves no page, and its answer's address may be older than the
-- input's.
months :: Model c -> [Listed]
months model =
  [maybe l (\w -> Listed {page = l.page, address = l.address, month = l.month, version = w.listed.version}) (Map.lookup l.page model.made) | l <- model.input.months]
    <> [w.listed | w <- Map.elems model.made, not (any (\l -> l.page == w.listed.page) model.input.months)]

-- | The pages of the months the period covers, in the order of the
-- months, and of the space's list within a month. None before today is
-- known.
listedIn :: Model c -> [Listed]
listedIn model = case period model of
  Nothing -> []
  Just p -> let ls = months model in [l | m <- monthsOf p, l <- ls, l.month == m]

-- | The read kept of a listed page, when it is of the address, the
-- version and the month listed, under the sheet's settings of now.
held :: Model c -> Listed -> Maybe Read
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
stateOf :: Model c -> Listed -> MonthState
stateOf model l = maybe Reading (\r -> answerState r.answer) (held model l)

-- | 'Shown' is what the sheet shows of its period: the period; each page
-- of its months with what is shown of it; the rows to list, in the order
-- chosen, each with its page (the readable rows dated in the period, and
-- every row that cannot be read of the pages read, last); the lines
-- outside each page's table that look like rows; the pages read that hold
-- no table of expenses ('Wiki.Plugin.Budget.Format.Month''s @table@ is 'Nothing':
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
shown :: Model c -> Maybe Shown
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
      , doubled = [(m, ls) | m <- monthsOf p, let ls = [l | l <- months model, l.month == m], length ls > 1]
      }

-- | A month's page read for a month, from its title and text: 'Renamed',
-- with the reason, when its title names that month no more (the page was
-- renamed since the sheet's list of pages was read); 'Unreadable' when
-- its text cannot be read as a month; else the text and its table, read under
-- the sheet's settings ("Wiki.Plugin.Budget.Format"'s 'readMonth').
monthOfPage :: Settings -> YearMonth -> Text -> Text -> Version -> Answer
monthOfPage settings m title body version
  | monthOfTitle title /= Just m = Renamed (monthName m <> "'s page has another title now.")
  | otherwise = either Unreadable (Table body version) (readMonth settings m body)

-- | What a correction ('Just' the row's new values) or a delete
-- ('Nothing') writes, given the sheet's settings and the month's page's
-- text as they are when the write runs: the text to save, or why nothing
-- is written. It is the pure part of the host's write ("Wiki.App.Plugin"'s
-- @PageWrite@'s @change@).
--
-- The write is bound to the read the row was taken from ('RowRef'). The
-- host checks the version ("Wiki.App.Plugin"'s @ExactlyAt@). Here, when
-- the page's text is not that read's text, or the settings are not those
-- the read was made under, the write is refused with 'pageChanged', and
-- nothing is written. Otherwise the key finds the row inside that very
-- text ("Wiki.Plugin.Budget.Format"'s 'replaceRow', 'deleteRow'). A page with no
-- text (none found) is refused so too.
rowChange :: RowRef -> Maybe Expense -> Settings -> Maybe Text -> Either Text Text
rowChange r new settings monthText
  | settings /= r.settings || monthText /= Just r.text = Left pageChanged
  | otherwise =
      first (writeErrorText r.month) $ case new of
        Just e -> replaceRow settings r.month r.key e r.text
        Nothing -> deleteRow settings r.month r.key r.text

-- | Why a correction or a delete bound to a read is refused when the
-- page's text or the sheet's settings changed since that read.
pageChanged :: Text
pageChanged = "This expense's page changed since you saw it."
