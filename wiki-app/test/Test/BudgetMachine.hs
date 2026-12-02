-- | The rules of a budget sheet's reads of its months' pages
-- ("Wiki.App.Plugin.Budget.Machine"), over generated orders of views,
-- answers of the reads (in any order, failed or not), and changes on the
-- server and in the input, against a model of the server: two sheets with
-- pages under them, each page with a title, a text, a version that every
-- change of the page makes new, and an address that a move changes
-- without a new version (a read made at an address the page has left
-- fails), two pages of one month among them;
-- each sheet's settings, which may change (a currency named, under which
-- an amount written with its code reads); a second reader who may not
-- view the first sheet; a list of the pages the input gives, which follows
-- the server only when it is read again; and the reader's day, which moves
-- on its own and which the machine learns only as the surface reads it.
--
-- And the expenses the reader adds: the host's write modelled as it is, an
-- append to the first page of the month's title under the sheet, or a
-- page made with it, under the sheet's settings when the write runs
-- ('appendExpense', so a page with no room for the row refuses it), or a
-- refusal of the network; someone else's expenses saved on the same pages
-- in between; a second reader, who may not write the first sheet. A
-- write runs on the server ('Commit') before its answer comes, and in
-- between someone else may move the page it wrote, or the list may be
-- read again; and the page a write would append to may be deleted before
-- it runs, so that it makes a second page of the month while the input
-- still lists the first. Every write answers: the surface always gets an
-- answer.
--
-- At every step: at most 'outAtOnce' reads in flight, never two of one
-- page; each read of a page listed in a month the period covers, not held
-- at its address and version under the settings of now; a read kept only
-- from the answer to its own ticket, under the reader and the sheet of
-- now, at the address, version, month and settings it was asked for,
-- and never from a read whose page an input listed otherwise while it
-- was out, even when the page is listed as asked again (a page moved
-- away and back, the list read after each move);
-- nothing kept in the step that changes the reader or the sheet; what is
-- shown of a month's page is the answer to a read of it at the address
-- and the version listed under the settings of now, made since the
-- input listed the page so (its table, or a failure), or that it is being
-- read; and the sums are shown only
-- once no page is being read, as the sums of the rows read. Once the
-- events stop, the list is read again and the reader tries again: each
-- failed page in the period is read exactly once more, and every page of
-- the period shows what the server holds now.
--
-- For the writes, at every step: never two writes out, of any reader;
-- the writes sent in the order asked; an expense made leaves only once a
-- read of its page asked after its write is kept (or the period does not
-- cover its month), and then the rows shown hold it; a refused expense
-- stays until it is tried again or discarded; an expense whose answer was
-- lost (after its write was made, or before) stays as unconfirmed until
-- it is added again or discarded, is never sent again by the machine
-- itself, counts with the refused ones for the state told, and has the
-- reads kept of its month's pages dropped, so that they are read again;
-- a change of the reader or
-- the sheet leaves no expense and sends no write; each change of the
-- writes' state is told, and only a change; the host is asked to list the
-- pages again, last in the step, exactly when a write's answer names a
-- page the input does not list or lists at another address, or is
-- unconfirmed.
-- Once the events stop and every write and read has answered, nothing is
-- being added but what was refused or unconfirmed, and after the last
-- list every page the input lists is read at the address it gives.
module Test.BudgetMachine (spec) where

import Data.List (elemIndex)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), addDays, addUTCTime, fromGregorian)
import Data.Time.Calendar (DayPeriod (..))
import Data.Time.Calendar.Month qualified as Time
import Protolude hiding (Read)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
import Wiki.App.Plugin.Budget.Machine
import Wiki.Core.Budget (Expense (..), Month (..), Payer (..), Row (..), Settings (..), YearMonth, appendExpense, defaultSettings, writeErrorText)
import Wiki.Core.Budget.Amount (readCurrency)
import Wiki.Core.Budget.Sums (Period (..), Sums (..), View (..), inPeriod, monthOfTitle, monthTitle, monthsOf, periodOf)
import Wiki.Core.Id (PageId (..))

spec :: Spec
spec = describe "Wiki.App.Plugin.Budget.Machine" $ do
  modifyMaxSuccess (const 300) . prop "keeps its rules over any order of views, answers, edits and changes of input" $
    forAll (scale (* 3) (listOf genMove)) $ \moves ->
      let played = foldl' play start moves
          (sim, checks) = drain played
       in checkCoverage
            . cover 20 (sim.staleEpoch > 0) "an answer dropped as another reader's or sheet's"
            . cover 10 (sim.oldVersion > 0) "an answer dropped for a version the list no longer gives"
            . cover 10 (sim.movedAway > 0) "an answer to a read at an address the list no longer gives, at the version listed"
            . cover 15 (sim.readAgain > 0) "a page asked again at what it was read at before, once an input listed it otherwise and then as before"
            . cover 10 (sim.movedBack > 0) "an answer to a read whose page was listed otherwise and then again as asked, with inputs told, while it was out"
            . cover 30 (sim.atBound > 0) "as many reads out as allowed"
            . cover 20 (sim.failedKept > 0) "a failed read kept"
            . cover 15 (sim.retried > 0) "a failed read tried again"
            . cover 10 (sim.epochWithOut > 0) "the reader or the sheet changed while reads were out"
            . cover 20 (sim.viewChanges > 0) "the view changed"
            . cover 10 (sim.settingsReread > 0) "a page read again under the sheet's new settings"
            . cover 10 (sim.bothPagesShown > 0) "a month with two pages, both shown"
            . cover 5 (sim.twoMonthWeeks > 0) "a week over two months, both months read"
            . cover 5 (sim.renamedRefused > 0) "a page renamed since the list was read, its read refused"
            . cover 5 (sim.deletedRead > 0) "a page deleted since the list was read, its read failed"
            . cover 10 (sim.monthWithChange > 0) "the day moved into another month with a change of input or view"
            . cover 20 (sim.writesMade > 0) "an expense written"
            . cover 10 (sim.pagesMade > 0) "a month's page made by a write"
            . cover 10 (sim.writesRefused > 0) "an expense refused"
            . cover 5 (sim.lostAfter > 0) "an expense written, its answer lost"
            . cover 5 (sim.lostBefore > 0) "an expense's answer lost before anything was written"
            . cover 3 (sim.unconfirmedAgain > 0) "an unconfirmed expense added again"
            . cover 5 (sim.addedAgain > 0) "a refused expense tried again"
            . cover 15 (sim.leftAfterRead > 0) "an expense made, shown from its page's read"
            . cover 5 (sim.writeAcross > 0) "a write out across a change of reader or sheet"
            . cover 5 (sim.readOutAtWrite > 0) "a read of the page out when its write answered"
            . cover 1 (sim.madeReadKept > 0) "a read of a page a write made, kept through an input that does not list it yet"
            . cover 2 (sim.movedAtAnswer > 0) "a write's answer naming its page at an address the input no longer lists it at"
            . cover 2 (sim.unconfirmedBeside > 0) "an unconfirmed write that made a page while the input lists another page of its month"
            $ conjoin (reverse checks)

  it "reads nothing before today is known, then the pages of the period's months, both pages of a month" $ do
    let input = inputOf (serverOf startPages startSettings) 0 SheetA
        (m0, e0) = step (Viewed YearView Nothing) (initial input)
    e0 `shouldBe` []
    shown m0 `shouldBe` Nothing
    let (m1, e1) = step (Clock (fromGregorian 2026 11 20)) m0
        november = [l | l <- input.months, l.month == ym 2026 11]
    length november `shouldBe` 2
    -- The year: up to four reads, in the order of the months.
    [p | ReadMonth _ p _ _ <- e1] `shouldBe` take outAtOnce [l.page | m <- monthsOf (periodOf YearView (fromGregorian 2026 11 20)), l <- input.months, l.month == m]
    Map.size m1.out `shouldBe` outAtOnce

  it "asks, at a change of view, only the months the new period covers and not read yet" $ do
    let input = inputOf (serverOf startPages startSettings) 0 SheetA
        (m1, e1) = step (Clock (fromGregorian 2026 12 1)) (initial input {months = [l | l <- input.months, l.month == ym 2026 12 || l.month == ym 2026 11]})
    -- The month of December: its one page.
    [m | ReadMonth _ _ m _ <- e1] `shouldBe` [ym 2026 12]
    let (m2, _) = step (Answered (Ticket 0) (Right emptyMonth)) m1
        -- The week of Monday 30 November: November too, not December again.
        (_, e3) = step (Viewed WeekView Nothing) m2
    [m | ReadMonth _ _ m _ <- e3] `shouldBe` [ym 2026 11, ym 2026 11]

  it "keeps a failed read until the reader tries again, and says the sums leave it out" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "p") (Address "p") (ym 2026 12) (versionOf 1)]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, e2) = step (Answered (Ticket 0) (Left "unreachable")) m1
    e2 `shouldBe` []
    ((\s -> (s.failed, isJust s.sums)) <$> shown m2) `shouldBe` Just ([(Listed (PageId "p") (Address "p") (ym 2026 12) (versionOf 1), "unreachable")], True)
    snd (step (Viewed WeekView Nothing) m2) `shouldBe` []
    snd (step Retry m2) `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]

  it "drops what was read when the reader changes, and keeps the reads out for the reader before in flight until they answer" $ do
    let input = inputOf (serverOf startPages startSettings) 0 SheetB
        (m1, e1) = step (Clock (fromGregorian 2026 11 20)) (fst (step (Viewed YearView Nothing) (initial input)))
        (m2, _) = step (Answered (Ticket 0) (Right emptyMonth)) m1
    length [() | ReadMonth {} <- e1] `shouldBe` 3
    Map.size m2.reads `shouldBe` 1
    let (m3, e3) = step (Inputs input {reader = 1} Nothing) m2
    (m3.reads, Map.keys m3.out, Map.keys m3.dropped) `shouldBe` (mempty, [Ticket 3], [Ticket 1, Ticket 2])
    length e3 `shouldBe` 1
    -- A dropped read answers: nothing of it is kept.
    let (m4, _) = step (Answered (Ticket 1) (Right emptyMonth)) m3
    m4.reads `shouldBe` mempty

  it "reads a page again at its new address when its read made at the old one fails, and keeps nothing of that read" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, e1) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        -- The page moved, at the same version, while its read is out: not
        -- read again until that read answers.
        (m2, e2) = step (Inputs input {months = [atB]} Nothing) m1
        (m3, e3) = step (Answered (Ticket 0) (Left "Another page is at this page's address now.")) m2
    e1 `shouldBe` [ReadMonth (Ticket 0) (PageId "p") (ym 2026 12) input.settings]
    e2 `shouldBe` []
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]
    m3.reads `shouldBe` mempty
    (map snd . (\s -> s.pages) <$> shown m3) `shouldBe` Just [Reading]
    -- Its answer at the new address is kept, and shown.
    let (m4, _) = step (Answered (Ticket 1) (Right emptyMonth)) m3
    (map snd . (\s -> s.pages) <$> shown m4) `shouldBe` Just [Got emptyMonth]
    -- The page moves back: the read at the other address is not shown.
    (map snd . (\s -> s.pages) <$> shown (fst (step (Inputs input Nothing) m4))) `shouldBe` Just [Reading]

  it "forgets a read kept when an input lists its page otherwise, and reads the page again when it is listed as before" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        -- The read at A fails: the page had moved to B.
        (m2, _) = step (Answered (Ticket 0) (Left "not found")) m1
        -- Told B, then A again, while the read at B is out.
        (m3, e3) = step (Inputs input {months = [atB]} Nothing) m2
        (m4, e4) = step (Inputs input Nothing) m3
        (m5, e5) = step (Answered (Ticket 1) (Right emptyMonth)) m4
    (map snd . (\s -> s.pages) <$> shown m2) `shouldBe` Just [Failed "not found"]
    (m3.reads, e3) `shouldBe` (mempty, [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings])
    (m4.reads, e4, map snd . (\s -> s.pages) <$> shown m4) `shouldBe` (mempty, [], Just [Reading])
    -- The read at B is of another listing: the page is read at A.
    e5 `shouldBe` [ReadMonth (Ticket 2) (PageId "p") (ym 2026 12) input.settings]
    (map snd . (\s -> s.pages) <$> shown m5) `shouldBe` Just [Reading]

  it "drops a read out when an input lists its page elsewhere, even when the page is listed back as asked before the answer" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        -- Moved to B and back to A, both moves told, while the read at A
        -- is out: the read is dropped at the first, and nothing is asked
        -- until it answers.
        (m2, e2) = step (Inputs input {months = [atB]} Nothing) m1
        (m3, e3) = step (Inputs input Nothing) m2
        -- The failure the server gave while the page was at B.
        (m4, e4) = step (Answered (Ticket 0) (Left "not found")) m3
    (Map.keys m2.out, Map.keys m2.dropped, e2, e3) `shouldBe` ([], [Ticket 0], [], [])
    e4 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]
    m4.reads `shouldBe` mempty
    (map snd . (\s -> s.pages) <$> shown m4) `shouldBe` Just [Reading]

  it "shows nothing of a read kept at an address the page left and is listed at again, and reads the page there once the read at the other address answers" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Right emptyMonth)) m1
        -- Moved away: read at the new address.
        (m3, e3) = step (Inputs input {months = [atB]} Nothing) m2
        -- Moved back before that read answers: the read kept at the
        -- address listed again was forgotten at the move, and the page is
        -- not read twice at once.
        (m4, e4) = step (Inputs input Nothing) m3
        (m5, e5) = step (Answered (Ticket 1) (Left "not found")) m4
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]
    (e4, map snd . (\s -> s.pages) <$> shown m4) `shouldBe` ([], Just [Reading])
    (e5, map snd . (\s -> s.pages) <$> shown m5) `shouldBe` ([ReadMonth (Ticket 2) (PageId "p") (ym 2026 12) input.settings], Just [Reading])

  it "reads a page again under the sheet's new settings, and shows nothing of the old read meanwhile" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "p") (Address "p") (ym 2026 12) (versionOf 1)]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Right emptyMonth)) m1
        withPln = Input {reader = input.reader, sheet = input.sheet, months = input.months, settings = pln}
        (m3, e3) = step (Inputs withPln Nothing) m2
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) pln]
    (map snd . (\s -> s.pages) <$> shown m3) `shouldBe` Just [Reading]

  it "takes a new input and a day of another month in one step, and asks its reads under both" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "n") (Address "n") (ym 2026 11) (versionOf 1), Listed (PageId "d") (Address "d") (ym 2026 12) (versionOf 2)]}
        (m1, e1) = step (Clock (fromGregorian 2026 11 30)) (initial input)
        withPln = Input {reader = input.reader, sheet = input.sheet, months = input.months, settings = pln}
    e1 `shouldBe` [ReadMonth (Ticket 0) (PageId "n") (ym 2026 11) defaultSettings]
    let (m2, _) = step (Answered (Ticket 0) (Right emptyMonth)) m1
        (_, e3) = step (Inputs withPln (Just (fromGregorian 2026 12 1))) m2
    -- December, under the new settings: no read of it under the old ones.
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "d") (ym 2026 12) pln]

  it "sends one write at a time, in the order asked, and the next whatever the answer" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "d") (Address "d") (ym 2026 12) (versionOf 1)]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, e2) = step (Submitted (expenseOf 0 0 1)) m1
        (m3, e3) = step (Submitted (expenseOf 1 1 2)) m2
    e2 `shouldBe` [WriteExpense (WriteTicket 0) (expenseOf 0 0 1), TellWrites WritesNow {sending = 1, waiting = 0, notAdded = 0}]
    -- The second waits: told, as a fact of its own.
    e3 `shouldBe` [TellWrites WritesNow {sending = 1, waiting = 1, notAdded = 0}]
    let (m4, e4) = step (Wrote (WriteTicket 0) (Left (Refused "refused"))) m3
    -- The first refused, the second sent: one out and one refused, told
    -- both.
    e4 `shouldBe` [WriteExpense (WriteTicket 1) (expenseOf 1 1 2), TellWrites WritesNow {sending = 1, waiting = 0, notAdded = 1}]
    map (\a -> a.state) m4.adding `shouldBe` [NotAdded (Refused "refused"), Sending]
    -- Tried again: at the end of the queue, under a new ticket, after the
    -- one out.
    let (m5, e5) = step (AddAgain (WriteTicket 0)) m4
    e5 `shouldBe` [TellWrites WritesNow {sending = 1, waiting = 1, notAdded = 0}]
    map (\a -> (a.ticket, a.state)) m5.adding `shouldBe` [(WriteTicket 1, Sending), (WriteTicket 2, Waiting)]

  it "reads the page a write made at its new version, after the read out of it, and only then takes the expense out" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "d") (Address "d") (ym 2026 12) (versionOf 1)]}
        (m1, e1) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Submitted (expenseOf 2 0 1)) m1
    e1 `shouldBe` [ReadMonth (Ticket 0) (PageId "d") (ym 2026 12) input.settings]
    -- The write answers while the read of its page is out: that read is
    -- dropped, still in flight, and the page is read once it answers.
    let (m3, e3) = step (Wrote (WriteTicket 0) (Right (PageId "d", Address "d", versionOf 7, PageId "d"))) m2
    e3 `shouldBe` [TellWrites atRest]
    (Map.keys m3.out, Map.keys m3.dropped) `shouldBe` ([], [Ticket 0])
    map (\a -> a.state) m3.adding `shouldBe` [Added (PageId "d")]
    let (m4, e4) = step (Answered (Ticket 0) (Right emptyMonth)) m3
    e4 `shouldBe` [ReadMonth (Ticket 1) (PageId "d") (ym 2026 12) input.settings]
    map (\a -> a.state) m4.adding `shouldBe` [Added (PageId "d")]
    let (m5, e5) = step (Answered (Ticket 1) (Right emptyMonth)) m4
    e5 `shouldBe` []
    m5.adding `shouldBe` []

  it "lists a page a write made until the input lists it, and asks the host to list the pages again" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = []}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Submitted (expenseOf 2 0 1)) m1
        (m3, e3) = step (Wrote (WriteTicket 0) (Right (PageId "new", Address "new", versionOf 7, PageId "new"))) m2
    e3 `shouldBe` [ReadMonth (Ticket 0) (PageId "new") (ym 2026 12) input.settings, TellWrites atRest, ListAgain]
    months m3 `shouldBe` [Listed (PageId "new") (Address "new") (ym 2026 12) (versionOf 7)]
    let (m4, _) = step (Inputs input {months = [Listed (PageId "new") (Address "new") (ym 2026 12) (versionOf 7)]} Nothing) m3
    m4.made `shouldBe` mempty

  it "reads a page a write wrote at the address the input lists, when the page moved between the write and its answer, and asks the list again" $ do
    let atA = Listed (PageId "d") (Address "a") (ym 2026 12) (versionOf 1)
        movedWritten = Listed (PageId "d") (Address "b") (ym 2026 12) (versionOf 7)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Right emptyMonth)) m1
        (m3, _) = step (Submitted (expenseOf 2 0 1)) m2
        -- The write is made at A, at version 7; someone moves the page to
        -- B; the list is read then; and only then the write's answer comes.
        (m4, _) = step (Inputs input {months = [movedWritten]} Nothing) m3
        (m5, e5) = step (Wrote (WriteTicket 0) (Right (PageId "d", Address "a", versionOf 7, PageId "d"))) m4
    months m5 `shouldBe` [movedWritten]
    e5 `shouldBe` [TellWrites atRest, ListAgain]
    -- The list read again says the same: the page is still read at B.
    months (fst (step (Inputs input {months = [movedWritten]} Nothing) m5)) `shouldBe` [movedWritten]

  it "asks the host to list the pages again at every unconfirmed answer, though a page of its month is listed" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "d") (Address "d") (ym 2026 12) (versionOf 1)]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Submitted (expenseOf 2 0 1)) m1
        (_, e3) = step (Wrote (WriteTicket 0) (Left (Unconfirmed "The connection dropped."))) m2
    lastMay e3 `shouldBe` Just ListAgain

  it "forgets every expense at a change of reader, tells them dropped, sends nothing that waited, and sends the next write only once the one out answers" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetB) {months = []}
        (m1, _) = step (Submitted (expenseOf 2 0 1)) (initial input)
        (m2, _) = step (Submitted (expenseOf 2 0 2)) m1
        (m3, e3) = step (Inputs input {reader = 1} Nothing) m2
    -- Told as dropped, not as made: they were not saved.
    e3 `shouldBe` [TellDropped]
    (m3.adding, m3.writeAway) `shouldBe` ([], Just (WriteTicket 0))
    let (m4, e4) = step (Submitted (expenseOf 2 0 3)) m3
    e4 `shouldBe` [TellWrites WritesNow {sending = 0, waiting = 1, notAdded = 0}]
    let (_, e5) = step (Wrote (WriteTicket 0) (Right (PageId "x", Address "x", versionOf 3, PageId "x"))) m4
    e5 `shouldBe` [WriteExpense (WriteTicket 2) (expenseOf 2 0 3), TellWrites WritesNow {sending = 1, waiting = 0, notAdded = 0}]

  it "takes a month's page only while its title names the month it was read for" $ do
    monthOfPage defaultSettings (ym 2026 11) "2026-11" firstText `shouldSatisfy` isRight
    monthOfPage defaultSettings (ym 2026 11) "2026-12" firstText `shouldBe` Left "November 2026's page has another title now."

----------------------------------------------------------------------
-- The model of the server

-- | 'Sheet' is one of the server's two sheets.
data Sheet = SheetA | SheetB
  deriving stock (Eq, Ord, Show, Enum, Bounded)

sheetPage :: Sheet -> PageId
sheetPage s = PageId ("sheet-" <> show s)

-- | 'ServerPage' is a page under a sheet, as the server holds it: its
-- title, its text, its version, a number that every change of the page
-- makes new, and its place, which a move changes without making a new
-- version ('addressOf').
data ServerPage = ServerPage
  { sheet :: Sheet
  , title :: Text
  , body :: Text
  , revision :: Int
  , place :: Int
  }
  deriving stock (Eq, Show)

-- | 'Server' is the pages under the sheets, by id, the ids in the order
-- the pages were made; each sheet's settings; and the number of the next
-- version.
data Server = Server
  { onServer :: Map PageId ServerPage
  , sheetSettings :: Map Sheet Settings
  , versions :: Int
  }
  deriving stock (Show)

serverOf :: [(PageId, ServerPage)] -> Map Sheet Settings -> Server
serverOf ps settings = Server {onServer = Map.fromList ps, sheetSettings = settings, versions = 1 + foldl' max 0 [p.revision | (_, p) <- ps]}

-- | A sheet that names no currency, and one that names PLN, with
-- settlement on.
pln :: Settings
pln = defaultSettings {currency = readCurrency "PLN", settlement = True}

startSettings :: Map Sheet Settings
startSettings = Map.fromList [(SheetA, defaultSettings), (SheetB, pln)]

ym :: Integer -> Int -> YearMonth
ym = Time.YearMonth

-- | The pages the server starts with: months of 2026 and 2027 under both
-- sheets, two pages of November 2026 under the first, and a page whose
-- title is no month.
startPages :: [(PageId, ServerPage)]
startPages =
  [ (pageIdOf n, ServerPage {sheet, title, body = textAt n, revision = n, place = 0})
  | (n, (sheet, title)) <-
      zip
        [0 ..]
        ( [(SheetA, monthTitle (ym y m)) | (y, m) <- [(2026, 1), (2026, 6), (2026, 10), (2026, 11), (2026, 12), (2027, 1), (2027, 2)]]
            <> [(SheetA, "2026-11"), (SheetA, "Notes")]
            <> [(SheetB, monthTitle (ym y m)) | (y, m) <- [(2026, 11), (2026, 12), (2026, 3)]]
        )
  ]

pageIdOf :: Int -> PageId
pageIdOf n = PageId (T.justifyRight 4 '0' (show n))

-- | The text at a place among 'texts'.
textAt :: Int -> Text
textAt n = fromMaybe "" (atMay texts (n `mod` length texts))

-- | An expense, by places: of a few days of the months around the
-- reader's day (two in December, one at each end of the year), of a few
-- categories, and an amount.
expenseOf :: Int -> Int -> Int -> Expense
expenseOf d c a =
  Expense
    { day = fromMaybe (fromGregorian 2026 11 20) (atMay days (d `mod` length days))
    , category = fromMaybe "food" (atMay ["food", "home", "pets", "transport"] (c `mod` 4))
    , amount = fromIntegral a * 25
    , payer = Unknown
    , note = "n" <> show a
    , noteInlines = []
    }
  where
    days = [fromGregorian 2026 11 20, fromGregorian 2026 11 28, fromGregorian 2026 12 1, fromGregorian 2026 12 31, fromGregorian 2026 10 30, fromGregorian 2027 1 2]

-- | The host's write of an expense for a reader under a sheet, as it runs
-- on the server: the sheet's settings as they are now, the first page
-- under the sheet titled with the expense's month, in the order made, the
-- expense appended to its text ('appendExpense'), or a page made with it.
-- The second reader may not write the first sheet. The answer is the page
-- written and its new version, and the server after it; or why nothing was
-- written.
hostWrite :: Server -> Int -> Sheet -> Expense -> (Server, Either Text (PageId, Address, Version, PageId))
hostWrite server who s e
  | who == 1 && s == SheetA = (server, Left "You may not write here.")
  | otherwise = case [(pid, p) | (pid, p) <- Map.toAscList server.onServer, p.sheet == s, p.title == monthTitle month] of
      (pid, p) : _ -> case appendExpense settings month e (Just p.body) of
        Left why -> (server, Left (writeErrorText month why))
        Right text -> saved pid (p {body = text})
      [] -> case appendExpense settings month e Nothing of
        Left why -> (server, Left (writeErrorText month why))
        Right text -> saved (newPageId server) ServerPage {sheet = s, title = monthTitle month, body = text, revision = 0, place = 0}
  where
    month = dayPeriod e.day
    settings = Map.findWithDefault defaultSettings s server.sheetSettings
    saved pid p =
      let n = server.versions
       in (server {onServer = Map.insert pid p {revision = n} server.onServer, versions = n + 1}, Right (pid, addressOf pid p.place, versionOf n, pid))

-- | The id of a page made now: never one a page had before, deleted or
-- not, since every page made takes a new version number ('versions').
-- (An id counted from the number of pages came back after a delete, and
-- the page made then replaced another page of that id.)
newPageId :: Server -> PageId
newPageId server = pageIdOf (1000 + server.versions)

-- | The texts a month's page may have: a table; a table with an amount
-- written with the code PLN, which reads only where the sheet names PLN,
-- and a row whose day is no day; a page with no table; a table with a row
-- cut off by a blank line; a page too long to read; a refund.
texts :: [Text]
texts =
  [ "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 3 | food | 42.50 |  | Groceries |\n| 5 | home | 2100.00 | @ania | Rent |\n"
  , "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2 | food | 42,50 PLN |  | Market |\n| 40 | food | 1 |  | no day |\n"
  , "Notes, and no table.\n"
  , "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 1 | pets | 10 |  | Vet |\n\n| 7 | pets | 10 |  | cut off |\n"
  , "# Long\n\n" <> T.replicate 9000 "word word\n"
  , "| Day | Category | Amount |\n|---|---|--:|\n| 28 | transport | -5,00 |\n"
  ]

-- | The address of a page at a place: each page has two addresses of
-- its own, and moves between them.
addressOf :: PageId -> Int -> Address
addressOf (PageId p) n = Address (p <> "/" <> show n)

-- | The version of a page as the list gives it.
versionOf :: Int -> Version
versionOf n = Version (addUTCTime (fromIntegral n) (UTCTime (fromGregorian 2026 1 1) 0))

-- | What a read of a page at an address for a month under a reader
-- answers, as the surface makes it of the server's answer: the page's
-- table read under the settings asked for, or a refusal for a page
-- deleted, or moved away from the address, or under the first sheet for
-- the second reader, who may not view it.
answerOf :: Server -> Int -> PageId -> Address -> YearMonth -> Settings -> Either Text Month
answerOf server who page address month settings = case Map.lookup page server.onServer of
  Nothing -> Left "not found"
  Just p
    | who == 1 && p.sheet == SheetA -> Left "not found"
    | addressOf page p.place /= address -> Left "not found"
    | otherwise -> monthOfPage settings month p.title p.body

-- | The machine's input as the list of the server's pages gives it to a
-- reader, for a sheet: every page under it whose title is a month, in the
-- order made, and the sheet's settings. The second reader lists nothing
-- of the first sheet.
inputOf :: Server -> Int -> Sheet -> Input
inputOf server who s =
  Input
    { reader = who
    , sheet = sheetPage s
    , months =
        if who == 1 && s == SheetA
          then []
          else [Listed {page = pid, address = addressOf pid p.place, month = m, version = versionOf p.revision} | (pid, p) <- Map.toAscList server.onServer, p.sheet == s, Just m <- [monthOfTitle p.title]]
    , settings = Map.findWithDefault defaultSettings s server.sheetSettings
    }

-- | The first of the texts: a table.
firstText :: Text
firstText = textAt 0

emptyMonth :: Month
emptyMonth = Month {table = Nothing, rows = [], outside = []}

----------------------------------------------------------------------
-- The moves

-- | 'Move' is what happens next: the reader chooses a view; a read out
-- answers (the one at this place among those out), or fails; a page is
-- edited, made, renamed, moved or deleted on the server; a sheet's settings
-- change on the server; the list of pages is read again; another reader
-- signs in, or another sheet is shown; the reader's day moves on, or is
-- one of a week over the end of a month; the reader tries the failed
-- reads again. And for the writes: the reader adds an expense; the write
-- out answers, made, refused, or with its answer lost after the page was
-- written or before anything was; someone else saves an
-- expense on a page; the reader tries a refused expense again (the one at
-- this place among them), or discards it.
data Move
  = Show View
  | Answer Int Bool
  | Edit Int Int
  | Add Sheet Int Int
  | Rename Int (Maybe Int)
  | -- | A page moves to its other place: the page of the oldest read out,
    -- when asked and one is, so that a page moves away and back while one
    -- read is out; else the one at this place among the pages.
    Relocate Bool Int
  | -- | The page of the oldest read out moves away and back, and the list
    -- is read again after each move: four moves in one.
    Bounce
  | Delete Int
  | Settle Sheet
  | Refresh
  | -- | An input told from a list read before the reader's writes made
    -- their pages: as the server's list now, without the pages the
    -- writes made that no input has listed yet. The page view tells its
    -- input at each of its renders, and the space's pages are listed again
    -- only when asked ('ListAgain'), or at a reload.
    Lag
  | Reader Int
  | Sheet Sheet
  | Tick Integer
  | Jump Day
  | Again
  | Submit Int Int Int
  | -- | The host runs the write out on the server, and its answer is not
    -- given yet ('WriteAnswer' gives it).
    Commit
  | -- | Someone else moves the page the write out has written, between
    -- the write's commit and its answer.
    Shift
  | -- | The write out commits, someone else moves the page it wrote, and
    -- the list is read again, all before the write's answer: three moves
    -- in one.
    Sidestep
  | -- | Someone else deletes the page the write out will append to, before
    -- it commits, so that the write makes another page of the month while
    -- the input still lists the one deleted.
    Vanish
  | WriteAnswer HostAnswer
  | OtherAdd Int Int
  | TryAdding Int
  | Throw Int
  deriving stock (Show)

-- | 'HostAnswer' is how the write out answers: made, refused with nothing
-- written, or its answer lost (unconfirmed) after the host wrote the page
-- or before it wrote anything.
data HostAnswer = Written | Turned | LostAfter | LostBefore
  deriving stock (Eq, Show)

-- | The months a page may be made or renamed for, by their place.
monthAt :: Int -> YearMonth
monthAt n = ym (2026 + fromIntegral (n `div` 12)) (1 + n `mod` 12)

genMove :: Gen Move
genMove =
  frequency
    [ (3, Show <$> elements [minBound .. maxBound])
    , (12, Answer <$> choose (0, 7) <*> frequency [(6, pure True), (1, pure False)])
    , (2, Edit <$> choose (0, 30) <*> choose (0, length texts - 1))
    , (1, Add <$> elements [SheetA, SheetA, SheetB] <*> choose (8, 14) <*> choose (0, length texts - 1))
    , (1, Rename <$> choose (0, 30) <*> frequency [(3, Just <$> choose (8, 14)), (1, pure Nothing)])
    , (2, Relocate <$> frequency [(3, pure True), (1, pure False)] <*> choose (0, 30))
    , (1, pure Bounce)
    , (1, Delete <$> choose (0, 30))
    , (1, Settle <$> elements [SheetA, SheetB])
    , (3, pure Refresh)
    , (4, pure Lag)
    , (1, Reader <$> elements [0, 0, 1])
    , (1, Sheet <$> elements [SheetA, SheetA, SheetB])
    , (1, Tick <$> frequency [(3, choose (1, 6)), (1, choose (20, 70))])
    , (1, Jump <$> elements [fromGregorian 2026 10 29, fromGregorian 2026 11 30, fromGregorian 2026 12 31, fromGregorian 2027 1 1])
    , (1, pure Again)
    , (3, Submit <$> choose (0, 5) <*> choose (0, 3) <*> choose (1, 40))
    , (1, pure Commit)
    , (1, pure Shift)
    , (1, pure Sidestep)
    , (1, pure Vanish)
    , (4, WriteAnswer <$> frequency [(5, pure Written), (1, pure Turned), (1, pure LostAfter), (1, pure LostBefore)])
    , (1, OtherAdd <$> choose (0, 30) <*> choose (0, 5))
    , (1, TryAdding <$> choose (0, 2))
    , (1, Throw <$> choose (0, 2))
    ]

-- | 'Sent' is a read out, on the test's side: under which reader and
-- sheet ('era'), by which reader, of which page, at which address, month,
-- version and settings.
data Sent = Sent
  { sentEra :: Int
  , sentBy :: Int
  , page :: PageId
  , address :: Address
  , month :: YearMonth
  , version :: Version
  , settings :: Settings
  }
  deriving stock (Show)

-- | 'WriteSent' is a write out, on the test's side: under which reader and
-- sheet ('era'), by which reader, for which sheet, of which expense; and,
-- once the host has run it on the server ('Commit'), what it did there:
-- the page written with its address and version then, or why nothing was
-- written, and whether it made the page.
data WriteSent = WriteSent
  { sentEra :: Int
  , sentBy :: Int
  , sentSheet :: Sheet
  , expense :: Expense
  , committed :: Maybe (Either Text (PageId, Address, Version, PageId), Bool)
  }
  deriving stock (Show)

-- | What the test knows as the moves are played: the model; the server;
-- the reader and the sheet the input was last given; the reader's day;
-- the number of the reader and sheet ('era'), new at each change of
-- either; the reads out, and every read sent, by ticket, with the answer
-- given to it; the ticket each page's kept read came from; how many times
-- each page was read at each address, version and settings under each era, and how
-- many more reads "Try again" and dropped answers allowed; and counts for
-- the coverage.
data Sim = Sim
  { model :: Model PageId
  , server :: Server
  , signedIn :: Int
  , shownSheet :: Sheet
  , wall :: Day
  , era :: Int
  , pending :: [(Ticket, Sent)]
  , sentLog :: Map Ticket Sent
  , answers :: Map Ticket (Either Text Month)
  , origin :: Map PageId Ticket
  , obsolete :: Set Ticket
  , listedSince :: Map PageId Ticket
  -- ^ For each page, the first ticket given since the model last listed
  -- it otherwise ('months': as the input lists it, or as a write made it;
  -- another address, month or version, other settings, another reader or
  -- sheet, or not at all): what is shown of a page comes from a read made
  -- since.
  , readAgain :: Int
  -- ^ The reads out whose page an input listed otherwise than the read was
  -- asked for (another address, version, month or settings, or not at
  -- all), or under another reader or sheet, since they were asked: their
  -- answers are never kept, even when the page is listed again as it was.
  , readCounts :: Map Key Int
  , allowed :: Map Key Int
  , staleEpoch :: Int
  , oldVersion :: Int
  , movedAway :: Int
  , movedBack :: Int
  , atBound :: Int
  , failedKept :: Int
  , retried :: Int
  , epochWithOut :: Int
  , viewChanges :: Int
  , settingsReread :: Int
  , bothPagesShown :: Int
  , twoMonthWeeks :: Int
  , renamedRefused :: Int
  , deletedRead :: Int
  , movedAsks :: [(PageId, YearMonth, Settings)]
  -- ^ The reads asked in the move being played: by one action of the
  -- surface, which may be more than one step.
  , monthWithChange :: Int
  , writesOut :: [(WriteTicket, WriteSent)]
  -- ^ The writes out, of every reader and sheet.
  , asked :: [WriteTicket]
  -- ^ The tickets of the expenses asked under the era of now, in the
  -- order asked.
  , sentNow :: [WriteTicket]
  -- ^ The tickets of the writes sent under the era of now, in order.
  , answeredAt :: Map WriteTicket Ticket
  -- ^ For each write made, the first ticket a read asked after its answer
  -- could have.
  , told :: WritesNow
  -- ^ The state of the writes last told.
  , writtenPages :: Set PageId
  -- ^ The pages a write of the reader's changed: nobody else replaces
  -- their text, only adds to it.
  , writesMade :: Int
  , pagesMade :: Int
  , writesRefused :: Int
  , lostAfter :: Int
  -- ^ The writes made whose answer was lost.
  , lostBefore :: Int
  -- ^ The writes whose answer was lost before anything was written.
  , unconfirmedAgain :: Int
  -- ^ The unconfirmed expenses added again.
  , addedAgain :: Int
  , leftAfterRead :: Int
  , writeAcross :: Int
  , readOutAtWrite :: Int
  , madeReadKept :: Int
  -- ^ The reads of a page a write made, kept through an input that does
  -- not list the page yet.
  , movedAtAnswer :: Int
  -- ^ The answers of writes made whose page the input lists at another
  -- address than the answer's.
  , unconfirmedBeside :: Int
  -- ^ The unconfirmed answers of writes that made a page while the input
  -- listed another page of the month.
  }

-- | An address, a version and settings as keys of the counts.
type Address' = Text

type Version' = UTCTime

type Settings' = Text

type Key = (Int, PageId, Address', Version', Settings')

keyOf :: Int -> PageId -> Address -> Version -> Settings -> Key
keyOf e p (Address a) (Version t) s = (e, p, a, t, show s)

-- | The test's start: the surface reads the day as it starts.
start :: (Sim, [Property])
start =
  stepped
    Sim
      { model = initial (inputOf server0 0 SheetA)
      , server = server0
      , signedIn = 0
      , shownSheet = SheetA
      , wall = fromGregorian 2026 11 20
      , era = 0
      , pending = []
      , sentLog = mempty
      , answers = mempty
      , origin = mempty
      , obsolete = mempty
      , listedSince = mempty
      , readAgain = 0
      , readCounts = mempty
      , allowed = mempty
      , staleEpoch = 0
      , oldVersion = 0
      , movedAway = 0
      , movedBack = 0
      , atBound = 0
      , failedKept = 0
      , retried = 0
      , epochWithOut = 0
      , viewChanges = 0
      , settingsReread = 0
      , bothPagesShown = 0
      , twoMonthWeeks = 0
      , renamedRefused = 0
      , deletedRead = 0
      , movedAsks = []
      , monthWithChange = 0
      , writesOut = []
      , asked = []
      , sentNow = []
      , answeredAt = mempty
      , told = atRest
      , writtenPages = mempty
      , writesMade = 0
      , pagesMade = 0
      , writesRefused = 0
      , lostAfter = 0
      , lostBefore = 0
      , unconfirmedAgain = 0
      , addedAgain = 0
      , leftAfterRead = 0
      , writeAcross = 0
      , readOutAtWrite = 0
      , madeReadKept = 0
      , movedAtAnswer = 0
      , unconfirmedBeside = 0
      }
    []
    (Clock (fromGregorian 2026 11 20))
  where
    server0 = serverOf startPages startSettings

-- | The input of the moment: the server's list as the reader reads it now.
given :: Sim -> Input
given sim = inputOf sim.server sim.signedIn sim.shownSheet

-- | Step an event with the day read in place, in one step, as the surface
-- tells a change of its input or of the view.
timed :: Sim -> [Property] -> (Maybe Day -> Event PageId) -> (Sim, [Property])
timed sim checks event = stepped sim checks (event (Just sim.wall))

-- | A page of the server, by its place among the pages.
pageAt :: Sim -> Int -> Maybe PageId
pageAt sim n = fst <$> atMay (Map.toAscList sim.server.onServer) (n `mod` max 1 (Map.size sim.server.onServer))

-- | Change a page on the server: its next version.
changed :: Sim -> PageId -> (ServerPage -> ServerPage) -> Sim
changed sim pid f =
  let s = sim.server
   in sim {server = s {onServer = Map.adjust (\p -> (f p) {revision = s.versions}) pid s.onServer, versions = s.versions + 1}}

-- | Play a move, and check every read asked in it against where the move
-- left the model: a move is one action of the surface (a change of its
-- input, a choice of view, an answer), and a read asked in it under an
-- input, settings or period the same action then replaced would be
-- dropped when it answers, and the right reads would wait behind it.
play :: (Sim, [Property]) -> Move -> (Sim, [Property])
play (sim, checks) move =
  let (sim', checks') = playMove (sim {movedAsks = []}, checks) move
      model = sim'.model
      covered m = maybe False (\p -> m `elem` monthsOf p) (period model)
      wrong =
        [ a
        | a@(p, m, s) <- sim'.movedAsks
        , not (any (\l -> l.page == p && l.month == m) (months model)) || s /= model.input.settings || not (covered m)
        ]
      -- The day moved into another month in an action that changed the
      -- input or the view too.
      monthMoved =
        isJust sim.model.today
          && fmap dayPeriod sim.model.today /= (fmap dayPeriod model.today :: Maybe YearMonth)
          && (model.input /= sim.model.input || model.view /= sim.model.view)
   in ( sim' {monthWithChange = sim'.monthWithChange + (if monthMoved then 1 else 0)}
      , counterexample ("every read asked in one action is for a page listed in the input the action ended with, under its settings, for a month its period covers, after " <> show move <> ": " <> show wrong) (null wrong)
          : checks'
      )

playMove :: (Sim, [Property]) -> Move -> (Sim, [Property])
playMove (sim, checks) = \case
  Show view -> timed sim {viewChanges = sim.viewChanges + (if view /= sim.model.view then 1 else 0)} checks (Viewed view)
  Answer n ok -> case splitAt (n `mod` max 1 (length sim.pending)) sim.pending of
    (earlier, (ticket, sent) : later) ->
      let answer = if ok then answerOf sim.server sent.sentBy sent.page sent.address sent.month sent.settings else Left "unreachable"
          listed = [(l.month, l.version) | l <- months sim.model, l.page == sent.page]
          listedAt = [l.address | l <- months sim.model, l.page == sent.page]
          counted =
            sim
              { pending = earlier <> later
              , answers = Map.insert ticket answer sim.answers
              , staleEpoch = sim.staleEpoch + (if sent.sentEra /= sim.era then 1 else 0)
              , oldVersion = sim.oldVersion + (if sent.sentEra == sim.era && listed /= [(sent.month, sent.version)] then 1 else 0)
              , movedAway = sim.movedAway + (if sent.sentEra == sim.era && listed == [(sent.month, sent.version)] && listedAt /= [sent.address] then 1 else 0)
              , renamedRefused = sim.renamedRefused + (if ok && sent.sentEra == sim.era && either ("another title" `T.isInfixOf`) (const False) answer then 1 else 0)
              , deletedRead = sim.deletedRead + (if ok && sent.sentEra == sim.era && Map.notMember sent.page sim.server.onServer then 1 else 0)
              }
       in stepped counted checks (Answered ticket answer)
    _ -> (sim, checks)
  -- Someone else's save that replaces a page's text: not of a page the
  -- reader added to, whose rows are then checked.
  Edit n t -> (maybe sim (\pid -> if Set.member pid sim.writtenPages then sim else changed sim pid (\p -> p {body = textAt t})) (pageAt sim n), checks)
  Add s m t ->
    let sv = sim.server
        pid = newPageId sv
     in (sim {server = sv {onServer = Map.insert pid ServerPage {sheet = s, title = monthTitle (monthAt m), body = textAt t, revision = sv.versions, place = 0} sv.onServer, versions = sv.versions + 1}}, checks)
  -- Someone else adds an expense to a page, as another tab does.
  OtherAdd n d -> case pageAt sim n >>= \pid -> (pid,) <$> Map.lookup pid sim.server.onServer of
    Just (pid, p)
      | Just month <- monthOfTitle p.title
      , Right text <- appendExpense (Map.findWithDefault defaultSettings p.sheet sim.server.sheetSettings) month (otherExpense month d) (Just p.body) ->
          (changed sim pid (\q -> q {body = text}), checks)
    _ -> (sim, checks)
  Submit d c a -> stepped sim checks (Submitted (expenseOf d c a))
  -- The write out answers. One not committed yet runs on the server now,
  -- unless nothing was written (refused, or lost before). One committed
  -- answers what it did then: refused, it is answered as made, and lost
  -- before, as lost after.
  WriteAnswer how -> case sim.writesOut of
    (ticket, sent) : rest ->
      let ran = case (sent.committed, how) of
            (Just done, _) -> Just (sim, done)
            (Nothing, Written) -> Just (commit sim sent)
            (Nothing, LostAfter) -> Just (commit sim sent)
            (Nothing, _) -> Nothing
          (sim0, written, madeNew) = case ran of
            Just (s', (w, n)) -> (s', Just w, n)
            Nothing -> (sim, Nothing, False)
          lost = Left (Unconfirmed "The connection dropped before the answer.")
          answer = case (written, how) of
            (Nothing, Turned) -> Left (Refused "The server could not be reached.")
            (Nothing, _) -> lost
            (Just _, LostAfter) -> lost
            (Just _, LostBefore) -> lost
            (Just w, _) -> first Refused w
          ofNow = sent.sentEra == sim.era
          sending = any (\a -> a.ticket == ticket && a.state == Sending) sim.model.adding
          monthListed = [l.page | l <- sim.model.input.months, l.month == dayPeriod sent.expense.day]
          counted =
            sim0
              { writesOut = rest
              , writesMade = sim.writesMade + (if ofNow && isRight answer then 1 else 0)
              , pagesMade = sim.pagesMade + (if ofNow && madeNew && isRight answer then 1 else 0)
              , writesRefused = sim.writesRefused + (if ofNow && answer == Left (Refused "The server could not be reached.") then 1 else 0)
              , lostAfter = sim.lostAfter + (if ofNow && answer == lost && maybe False isRight written then 1 else 0)
              , lostBefore = sim.lostBefore + (if ofNow && answer == lost && isNothing written then 1 else 0)
              , readOutAtWrite = sim.readOutAtWrite + (case answer of Right (p, _, _, _) | ofNow, any (\x -> x.page == p) (Map.elems sim.model.out) -> 1; _ -> 0)
              , movedAtAnswer = sim.movedAtAnswer + (case answer of Right (p, a, _, _) | sending, any (\l -> l.page == p && l.address /= a) sim.model.input.months -> 1; _ -> 0)
              , unconfirmedBeside = sim.unconfirmedBeside + (if sending && answer == lost && madeNew && not (null monthListed) then 1 else 0)
              }
       in stepped counted checks (Wrote ticket answer)
    [] -> (sim, checks)
  Commit -> case sim.writesOut of
    (ticket, sent) : rest
      | isNothing sent.committed ->
          let (sim', done) = commit sim sent
           in (sim' {writesOut = (ticket, sent {committed = Just done}) : rest}, checks)
    _ -> (sim, checks)
  Shift -> case sim.writesOut of
    (_, WriteSent {committed = Just (Right (p, _, _, _), _)}) : _ -> (sim {server = (sim.server) {onServer = Map.adjust (\x -> x {place = 1 - x.place}) p sim.server.onServer}}, checks)
    _ -> (sim, checks)
  Sidestep -> foldl' play (sim, checks) [Commit, Shift, Refresh]
  Vanish -> case sim.writesOut of
    (_, sent) : _
      | isNothing sent.committed
      , (p, _) : _ <- [(pid, x) | (pid, x) <- Map.toAscList sim.server.onServer, x.sheet == sent.sentSheet, x.title == monthTitle (dayPeriod sent.expense.day)] ->
          (sim {server = (sim.server) {onServer = Map.delete p sim.server.onServer}}, checks)
    _ -> (sim, checks)
  TryAdding n -> case drop (n `mod` max 1 (length (refusedIn sim.model))) (refusedIn sim.model) of
    t : _ ->
      let unconfirmed = any (\a -> a.ticket == t && isUnconfirmed a.state) sim.model.adding
       in stepped sim {addedAgain = sim.addedAgain + 1, unconfirmedAgain = sim.unconfirmedAgain + (if unconfirmed then 1 else 0)} checks (AddAgain t)
    [] -> (sim, checks)
  Throw n -> case drop (n `mod` max 1 (length (refusedIn sim.model))) (refusedIn sim.model) of
    t : _ -> stepped sim checks (Discarded t)
    [] -> (sim, checks)
  Rename n target -> (maybe sim (\pid -> changed sim pid (\p -> p {title = maybe "Notes" (monthTitle . monthAt) target})) (pageAt sim n), checks)
  -- A move: the page's address changes, its version does not.
  Relocate busy n ->
    let pid = case (busy, sim.pending) of
          (True, (_, sent) : _) -> Just sent.page
          _ -> pageAt sim n
        moved p = p {place = 1 - p.place}
     in (maybe sim (\p -> sim {server = (sim.server) {onServer = Map.adjust moved p sim.server.onServer}}) pid, checks)
  Bounce -> foldl' play (sim, checks) [Relocate True 0, Refresh, Relocate True 0, Refresh]
  Delete n -> (maybe sim (\pid -> sim {server = (sim.server) {onServer = Map.delete pid sim.server.onServer}}) (pageAt sim n), checks)
  Settle s ->
    let sv = sim.server
        flipped = Map.adjust (\x -> if x == pln then defaultSettings else pln) s sv.sheetSettings
     in (sim {server = sv {sheetSettings = flipped}}, checks)
  Refresh -> timed sim checks (Inputs (given sim))
  Lag ->
    let input = given sim
        unlisted = [p | p <- Map.keys sim.model.made, not (any (\l -> l.page == p) sim.model.input.months)]
     in timed sim checks (Inputs input {months = filter (\l -> l.page `notElem` unlisted) input.months})
  Reader r -> told sim {signedIn = r} checks
  Sheet s -> told sim {shownSheet = s} checks
  -- The reader's day moves; the machine hears of it only at its next read.
  Tick days -> (sim {wall = addDays days sim.wall}, checks)
  -- The reader's day is one in a week over the end of a month.
  Jump day -> (sim {wall = day}, checks)
  Again ->
    let failed = [keyOf sim.era l.page l.address l.version sim.model.input.settings | (l, Failed _) <- maybe [] (\s -> s.pages) (shown sim.model)]
     in stepped sim {allowed = foldl' (\m k -> Map.insertWith (+) k 1 m) sim.allowed failed, retried = sim.retried + length failed} checks Retry
  where
    -- A new reader or sheet, with the list of the pages as it reads them
    -- and the day: a new era when either changed, which starts with the
    -- step that takes the new input.
    told s cs =
      let epochChanged = s.signedIn /= sim.signedIn || s.shownSheet /= sim.shownSheet
          s' =
            if epochChanged
              then s {era = s.era + 1, epochWithOut = s.epochWithOut + (if null s.pending then 0 else 1), writeAcross = s.writeAcross + (if null s.writesOut then 0 else 1), asked = [], sentNow = []}
              else s
       in timed s' cs (Inputs (given s'))

-- | Run a write out on the server, as the host does: what it did, and
-- whether it made the page. The page it wrote is one nobody else replaces
-- the text of from then on.
commit :: Sim -> WriteSent -> (Sim, (Either Text (PageId, Address, Version, PageId), Bool))
commit sim sent =
  let (server', written) = hostWrite sim.server sent.sentBy sent.sentSheet sent.expense
      madeNew = either (const False) (\(p, _, _, _) -> Map.notMember p sim.server.onServer) written
   in ( sim {server = server', writtenPages = either (const identity) (\(p, _, _, _) -> Set.insert p) written sim.writtenPages}
      , (written, madeNew)
      )

-- | Why an expense was refused, or what happened to its unconfirmed
-- write, if either.
refusalOf :: AddState -> Maybe Failure
refusalOf = \case
  NotAdded why -> Just why
  _ -> Nothing

-- | Whether an expense's write answered that it may have been made.
isUnconfirmed :: AddState -> Bool
isUnconfirmed = \case
  NotAdded (Unconfirmed _) -> True
  _ -> False

-- | The tickets of the refused and unconfirmed expenses, in order.
refusedIn :: Model c -> [WriteTicket]
refusedIn model = [a.ticket | a <- model.adding, NotAdded _ <- [a.state]]

-- | Another reader's expense, for a month: on its first day.
otherExpense :: YearMonth -> Int -> Expense
otherExpense month d = (expenseOf d 0 7) {day = periodFirstDay month, note = "other"}

-- | Step the machine with an event, carry out its effects on the test's
-- side, and check them.
stepped :: Sim -> [Property] -> Event PageId -> (Sim, [Property])
stepped sim checks event =
  let prior = sim.model
      (model, effects) = step event prior
      sim0 =
        sim
          { model
          , asked = sim.asked <> [a.ticket | a <- model.adding, a.ticket `notElem` map (\x -> x.ticket) prior.adding]
          , answeredAt = case event of
              Wrote t (Right _) -> Map.insert t prior.next sim.answeredAt
              _ -> sim.answeredAt
          }
      sim' = foldl' carry sim0 effects
      reads' = [r | r@ReadMonth {} <- effects]
      changedReads = [(p, r) | (p, r) <- Map.toList model.reads, Map.lookup p prior.reads /= Just r]
      origin' = foldl' (\o (p, _) -> case event of Answered t _ -> Map.insert p t o; _ -> o) (Map.restrictKeys sim.origin (Map.keysSet model.reads)) changedReads
      epochChanged = model.input.reader /= prior.input.reader || model.input.sheet /= prior.input.sheet
      when' = "after " <> show event
      newChecks =
        [ counterexample ("at most " <> show outAtOnce <> " reads out, never two of one page, " <> when') $
            let pages = map (\a -> a.page) (Map.elems model.out) in Map.size model.out <= outAtOnce && length pages == Set.size (Set.fromList pages)
        , counterexample ("at most " <> show outAtOnce <> " reads in flight, of every reader and sheet, never two of one page, the model's out and dropped, " <> when') $
            let pages = map (\(_, sent) -> sent.page) sim'.pending
             in (length sim'.pending <= outAtOnce && length pages == Set.size (Set.fromList pages))
                  .&&. (Set.fromList (map fst sim'.pending) === (Map.keysSet model.out <> Map.keysSet model.dropped))
        , counterexample ("each read of a page listed in a month the period covers, not held at its version under the settings of now (or of a month an unconfirmed write may have written), out under its ticket, " <> when') $
            conjoin
              [ case [l | l <- months model, l.page == p] of
                  [l] ->
                    counterexample (show (l, model.today, model.view)) $
                      (asked == l.month)
                        && (s == model.input.settings)
                        && maybe False (\per -> l.month `elem` monthsOf per) (period model)
                        && (epochChanged || not (heldIn prior {input = model.input} l) || (event == Retry && failedIn prior l) || l.page `elem` writtenOn)
                        && Map.lookup t model.out == Just Asked {page = p, address = l.address, month = l.month, version = l.version, settings = s}
                  other -> counterexample (show other) False
              | ReadMonth t p asked s <- reads'
              ]
        , counterexample ("a page read once at an address, a version and settings under one reader and sheet, and once more for each try again or answer dropped, " <> when') $
            conjoin [counterexample (show k) (n <= 1 + Map.findWithDefault 0 k allowed') | (k, n) <- Map.toList sim'.readCounts]
        , counterexample ("a read kept only from its own answer, under the reader and sheet of now, at what it was asked for, " <> when') $
            conjoin
              [ case event of
                  Answered t answer
                    | Just sent <- Map.lookup t sim.sentLog ->
                        (sent.sentEra, sent.page, sent.address, sent.month, sent.version, sent.settings, answer) === (sim'.era, p, r.address, r.month, r.version, r.settings, r.answer)
                  _ -> counterexample (show (p, r)) False
              | (p, r) <- changedReads
              ]
        , counterexample ("no answer kept to a read whose page an input listed otherwise while it was out, " <> when') $
            conjoin [counterexample (show t) (Set.notMember t sim.obsolete) | Answered t _ <- [event], not (null changedReads)]
        , counterexample ("nothing kept in the step that changes the reader or the sheet, " <> when') $
            not epochChanged || (null model.reads && all (`elem` [t | ReadMonth t _ _ _ <- reads']) (Map.keys model.out))
        , counterexample ("what is shown of a month's page is the answer to a read of it at the address and the version listed, under the settings and the reader of now, made since it was listed so, or that it is being read, " <> when') $
            conjoin
              [ counterexample (show (l, st)) $ case st of
                  Reading -> property True
                  _ -> case Map.lookup l.page origin' >>= \t -> (,,) t <$> Map.lookup t sim.sentLog <*> Map.lookup t sim'.answers of
                    Just (t, sent, answer) ->
                      (sent.sentEra, sent.address, sent.month, sent.version, sent.settings, either Failed Got answer, t >= Map.findWithDefault (Ticket 0) l.page listedSince')
                        === (sim'.era, l.address, l.month, l.version, model.input.settings, st, True)
                    Nothing -> counterexample "no answer" False
              | Just s <- [shown model]
              , (l, st) <- s.pages
              ]
        , counterexample ("a read of a page a write made kept through an input that does not list the page yet, " <> when') $
            conjoin [counterexample (show p) (Map.member p model.reads) | p <- madeUnlisted]
        , counterexample ("never two writes out, of any reader and sheet, " <> when') $
            length sim'.writesOut <= 1
        , counterexample ("the writes sent in the order the expenses were asked, each the first waiting, " <> when') $
            let sent = [(t, e) | WriteExpense t e <- effects]
                places = mapMaybe (\t -> elemIndex t sim'.asked) sim'.sentNow
             in conjoin
                  [ counterexample (show (t, model.adding)) $
                      case break (\a -> a.ticket == t) model.adding of
                        (ahead, a : _) -> a.expense == e && a.state == Sending && all (\b -> b.state /= Waiting) ahead
                        _ -> False
                  | (t, e) <- sent
                  ]
                  .&&. counterexample (show (sim'.asked, sim'.sentNow)) (and (zipWith (<) places (drop 1 places)) && length places == length sim'.sentNow)
        , counterexample ("an expense leaves only once made and a read of its page asked after its write is kept, or the period does not cover its month, and then the rows shown hold it, " <> when') $
            conjoin
              [ counterexample (show (a, Map.lookup p origin', Map.lookup a.ticket sim'.answeredAt)) $
                  if p `notElem` map (\l -> l.page) (listedIn model)
                    then property True
                    else
                      (Map.member p model.reads && maybe False (\earliest -> maybe False (>= earliest) (Map.lookup p origin')) (Map.lookup a.ticket sim'.answeredAt))
                        .&&. rowsHold model p a.expense
              | (a, Just p) <- gone
              ]
              .&&. conjoin [counterexample ("left neither made nor refused: " <> show a) False | (a, Nothing) <- gone, isNothing (refusalOf a.state)]
        , counterexample ("an unconfirmed expense: the reads kept of its month's pages dropped, to be read again, " <> when') $
            conjoin
              [ counterexample (show p) (Map.notMember p model.reads)
              | Wrote _ (Left (Unconfirmed _)) <- [event]
              , not epochChanged
              , p <- writtenOn
              ]
        , counterexample ("an unconfirmed expense never sent again by the machine itself, " <> when') $
            conjoin
              [ counterexample (show t) (t `notElem` [a.ticket | a <- prior.adding, isUnconfirmed a.state])
              | WriteExpense t _ <- effects
              ]
        , counterexample ("an unconfirmed expense counted with the refused ones for the state told, " <> when') $
            not (any (isUnconfirmed . (\a -> a.state)) model.adding) || (writesNow model).notAdded > 0
        , counterexample ("a refused or unconfirmed expense stays until it is tried again or discarded, " <> when') $
            conjoin
              [ counterexample (show a) (event == AddAgain a.ticket || event == Discarded a.ticket)
              | not epochChanged
              , a@Adding {state = NotAdded _} <- prior.adding
              , a.ticket `notElem` map (\b -> b.ticket) model.adding
              ]
        , counterexample ("a change of the reader or the sheet leaves no expense being added and sends no write, " <> when') $
            not epochChanged || (null model.adding && null [() | WriteExpense {} <- effects])
        , counterexample ("each change of the writes' counts told, and only a change; dropped in its place when a change of the reader or the sheet forgets expenses not made, " <> when') $
            let dropping = epochChanged && any (\a -> case a.state of Added _ -> False; _ -> True) prior.adding
             in ([n | TellWrites n <- effects], length [() | TellDropped <- effects])
                  === if dropping
                    then ([], 1)
                    else ([writesNow model | writesNow model /= writesNow prior], 0)
        , counterexample ("the counts told are those of the expenses out, waiting and not added, " <> when') $
            let w = writesNow model
             in (w.sending, w.waiting, w.notAdded)
                  === ( length [() | a <- model.adding, a.state == Sending]
                      , length [() | a <- model.adding, a.state == Waiting]
                      , length [() | a <- model.adding, NotAdded _ <- [a.state]]
                      )
        , counterexample ("the host asked to list the pages again, after every other effect of the step, exactly when a write's answer names a page the input does not list, or lists at another address, or is unconfirmed, " <> when') $
            let lists = length [() | ListAgain <- effects]
                sending t = any (\a -> a.ticket == t && a.state == Sending) prior.adding
                expected :: Int
                expected = case event of
                  Wrote t (Right (p, address, _, _)) | sending t, [l.address | l <- prior.input.months, l.page == p] /= [address] -> 1
                  Wrote t (Left (Unconfirmed _)) | sending t -> 1
                  _ -> 0
             in (lists === expected) .&&. counterexample (show effects) (lists == 0 || lastMay effects == Just ListAgain)
        , counterexample ("the sums shown once no page is being read, as the sums of the rows read in the period, " <> when') $
            case shown model of
              Nothing -> property True
              Just s ->
                let reading = any (\(_, st) -> st == Reading) s.pages
                 in case s.sums of
                      Nothing -> property reading
                      Just sums' -> (reading, sums'.total) === (False, sum [e.amount | (_, Got m) <- s.pages, r <- m.rows, Right e <- [r.reading], inPeriod s.period e.day])
        ]
      -- A read kept in the place of another of the page, of another
      -- address, version or settings, lets the page be read once more at
      -- those, should the list or the settings come back to them.
      replaced =
        [ keyOf sim.era p old.address old.version old.settings
        | (p, _) <- changedReads
        , Just old <- [Map.lookup p prior.reads]
        ]
      dropped =
        [ keyOf sent.sentEra sent.page sent.address sent.version sent.settings
        | Answered t _ <- [event]
        , Map.member t prior.out
        , Just sent <- [Map.lookup t sim.sentLog]
        , [(l.address, l.month, l.version) | l <- months prior, l.page == sent.page] /= [(sent.address, sent.month, sent.version)] || sent.settings /= prior.input.settings
        ]
      -- The reads allowed once more, with those this step allows: an
      -- unconfirmed write's pages are read again in the step that takes
      -- its answer.
      allowed' = foldl' (\m k -> Map.insertWith (+) k 1 m) sim'.allowed (dropped <> droppedNow <> replaced <> writtenOver <> forgotten)
      -- A write made drops the read kept of its page and the reads of it
      -- out, and an unconfirmed one those of the pages listed for its
      -- month: the page may be read once more at those.
      writtenOn = case event of
        Wrote _ (Right (p, _, _, _)) -> [p]
        Wrote t (Left (Unconfirmed _))
          | Just a <- find (\a -> a.ticket == t && a.state == Sending) prior.adding ->
              [l.page | l <- months prior, l.month == dayPeriod a.expense.day]
        _ -> []
      writtenOver =
        [ k
        | p <- writtenOn
        , k <-
            [keyOf sim.era p old.address old.version old.settings | Just old <- [Map.lookup p prior.reads], Map.notMember p model.reads]
              <> [keyOf sent.sentEra sent.page sent.address sent.version sent.settings | (t, a) <- Map.toList prior.out, a.page == p, Map.notMember t model.out, Just sent <- [Map.lookup t sim.sentLog]]
        ]
      -- A read dropped in this step, out until it answers: its page may be
      -- read once more at the same address, version and settings.
      droppedNow =
        [ keyOf sent.sentEra sent.page sent.address sent.version sent.settings
        | t <- Map.keys model.dropped
        , Map.notMember t prior.dropped
        , Just sent <- [Map.lookup t sim.sentLog]
        ]
      listedAsAsked sent =
        sent.sentEra == sim'.era
          && sent.settings == model.input.settings
          && [(l.address, l.month, l.version) | l <- months model, l.page == sent.page] == [(sent.address, sent.month, sent.version)]
      obsolete' = Set.fromList [t | (t, sent) <- sim'.pending, Set.member t sim.obsolete || not (listedAsAsked sent)]
      cameBack = [() | Answered t _ <- [event], Set.member t sim.obsolete, Just sent <- [Map.lookup t sim.sentLog], listedAsAsked sent]
      -- How the model lists a page: its address, month and version, as the
      -- input lists it or as a write made it ('months'), the settings, the
      -- reader and the sheet.
      listingIn m p = (m.input.reader, m.input.sheet, show m.input.settings :: Text, [(l.address, l.month, l.version) | l <- months m, l.page == p])
      listedSince' =
        foldl'
          (\since l -> if listingIn prior l.page /= listingIn model l.page then Map.insert l.page prior.next since else since)
          sim.listedSince
          (months model)
      -- Reads asked at an address, version and settings the page was
      -- read at before in this era, after an input listed it otherwise.
      askedAgain =
        [ ()
        | ReadMonth t p _ _ <- reads'
        , event /= Retry
        , Just sent <- [Map.lookup t sim'.sentLog]
        , Map.findWithDefault 0 (keyOf sent.sentEra p sent.address sent.version sent.settings) sim.readCounts > 0
        ]
      -- Reads forgotten in this step: the page may be read once more at
      -- what they were made for.
      forgotten =
        [ keyOf sim.era p r.address r.version r.settings
        | not epochChanged
        , (p, r) <- Map.toList prior.reads
        , Map.notMember p model.reads
        ]
      shownNow = shown model
      -- The expenses taken out in this step, by a step that changes
      -- neither the reader nor the sheet, each with the page its write
      -- made, if it was made: before the step, or by this step's answer.
      gone =
        [ (a, madeOn a)
        | not epochChanged
        , a <- prior.adding
        , a.ticket `notElem` map (\b -> b.ticket) model.adding
        ]
      -- The pages a write made, read before this step, that an input of
      -- this step, of the same reader, sheet and settings, does not list
      -- yet: their reads are of the page as the write made it.
      madeUnlisted =
        [ p
        | Inputs _ _ <- [event]
        , not epochChanged
        , model.input.settings == prior.input.settings
        , p <- Map.keys prior.reads
        , Map.member p prior.made
        , not (any (\l -> l.page == p) prior.input.months)
        , not (any (\l -> l.page == p) model.input.months)
        ]
      madeOn a = case (a.state, event) of
        (Added p, _) -> Just p
        (Sending, Wrote t (Right (p, _, _, _))) | t == a.ticket -> Just p
        _ -> Nothing
   in ( sim'
          { origin = origin'
          , listedSince = listedSince'
          , readAgain = sim'.readAgain + length askedAgain
          , obsolete = obsolete'
          , movedBack = sim'.movedBack + length cameBack
          , allowed = allowed'
          , told = fromMaybe sim'.told (lastMay (mapMaybe (\case TellWrites n -> Just n; TellDropped -> Just atRest; _ -> Nothing) effects))
          , leftAfterRead = sim'.leftAfterRead + length [() | (_, Just p) <- gone, Map.member p model.reads]
          , madeReadKept = sim'.madeReadKept + length (filter (`Map.member` model.reads) madeUnlisted)
          , atBound = sim'.atBound + (if Map.size model.out == outAtOnce then 1 else 0)
          , failedKept = sim'.failedKept + length [() | (_, Read {answer = Left _}) <- changedReads]
          , settingsReread = sim'.settingsReread + (if model.input.settings /= prior.input.settings && not epochChanged && not (null reads') then 1 else 0)
          , bothPagesShown = sim'.bothPagesShown + length [() | Just s <- [shownNow], (m, ls) <- s.doubled, let got = [l | (l, Got _) <- s.pages, l.month == m], length got >= 2, length got == length ls]
          , twoMonthWeeks = sim'.twoMonthWeeks + (case shownNow of Just s | s.period.view == WeekView, length (ordNub [l.month | (l, Got _) <- s.pages]) == 2 -> 1; _ -> 0)
          }
      , newChecks <> checks
      )

-- | Whether the rows shown hold an expense made on a page, when the page's
-- read kept is a table, the page is listed for the expense's month (it was
-- not renamed since), and the period covers the expense's day: by its
-- day, category, amount and note.
rowsHold :: Model c -> PageId -> Expense -> Property
rowsHold model p e = case shown model of
  Just s
    | Just (_, Got _) <- find (\(l, _) -> l.page == p && l.month == dayPeriod e.day) s.pages
    , inPeriod s.period e.day ->
        counterexample (show s.rows) $
          any (\(l, r) -> l.page == p && either (const False) (\x -> (x.day, x.category, x.amount, x.note) == (e.day, e.category, e.amount, e.note)) r.reading) s.rows
  _ -> property True

-- | Whether the model held a read of a listed page at its address,
-- version and month, under the settings of now, as 'shown' does.
heldIn :: Model c -> Listed -> Bool
heldIn model l = case Map.lookup l.page model.reads of
  Just r -> r.address == l.address && r.version == l.version && r.month == l.month && r.settings == model.input.settings
  Nothing -> False

-- | Whether the model held a failed read of a listed page, as "Try
-- again" reads again.
failedIn :: Model c -> Listed -> Bool
failedIn model l = heldIn model l && maybe False (isLeft . (\r -> r.answer)) (Map.lookup l.page model.reads)

-- | Carry out an effect on the test's side: a read sent under the reader
-- and sheet of the moment, at the address the input of the moment lists
-- the page at, as the surface finds the page's read in its input, and at
-- the version the model asked it at.
carry :: Sim -> Effect -> Sim
carry sim = \case
  ReadMonth t p m s ->
    let version = maybe (Version (UTCTime (fromGregorian 2026 1 1) 0)) (\a -> a.version) (Map.lookup t sim.model.out)
        address = maybe (Address "nowhere") (\a -> a.address) (Map.lookup t sim.model.out)
        sent = Sent {sentEra = sim.era, sentBy = sim.signedIn, page = p, address, month = m, version, settings = s}
     in sim
          { pending = sim.pending <> [(t, sent)]
          , sentLog = Map.insert t sent sim.sentLog
          , readCounts = Map.insertWith (+) (keyOf sim.era p address version s) 1 sim.readCounts
          , movedAsks = sim.movedAsks <> [(p, m, s)]
          }
  WriteExpense t e ->
    sim
      { writesOut = sim.writesOut <> [(t, WriteSent {sentEra = sim.era, sentBy = sim.signedIn, sentSheet = sim.shownSheet, expense = e, committed = Nothing})]
      , sentNow = sim.sentNow <> [t]
      }
  TellWrites _ -> sim
  TellDropped -> sim
  ListAgain -> sim

-- | When the events stop: every write out answers, made, then the list is
-- read again, the reader tries the failed reads again, and every read out
-- answers, until none is out. Then each page that had failed in the period
-- is read exactly once more, every page of the period shows what the
-- server holds now, and nothing is being added but what was refused.
drain :: (Sim, [Property]) -> (Sim, [Property])
drain played0 =
  let played = writeAll played0
      refreshed = play played Refresh
      failedNow = Set.fromList [l.page | Just s <- [shown (fst refreshed).model], (l, Failed _) <- s.pages]
      countsBefore = (fst refreshed).readCounts
      (sim, checks) = answerAll (play refreshed Again)
      readsAfter p = sum [n | ((e, q, _, _, _), n) <- Map.toList sim.readCounts, e == sim.era, q == p] - sum [n | ((e, q, _, _, _), n) <- Map.toList countsBefore, e == sim.era, q == p]
      expected = case shown sim.model of
        Nothing -> []
        Just s -> [(l, if unlisted l then st else either Failed Got (answerOf sim.server sim.signedIn l.page l.address l.month sim.model.input.settings)) | (l, st) <- s.pages]
      -- A page a write made, which no list the input gave has held: it
      -- stays as its write's answer gave it, with the read made after the
      -- write, until a list holds it. Deleted before any list did, it is
      -- still shown so (an accepted gap: the list without it is no new
      -- word about it).
      unlisted l = Map.member l.page sim.model.made && not (any (\x -> x.page == l.page) sim.model.input.months)
      final =
        [ counterexample "each failed page in the period read exactly once more after trying again" $
            conjoin [counterexample (show p) (readsAfter p === 1) | p <- toList failedNow]
        , counterexample "the sheet reads every page the last input lists at the address that input gives" $
            conjoin [counterexample (show l) ([x.address | x <- sim.model.input.months, x.page == l.page] `elem` [[], [l.address]]) | l <- months sim.model]
        , counterexample "every page of the period shows what the server holds now" $
            maybe [] (\s -> s.pages) (shown sim.model) === expected
        , counterexample "nothing is being added but what was refused or unconfirmed, and that is told" $
            ([a | a <- sim.model.adding, isNothing (refusal a.state)], sim.told) === ([], writesNow sim.model)
        ]
   in (sim, final <> checks)
  where
    answerAll (s, cs)
      | null s.pending && null s.writesOut = (s, cs)
      | null s.pending = answerAll (play (s, cs) (WriteAnswer Written))
      | otherwise = answerAll (play (s, cs) (Answer 0 True))
    writeAll (s, cs)
      | null s.writesOut = (s, cs)
      | otherwise = writeAll (play (s, cs) (WriteAnswer Written))
    refusal = \case
      NotAdded why -> Just why
      _ -> Nothing
