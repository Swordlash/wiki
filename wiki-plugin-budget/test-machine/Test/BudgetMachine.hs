-- | The rules of a budget sheet's reads of its months' pages
-- ("Wiki.Plugin.Budget.Machine"), over generated orders of views,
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
-- pages again, last in the step, exactly when an add's answer names a
-- page the input does not list, a write's answer a page it lists at
-- another address, or an add's answer is lost; a refused correction or
-- delete has the read kept of its page dropped, so that it is read again.
-- A correction or a delete is bound to the text its row was read from,
-- and the second property checks it against the server.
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
import Wiki.Core.Id (PageId (..))
import Wiki.Plugin.Budget.Amount (readCurrency)
import Wiki.Plugin.Budget.Format (Expense (..), Month (..), Payer (..), Row (..), RowKey (..), Settings (..), TablePlace (..), WriteError (..), YearMonth, appendExpense, defaultSettings, deleteRow, readMonth, replaceRow, rowKey, writeErrorText)
import Wiki.Plugin.Budget.Machine
import Wiki.Plugin.Budget.Sums (Period (..), Sums (..), View (..), inPeriod, monthOfTitle, monthTitle, monthsOf, periodOf)

spec :: Spec
spec = describe "Wiki.Plugin.Budget.Machine" $ do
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

  -- The corrections and the deletes, on pages with equal rows, against the
  -- same model of the server, in which someone else may correct or delete
  -- the row the reader has open or asked to change, delete it and add an
  -- identical line, or swap two headers, and the sheet's settings may
  -- change. Every check of the property above holds here too; and the
  -- rules of rows (the machine's header): every correction or delete the
  -- server applies is applied to the text its row was read from, under
  -- the settings of that read, by the test's own record of the reads, and
  -- changes the key's row and no other line; on that text it is never
  -- refused as a changed page; a row opens only from a read held, on a
  -- page whose rows are offered, bound to that read; no write of the
  -- reader's to a page, an add included, is unsettled while its rows are
  -- offered; a refused one offers Try again exactly while the read held
  -- of its page is the one it is bound to; an open row closes, saying
  -- why, when the read held of its page is not its read; the rows shown
  -- never come from the writes asked; a lost correction or delete is
  -- never sent again.
  modifyMaxSuccess (const 200) . prop "corrects or deletes the row the reader opened, or refuses, over any order of clicks, answers and changes by others" $
    forAll (scale (* 2) (listOf genEditMove)) $ \moves ->
      let played = foldl' play (startWith (serverOf editPages startSettings)) moves
          (sim, checks) = drain played
       in checkCoverage
            . cover 10 (sim.changesMade > 0) "a correction made"
            . cover 10 (sim.deletesMade > 0) "a delete made"
            . cover 5 (sim.rowGone > 0) "a correction or a delete refused: its page changed by someone else"
            . cover 1 (sim.recreatedRefused > 0) "a correction or a delete refused: its page's row deleted and added again by someone else"
            . cover 1 (sim.restoredRefused > 0) "a correction or a delete refused: its page's text restored byte for byte at another version"
            . cover 1 (sim.swappedRefused > 0) "a correction or a delete refused: its page's headers swapped by someone else"
            . cover 1 (sim.settingsRefused > 0) "a correction or a delete refused: the sheet's settings changed"
            . cover 1 (sim.addHeldClick > 0) "a click on a row whose page only an add holds, ignored"
            . cover 1 (sim.savedHeld > 0) "a row saved while another write of the reader's holds its page"
            . cover 10 (sim.openedTwin > 0) "a row opened with an equal row before it"
            . cover 5 (sim.clickBusy > 0) "a click on a row whose page's rows are not offered, ignored"
            . cover 5 (sim.clickStale > 0) "a click on a row no longer shown, ignored"
            . cover 5 (sim.closedNotice > 0) "an open row closed, saying why"
            . cover 5 (sim.changeLost > 0) "a correction or a delete whose answer was lost"
            . cover 3 (sim.changeRetried > 0) "a refused correction or delete tried again"
            . cover 5 (sim.openWhileReading > 0) "a row open while its page is read again"
            . cover 1 (sim.retriedHeld > 0) "a refused correction or delete tried again, the read held of its page its own"
            . cover 1 (sim.retriedGone > 0) "a refused correction or delete whose page was read since as another text, not tried again"
            . cover 1 (sim.answeredUnlisted > 0) "a correction or a delete made, its page no longer listed at its answer"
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
    let (m2, _) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m1
        -- The week of Monday 30 November: November too, not December again.
        (_, e3) = step (Viewed WeekView Nothing) m2
    [m | ReadMonth _ _ m _ <- e3] `shouldBe` [ym 2026 11, ym 2026 11]

  it "keeps a failed read until the reader tries again, and says the sums leave it out" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "p") (Address "p") (ym 2026 12) (versionOf 1)]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, e2) = step (Answered (Ticket 0) (NotRead "unreachable")) m1
    e2 `shouldBe` []
    ((\s -> (s.failed, isJust s.sums)) <$> shown m2) `shouldBe` Just ([(Listed (PageId "p") (Address "p") (ym 2026 12) (versionOf 1), "unreachable")], True)
    snd (step (Viewed WeekView Nothing) m2) `shouldBe` []
    snd (step Retry m2) `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]

  it "drops what was read when the reader changes, and keeps the reads out for the reader before in flight until they answer" $ do
    let input = inputOf (serverOf startPages startSettings) 0 SheetB
        (m1, e1) = step (Clock (fromGregorian 2026 11 20)) (fst (step (Viewed YearView Nothing) (initial input)))
        (m2, _) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m1
    length [() | ReadMonth {} <- e1] `shouldBe` 3
    Map.size m2.reads `shouldBe` 1
    let (m3, e3) = step (Inputs input {reader = 1} Nothing) m2
    (m3.reads, Map.keys m3.out, Map.keys m3.dropped) `shouldBe` (mempty, [Ticket 3], [Ticket 1, Ticket 2])
    length e3 `shouldBe` 1
    -- A dropped read answers: nothing of it is kept.
    let (m4, _) = step (Answered (Ticket 1) (Table "" (versionOf 1) emptyMonth)) m3
    m4.reads `shouldBe` mempty

  it "reads a page again at its new address when its read made at the old one fails, and keeps nothing of that read" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, e1) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        -- The page moved, at the same version, while its read is out: not
        -- read again until that read answers.
        (m2, e2) = step (Inputs input {months = [atB]} Nothing) m1
        (m3, e3) = step (Answered (Ticket 0) (NotRead "Another page is at this page's address now.")) m2
    e1 `shouldBe` [ReadMonth (Ticket 0) (PageId "p") (ym 2026 12) input.settings]
    e2 `shouldBe` []
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]
    m3.reads `shouldBe` mempty
    (map snd . (\s -> s.pages) <$> shown m3) `shouldBe` Just [Reading]
    -- Its answer at the new address is kept, and shown.
    let (m4, _) = step (Answered (Ticket 1) (Table "" (versionOf 1) emptyMonth)) m3
    (map snd . (\s -> s.pages) <$> shown m4) `shouldBe` Just [Got emptyMonth]
    -- The page moves back: the read at the other address is not shown.
    (map snd . (\s -> s.pages) <$> shown (fst (step (Inputs input Nothing) m4))) `shouldBe` Just [Reading]

  it "forgets a read kept when an input lists its page otherwise, and reads the page again when it is listed as before" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        -- The read at A fails: the page had moved to B.
        (m2, _) = step (Answered (Ticket 0) (NotRead "not found")) m1
        -- Told B, then A again, while the read at B is out.
        (m3, e3) = step (Inputs input {months = [atB]} Nothing) m2
        (m4, e4) = step (Inputs input Nothing) m3
        (m5, e5) = step (Answered (Ticket 1) (Table "" (versionOf 1) emptyMonth)) m4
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
        (m4, e4) = step (Answered (Ticket 0) (NotRead "not found")) m3
    (Map.keys m2.out, Map.keys m2.dropped, e2, e3) `shouldBe` ([], [Ticket 0], [], [])
    e4 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]
    m4.reads `shouldBe` mempty
    (map snd . (\s -> s.pages) <$> shown m4) `shouldBe` Just [Reading]

  it "shows nothing of a read kept at an address the page left and is listed at again, and reads the page there once the read at the other address answers" $ do
    let atA = Listed (PageId "p") (Address "a") (ym 2026 12) (versionOf 1)
        atB = Listed (PageId "p") (Address "b") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [atA]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m1
        -- Moved away: read at the new address.
        (m3, e3) = step (Inputs input {months = [atB]} Nothing) m2
        -- Moved back before that read answers: the read kept at the
        -- address listed again was forgotten at the move, and the page is
        -- not read twice at once.
        (m4, e4) = step (Inputs input Nothing) m3
        (m5, e5) = step (Answered (Ticket 1) (NotRead "not found")) m4
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) input.settings]
    (e4, map snd . (\s -> s.pages) <$> shown m4) `shouldBe` ([], Just [Reading])
    (e5, map snd . (\s -> s.pages) <$> shown m5) `shouldBe` ([ReadMonth (Ticket 2) (PageId "p") (ym 2026 12) input.settings], Just [Reading])

  it "reads a page again under the sheet's new settings, and shows nothing of the old read meanwhile" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "p") (Address "p") (ym 2026 12) (versionOf 1)]}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input)
        (m2, _) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m1
        withPln = Input {reader = input.reader, sheet = input.sheet, months = input.months, settings = pln}
        (m3, e3) = step (Inputs withPln Nothing) m2
    e3 `shouldBe` [ReadMonth (Ticket 1) (PageId "p") (ym 2026 12) pln]
    (map snd . (\s -> s.pages) <$> shown m3) `shouldBe` Just [Reading]

  it "takes a new input and a day of another month in one step, and asks its reads under both" $ do
    let input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed (PageId "n") (Address "n") (ym 2026 11) (versionOf 1), Listed (PageId "d") (Address "d") (ym 2026 12) (versionOf 2)]}
        (m1, e1) = step (Clock (fromGregorian 2026 11 30)) (initial input)
        withPln = Input {reader = input.reader, sheet = input.sheet, months = input.months, settings = pln}
    e1 `shouldBe` [ReadMonth (Ticket 0) (PageId "n") (ym 2026 11) defaultSettings]
    let (m2, _) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m1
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
    let (m4, e4) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m3
    e4 `shouldBe` [ReadMonth (Ticket 1) (PageId "d") (ym 2026 12) input.settings]
    map (\a -> a.state) m4.adding `shouldBe` [Added (PageId "d")]
    let (m5, e5) = step (Answered (Ticket 1) (Table "" (versionOf 1) emptyMonth)) m4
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
        (m2, _) = step (Answered (Ticket 0) (Table "" (versionOf 1) emptyMonth)) m1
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

  it "opens a row only from a read held, sends its correction bound to that read, offers no row of the page meanwhile, and never sends a lost one again" $ do
    let p = PageId "p"
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed p (Address "p") (ym 2026 12) (versionOf 1)]}
        bread = "| 3 | food | 4.00 |  | Bread |"
        twinsText = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n" <> bread <> "\n" <> bread <> "\n"
        twins = readOf defaultSettings (ym 2026 12) "2026-12" twinsText
        twin = RowKey bread 1 2
        new = (expenseOf 2 0 1) {day = fromGregorian 2026 12 5}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input :: Model PageId)
    -- Before the page is read, a click changes nothing.
    fst (step (EditOpened p twin) m1) `shouldBe` m1
    let (m2, _) = step (Answered (Ticket 0) twins) m1
        (m3, e3) = step (EditOpened p twin) m2
        row = RowRef p (ym 2026 12) twin twinsText (versionOf 1) defaultSettings
    e3 `shouldBe` []
    fmap (\o -> (o.row, o.asking)) m3.open `shouldBe` Just (row, Editing)
    let (m4, e4) = step (Saved 0 new) m3
    e4 `shouldBe` [WriteChange (WriteTicket 0) row new, TellWrites WritesNow {sending = 1, waiting = 0, notAdded = 0}]
    (m4.open, editable m4 p) `shouldBe` (Nothing, False)
    fst (step (DeleteAsked p (RowKey bread 0 2)) m4) `shouldBe` m4
    -- Its answer lost: kept, its page read again, not listed again, and
    -- never sent again, though the reader asks.
    let (m5, e5) = step (Wrote (WriteTicket 0) (Left (Unconfirmed "The connection dropped."))) m4
    e5 `shouldBe` [ReadMonth (Ticket 1) p (ym 2026 12) input.settings, TellWrites WritesNow {sending = 0, waiting = 0, notAdded = 1}]
    step (AddAgain (WriteTicket 0)) m5 `shouldBe` (m5, [])
    -- Its rows are offered again once the read asked after it is kept.
    editable m5 p `shouldBe` False
    let (m6, _) = step (Answered (Ticket 1) twins) m5
    editable m6 p `shouldBe` True

  it "reads the page again after a refused correction, offers Try again only while the read kept is the one the write is bound to, and Edit only once it is read" $ do
    let p = PageId "p"
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed p (Address "p") (ym 2026 12) (versionOf 1)]}
        header = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
        bread = "| 3 | food | 4.00 |  | Bread |"
        rent = "| 5 | home | 10.00 |  | Rent |"
        page t = readOf defaultSettings (ym 2026 12) "2026-12" (header <> t)
        key = RowKey bread 0 1
        new = (expenseOf 2 0 1) {day = fromGregorian 2026 12 5}
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input :: Model PageId)
        (m2, _) = step (Answered (Ticket 0) (page (bread <> "\n" <> rent <> "\n"))) m1
        (m3, _) = step (EditOpened p key) m2
        (m4, _) = step (Saved 0 new) m3
        (m5, e5) = step (Wrote (WriteTicket 0) (Left (Refused pageChanged))) m4
        ofTicket m = find (\a -> a.ticket == WriteTicket 0) m.adding
    -- The read of the page dropped, and asked again; nothing offered
    -- meanwhile.
    e5 `shouldBe` [ReadMonth (Ticket 1) p (ym 2026 12) input.settings, TellWrites WritesNow {sending = 0, waiting = 0, notAdded = 1}]
    Map.member p m5.reads `shouldBe` False
    (editable m5 p, fmap (mayAddAgain m5) (ofTicket m5)) `shouldBe` (False, Just False)
    step (AddAgain (WriteTicket 0)) m5 `shouldBe` (m5, [])
    -- The read after it is of another text: only "Discard", though the
    -- row of the key is still there, unchanged, under a paragraph added.
    let (gone, _) = step (Answered (Ticket 1) (page (bread <> "\n" <> rent <> "\n\nA paragraph.\n"))) m5
    (editable gone p, fmap (mayAddAgain gone) (ofTicket gone)) `shouldBe` (False, Just False)
    step (AddAgain (WriteTicket 0)) gone `shouldBe` (gone, [])
    editable (fst (step (Discarded (WriteTicket 0)) gone)) p `shouldBe` True
    -- The read after it is of the same text (another refusal): "Try
    -- again" sends it, bound to the same read.
    let (still, _) = step (Answered (Ticket 1) (page (bread <> "\n" <> rent <> "\n"))) m5
    fmap (mayAddAgain still) (ofTicket still) `shouldBe` Just True
    snd (step (AddAgain (WriteTicket 0)) still) `shouldBe` [WriteChange (WriteTicket 1) (RowRef p (ym 2026 12) key (header <> bread <> "\n" <> rent <> "\n") (versionOf 1) defaultSettings) new, TellWrites WritesNow {sending = 1, waiting = 0, notAdded = 0}]
    -- The same text under other settings: only "Discard".
    let (settled, _) = step (Inputs (underSettings pln input) Nothing) still
        (reread, _) = step (Answered (Ticket 2) (readOf pln (ym 2026 12) "2026-12" (header <> bread <> "\n" <> rent <> "\n"))) settled
    fmap (mayAddAgain reread) (ofTicket reread) `shouldBe` Just False

  it "closes the open row, saying why, when the read kept of its page is not the read it was opened on, though the row of its key is still there" $ do
    let p = PageId "p"
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed p (Address "p") (ym 2026 12) (versionOf 1)]}
        header = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
        bread = "| 3 | food | 4.00 |  | Bread |"
        text = header <> bread <> "\n"
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input :: Model PageId)
        (m2, _) = step (Answered (Ticket 0) (readOf defaultSettings (ym 2026 12) "2026-12" text)) m1
        (m3, _) = step (EditOpened p (RowKey bread 0 1)) m2
        -- The list gives a new version: the page is read again.
        (m4, _) = step (Inputs input {months = [Listed p (Address "p") (ym 2026 12) (versionOf 2)]} Nothing) m3
        changedNotice = Just "This expense's page changed since you saw it. Open the expense again to change it."
        answered answer = let (m, _) = step (Answered (Ticket 1) answer) m4 in (isJust m.open, m.notice)
    -- While the page is read again, the form stays.
    (isJust m4.open, m4.notice) `shouldBe` (True, Nothing)
    -- The same text at the version it was opened on: it stays.
    answered (readOf defaultSettings (ym 2026 12) "2026-12" text) `shouldBe` (True, Nothing)
    -- The same text at another version (a row deleted and an equal one
    -- added back, for one): it closes.
    answered (monthOfPage defaultSettings (ym 2026 12) "2026-12" text (versionOf 2)) `shouldBe` (False, changedNotice)
    -- An equal row added: the row's line is still there, with other
    -- counts of equal rows. The page changed; the row was not deleted.
    answered (readOf defaultSettings (ym 2026 12) "2026-12" (text <> bread <> "\n")) `shouldBe` (False, changedNotice)
    -- A read that failed says nothing of the text: it stays.
    answered (NotRead "The connection dropped.") `shouldBe` (True, Nothing)
    -- Another text with the same row: it closes.
    answered (readOf defaultSettings (ym 2026 12) "2026-12" (text <> "\nA paragraph.\n")) `shouldBe` (False, changedNotice)
    -- Another text without the row: it closes, saying the row changed.
    answered (readOf defaultSettings (ym 2026 12) "2026-12" header) `shouldBe` (False, Just "This expense was changed or deleted since you saw it.")
    -- Two headers swapped, the row's line unchanged: it closes.
    answered (readOf defaultSettings (ym 2026 12) "2026-12" (T.replace "| Category | Amount | Paid by | Note |" "| Note | Amount | Paid by | Category |" text)) `shouldBe` (False, changedNotice)
    -- The page read and renamed since the list: it closes.
    answered (readOf defaultSettings (ym 2026 12) "2027-01" text) `shouldBe` (False, Just "This expense's page is no longer this month's page.")
    -- The sheet's settings changed: it closes in the step that takes them.
    let (m5, _) = step (Inputs (underSettings pln input) Nothing) m3
    (isJust m5.open, m5.notice) `shouldBe` (False, changedNotice)

  it "offers no row of a page while an add to its month waits, is out, is refused, or is made and its page not read again, and holds no page for a month that has none" $ do
    let p = PageId "p"
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed p (Address "p") (ym 2026 12) (versionOf 1)]}
        text = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 3 | food | 4.00 |  | Bread |\n"
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input :: Model PageId)
        (m2, _) = step (Answered (Ticket 0) (readOf defaultSettings (ym 2026 12) "2026-12" text)) m1
        december = (expenseOf 2 0 1) {day = fromGregorian 2026 12 5}
        january = (expenseOf 5 0 1) {day = fromGregorian 2027 1 2}
    editable m2 p `shouldBe` True
    -- An add to a month with no page holds no page.
    editable (fst (step (Submitted january) m2)) p `shouldBe` True
    -- An add to December, out, then refused and shown, then discarded.
    let (m3, _) = step (Submitted december) m2
        (refused, _) = step (Wrote (WriteTicket 0) (Left (Refused "The server could not be reached."))) m3
    (editable m3 p, editable refused p) `shouldBe` (False, False)
    fst (step (EditOpened p (RowKey "| 3 | food | 4.00 |  | Bread |" 0 1)) m3) `shouldBe` m3
    editable (fst (step (Discarded (WriteTicket 0)) refused)) p `shouldBe` True
    -- Made: held until the page is read again.
    let (m4, _) = step (Wrote (WriteTicket 0) (Right (p, Address "p", versionOf 2, p))) m3
        (m5, _) = step (Answered (Ticket 1) (readOf defaultSettings (ym 2026 12) "2026-12" (text <> "| 2026-12-05 | food | 25.00 |  | n1 |\n"))) m4
    (editable m4 p, editable m5 p) `shouldBe` (False, True)

  it "takes out at once, reading nothing, a correction that changed no field and was answered at the version it was bound to, and lists the pages again when its page moved" $ do
    let p = PageId "p"
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [Listed p (Address "p") (ym 2026 12) (versionOf 1)]}
        bread = "| 3|food|4.00| |Bread|"
        text = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n" <> bread <> "\n"
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input :: Model PageId)
        (m2, _) = step (Answered (Ticket 0) (readOf defaultSettings (ym 2026 12) "2026-12" text)) m1
        (m3, _) = step (EditOpened p (RowKey bread 0 1)) m2
        was = maybe (panic "no row open") (\o -> o.was) m3.open
        (m4, e4) = step (Saved 0 was) m3
        row = RowRef p (ym 2026 12) (RowKey bread 0 1) text (versionOf 1) defaultSettings
    e4 `shouldBe` [WriteChange (WriteTicket 0) row was, TellWrites WritesNow {sending = 1, waiting = 0, notAdded = 0}]
    -- The host gives the text back unchanged and saves nothing: the
    -- answer is the page at the version read.
    rowChange row (Just was) defaultSettings (Just text) `shouldBe` Right text
    let (m5, e5) = step (Wrote (WriteTicket 0) (Right (p, Address "p", versionOf 1, p))) m4
    e5 `shouldBe` [TellWrites atRest]
    (m5.adding, Map.member p m5.reads, editable m5 p) `shouldBe` ([], True, True)
    -- The page moved since the input's list was read: the answer gives
    -- its address now, and the pages are listed again, though the
    -- correction wrote nothing.
    let (m5', e5') = step (Wrote (WriteTicket 0) (Right (p, Address "q", versionOf 1, p))) m4
    e5' `shouldBe` [TellWrites atRest, ListAgain]
    (m5'.adding, Map.member p m5'.reads) `shouldBe` ([], True)

  -- The case the property found (CI, 2026-12-02): a correction of a row of
  -- 0001 to the values an earlier correction gave it is sent again
  -- ('RetryBound'), and someone moves 0001 before it runs. It runs before
  -- any list is read again, writes nothing, and answers 0001 at its new
  -- address; the machine asked for no list.
  it "asks the list again when a correction that wrote nothing answers its page at another address than the input's (a case the property found)" $
    let moves = [Throw 0, Reader 0, TryAdding 0, WriteAnswer Written, Click False True 0, Restored 7, ConfirmOpen, CancelOpen, Rebuff, RetryBound 6, Act True 1 Written, Answer 7 True, Rebuff, Act True 8 Written, Answer 5 True, Restored 9, RetryBound 6, TryAdding 2, Answer 3 True, Answer 6 True, Answer 2 True, OtherRow True False 3, RetryBound 1, Click False False 5, Answer 7 True, CancelOpen, Rename 0 (Just 11), Click False True 7, SaveOpen 2 0 2, Show YearView, Refresh, Answer 7 True, Refresh, ConfirmOpen, Swap 8, Relocate False 1, SaveOpen 2 1 1, Click True False 4, Click True True 1, Submit 0 0 3]
        (_, checks) = drain (foldl' play (startWith (serverOf editPages startSettings)) moves)
     in once (conjoin (reverse checks))

  -- The case the property found (CI, 2026-12-09), shrunk: the reader
  -- corrects a row of 0000, the page is read again, and the reader opens
  -- the new row and saves it with the same values, behind a correction of
  -- 0001. The host runs the second correction, which writes nothing and
  -- answers 0000 at the version it was bound to. Someone else then deletes
  -- 0000, or deletes a row of it, before the answer arrives. The
  -- correction leaves in the step of its answer, and the read held of 0000
  -- stays: the reader's write did not change the page. The property's
  -- check compared the row with the server at the answer, not when the
  -- write ran.
  describe "takes out at once a correction that wrote nothing, though someone else changed its page before its answer (a case the property found)" $ do
    let setUp = [OtherRow False True 1, Answer 0 True, Click True False 9, SaveOpen 9 0 10, Answer 0 True, WriteAnswer Written, Click True False 8, SaveOpen 1 0 1, Answer 0 True, Click True False 3, SaveOpen 3 0 4, WriteAnswer Written]
        page = PageId "0000"
        -- Before the answer: the correction out has run, leaving 0000 as
        -- read, and answers 0000 at the version it was bound to; 0000 on
        -- the server now is not that page ('changedNow'); the read held of
        -- 0000 is of the text and the version the correction was bound to.
        -- In the step of the answer: the correction is gone, and that read
        -- is held still. Then every check of the property holds, through
        -- the drain.
        leavesAtAnswer changedNow moves =
          let played = foldl' play (startWith (serverOf editPages startSettings)) moves
              ran = fst played
              answered = play played (WriteAnswer Written)
              left = fst answered
              (_, checks) = drain answered
              bound = head [(a.ticket, r) | a <- ran.model.adding, a.state == Sending, Replace r <- [a.change]]
              readNow m = Map.lookup page m.model.reads
              textRead m = case (\x -> x.answer) <$> readNow m of
                Just (Table text version _) -> Just (text, version)
                _ -> Nothing
           in case (bound, ran.writesOut) of
                (Just (t, r), (t', WriteSent {committed = Just (Right (p, _, v, _), _)}) : _) ->
                  (t, p, v, Map.lookup t ran.ranOn, changedNow r (Map.lookup page ran.server.onServer), textRead ran) === (t', page, r.version, Just (Just (r.text, r.version)), True, Just (r.text, r.version))
                    .&&. counterexample "the correction still being added after its answer" (t `notElem` map (\a -> a.ticket) left.model.adding)
                    .&&. counterexample "the read held of its page changed at its answer" (readNow left === readNow ran)
                    .&&. conjoin (reverse checks)
                _ -> counterexample (show (bound, map fst ran.writesOut)) False
    it "deleted" $
      once (leavesAtAnswer (\_ now -> isNothing now) (setUp <> [Commit, Delete 0]))
    it "a row of it deleted" $
      once (leavesAtAnswer (\r now -> maybe False (\x -> versionOf x.revision /= r.version) now) (setUp <> [Answer 0 True, Commit, OtherRow True True 0]))

  it "refuses a stale delete of the first of two equal last rows once someone deleted it and added an equal one, the text the same again, and deletes on the version read" $ do
    let pid = PageId "p"
        bread = "| 20 | food | 4.00 |  | Bread |"
        text = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 5 | home | 10.00 |  | Rent |\n" <> bread <> "\n" <> bread <> "\n"
        server = serverOf [(pid, ServerPage {sheet = SheetA, title = "2026-11", body = text, revision = 3, place = 0})] startSettings
        listed = Listed pid (addressOf pid 0) (ym 2026 11) (versionOf 3)
        input = (inputOf server 0 SheetA) {months = [listed]}
        (m1, _) = step (Clock (fromGregorian 2026 11 20)) (initial input :: Model PageId)
        (m2, _) = step (Answered (Ticket 0) (answerOf server 0 pid listed.address listed.month defaultSettings)) m1
        (m3, _) = step (DeleteAsked pid (RowKey bread 0 2)) m2
        (_, e4) = step (Confirmed 0) m3
        first' = head [r | WriteDelete _ r <- e4]
        -- Someone else deletes the first Bread and adds an equal one at
        -- the table's end: the same bytes, at a new version.
        restoredText = recreatedText defaultSettings (ym 2026 11) True Nothing 0 text
        restoredSv = server {onServer = Map.adjust (\x -> x {body = fromMaybe "" restoredText, revision = server.versions}) pid server.onServer, versions = server.versions + 1}
        bodyNow sv = (\x -> x.body) <$> Map.lookup pid sv.onServer
    restoredText `shouldBe` Just text
    fmap (\r -> (r.text, r.version)) first' `shouldBe` Just (text, versionOf 3)
    -- The other reader's delete is done; this stale one is refused, and
    -- both rows stay: one is the other reader's new expense.
    let (afterStale, staleAnswer) = maybe (panic "no delete sent") (\r -> hostWrite restoredSv 0 SheetA (Remove r) (expenseOf 0 0 0)) first'
    staleAnswer `shouldBe` Left pageChanged
    bodyNow afterStale `shouldBe` Just text
    -- On the version read, the delete is made.
    let (afterFresh, freshAnswer) = maybe (panic "no delete sent") (\r -> hostWrite server 0 SheetA (Remove r) (expenseOf 0 0 0)) first'
    isRight freshAnswer `shouldBe` True
    bodyNow afterFresh `shouldBe` Just ("| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 5 | home | 10.00 |  | Rent |\n" <> bread <> "\n")

  it "keeps out of the pages made a page a correction wrote that the input stopped listing before the answer" $ do
    let p = PageId "p"
        listed = Listed p (Address "p") (ym 2026 12) (versionOf 1)
        input = (inputOf (serverOf startPages startSettings) 0 SheetA) {months = [listed]}
        bread = "| 3 | food | 4.00 |  | Bread |"
        oneRow = readOf defaultSettings (ym 2026 12) "2026-12" ("| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n" <> bread <> "\n")
        (m1, _) = step (Clock (fromGregorian 2026 12 3)) (initial input :: Model PageId)
        (m2, _) = step (Answered (Ticket 0) oneRow) m1
        (m3, _) = step (DeleteAsked p (RowKey bread 0 1)) m2
        (m4, _) = step (Confirmed 0) m3
        -- Someone deletes the page; the list read again leaves it out;
        -- then the delete's answer comes.
        (m5, _) = step (Inputs input {months = []} Nothing) m4
        (m6, e6) = step (Wrote (WriteTicket 0) (Right (p, Address "p", versionOf 2, p))) m5
    (m6.made, months m6, m6.adding) `shouldBe` (mempty, [], [])
    e6 `shouldBe` [TellWrites atRest]
    -- Listed, the page takes the answer's version.
    let (m5', _) = step (Wrote (WriteTicket 0) (Right (p, Address "p", versionOf 2, p))) m4
    months m5' `shouldBe` [Listed p (Address "p") (ym 2026 12) (versionOf 2)]

  it "takes a month's page only while its title names the month it was read for" $ do
    readOf defaultSettings (ym 2026 11) "2026-11" firstText `shouldSatisfy` isTable
    readOf defaultSettings (ym 2026 11) "2026-12" firstText `shouldBe` Renamed "November 2026's page has another title now."

  describe "a correction's or a delete's write (rowChange)" $ do
    let header = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
        bread = "| 3 | food | 4.00 |  | Bread |"
        rent = "| 5 | home | 10.00 |  | Rent |"
        december = ym 2026 12
        -- Two equal rows with another between them, as the reader read
        -- the page, and the first of them opened.
        read' = header <> bread <> "\n" <> rent <> "\n" <> bread <> "\n"
        first' = RowRef (PageId "p") december (RowKey bread 0 2) read' (versionOf 1) defaultSettings
        amountOnly = Expense {day = fromGregorian 2026 12 3, category = "food", amount = 500, payer = Unknown, note = "Bread", noteInlines = []}
    it "writes on the text read, under the settings read" $ do
      rowChange first' Nothing defaultSettings (Just read') `shouldBe` Right (header <> rent <> "\n" <> bread <> "\n")
      rowChange first' (Just amountOnly) defaultSettings (Just read') `shouldBe` Right (header <> "| 3 | food | 5.00 |  | Bread |\n" <> rent <> "\n" <> bread <> "\n")
    it "refuses, writing nothing, once someone deleted the row and added an identical one, though the key matches again" $ do
      -- The first Bread deleted, an identical one added at the table's end:
      -- the same line, the same count before it and in all as the key's.
      let readded = header <> rent <> "\n" <> bread <> "\n" <> bread <> "\n"
      rowChange first' Nothing defaultSettings (Just readded) `shouldBe` Left pageChanged
      rowChange first' (Just amountOnly) defaultSettings (Just readded) `shouldBe` Left pageChanged
    it "refuses, writing nothing, once someone swapped two headers, though the row's line did not change" $ do
      let swapped = T.replace "| Category | Amount | Paid by | Note |" "| Note | Amount | Paid by | Category |" read'
      rowChange first' (Just amountOnly) defaultSettings (Just swapped) `shouldBe` Left pageChanged
      rowChange first' Nothing defaultSettings (Just swapped) `shouldBe` Left pageChanged
    it "refuses, writing nothing, under other settings, or with no page's text" $ do
      rowChange first' (Just amountOnly) pln (Just read') `shouldBe` Left pageChanged
      rowChange first' Nothing defaultSettings Nothing `shouldBe` Left pageChanged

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
--
-- A correction or a delete writes exactly its row's page, as the host's
-- @Exactly@ does: a page no longer under the sheet refuses it; a page
-- whose title, trimmed, is no longer its month's refuses it; a page at
-- another version than the one its row was read at refuses it, as the
-- host's @ExactlyAt@ does; and the surface's own change of the text
-- ('rowChange') is applied to the
-- page's text and the sheet's settings now. A text equal to the page's
-- saves nothing, and the answer is the page as it is.
hostWrite :: Server -> Int -> Sheet -> Change -> Expense -> (Server, Either Text (PageId, Address, Version, PageId))
hostWrite server who s change e
  | who == 1 && s == SheetA = (server, Left "You may not write here.")
  | Replace r <- change = exactly r (rowChange r (Just e) settings . Just)
  | Remove r <- change = exactly r (rowChange r Nothing settings . Just)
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
    exactly r rewrite = case Map.lookup r.page server.onServer of
      Just p | p.sheet == s, T.strip p.title /= monthTitle r.month -> (server, Left "This page was renamed, so nothing was written.")
      Just p | p.sheet == s, versionOf p.revision /= r.version -> (server, Left pageChanged)
      Just p | p.sheet == s -> case rewrite p.body of
        Left why -> (server, Left why)
        Right text
          | text == p.body -> (server, Right (r.page, addressOf r.page p.place, versionOf p.revision, r.page))
          | otherwise -> saved r.page p {body = text}
      _ -> (server, Left "The page moved or was deleted, so nothing was written.")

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
answerOf :: Server -> Int -> PageId -> Address -> YearMonth -> Settings -> Answer
answerOf server who page address month settings = case Map.lookup page server.onServer of
  Nothing -> NotRead "not found"
  Just p
    | who == 1 && p.sheet == SheetA -> NotRead "not found"
    | addressOf page p.place /= address -> NotRead "not found"
    | otherwise -> monthOfPage settings month p.title p.body (versionOf p.revision)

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

-- | An input under other settings.
underSettings :: Settings -> Input -> Input
underSettings settings i = Input {reader = i.reader, sheet = i.sheet, months = i.months, settings}

-- | A month's page read at the version 1 ('monthOfPage').
readOf :: Settings -> YearMonth -> Text -> Text -> Answer
readOf settings month title body = monthOfPage settings month title body (versionOf 1)

-- | Whether a read answered a page's text and table.
isTable :: Answer -> Bool
isTable = \case
  Table {} -> True
  _ -> False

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
  | -- | The write out commits, someone else deletes the page it wrote, and
    -- the list is read again, all before the write's answer: so a
    -- correction or a delete answers of a page the input no longer lists.
    Unlist
  | -- | The write out is refused, the reads out answer, and the reader
    -- tries the first refused write again: so a refused correction or
    -- delete is tried again after a read of its page since.
    Rebuff
  | WriteAnswer HostAnswer
  | OtherAdd Int Int
  | TryAdding Int
  | Throw Int
  | -- | The reader looks at the rows: a later click may come from them,
    -- after they changed ('Click').
    Look
  | -- | The reader clicks "Edit" ('True') or "Delete" on a row: one of the
    -- rows shown now or, when asked, of the rows last looked at, which may
    -- be gone; the one at this place among them.
    Click Bool Bool Int
  | -- | The reader saves the open row's form, with values by places, on a
    -- day of the row's month.
    SaveOpen Int Int Int
  | -- | The reader confirms the delete asked.
    ConfirmOpen
  | -- | The reader closes the open row.
    CancelOpen
  | -- | Someone else corrects ('False') or deletes ('True') a row: on the
    -- page of the open row or of a correction or delete asked, if any,
    -- else on the page at this place; the row of that key when asked, if
    -- the page has it, else the row at this place.
    OtherRow Bool Bool Int
  | -- | Someone else deletes a row and adds an identical line as the
    -- table's last row, on the page chosen as for 'OtherRow': the key
    -- (line, count before, count in all) of the row may match again. Asked
    -- to restore ('True' first), and when the table's last two rows are
    -- equal, the row taken out is the first of those two: the page's text
    -- is then the same again, at a new version.
    Recreate Bool Bool Int
  | -- | Someone else swaps the headers of the columns Category and Note on
    -- the page chosen as for 'OtherRow': no row's line changes, and the
    -- rows read otherwise.
    Swap Int
  | -- The moves below set up on purpose cases that are rare by chance, so
    -- that 'checkCoverage' is sure of their labels after few tests.

    -- | The page of the oldest read out is renamed (to another month, or
    -- to no month), and that read answers.
    RenameOut (Maybe Int)
  | -- | The reader adds an expense; the page the write out appends to is
    -- deleted before it runs; its answer is lost after it ran.
    VanishLost Int Int Int
  | -- | The pages of an expense's month under the shown sheet are deleted,
    -- the reader adds the expense, the writes answer, made, the reads
    -- answer, and an input from a list read before the write comes: a
    -- page made, read, and not listed yet.
    Fresh Int
  | -- | The reader opens a row shown (this place among them), saves it
    -- ('True') or confirms its delete, and the write out answers so.
    Act Bool Int HostAnswer
  | -- | The reader opens a row shown to correct it, adds an expense to
    -- its month, and saves the row while the add holds its page.
    SaveBehind Int
  | -- | The reader confirms the delete of a row shown, and the write out
    -- runs, its page is deleted and the list read again before it answers.
    Orphan Int
  | -- | The reader saves a correction of a row shown, the write out is
    -- refused with nothing written, the reads out answer, and the reader
    -- tries the newest refused correction or delete again: its page read
    -- again as the same text.
    RetryBound Int
  | -- | The reader looks at the rows and opens one shown (this place
    -- among them); someone else corrects it; the list is read again and
    -- the reads answer, while the row is open; then the reader clicks a
    -- row as last looked at, which may be gone.
    Stale Int
  | -- | The reader asks to delete a row shown (this place among them);
    -- someone else restores its page's text at a new version ('Recreate');
    -- the reader confirms, and the write answers.
    Restored Int
  | -- | Another reader signs in, or another sheet is shown ('True' for
    -- the reader), two reads out answer, and the first reader or sheet
    -- comes back: answers dropped as another's.
    Switch Int
  | -- | The reader tries the newest refused correction or delete again.
    TryNewest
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
    , (1, RenameOut <$> frequency [(3, Just <$> choose (8, 14)), (1, pure Nothing)])
    , (1, VanishLost <$> choose (0, 5) <*> choose (0, 3) <*> choose (1, 40))
    , (1, Fresh <$> choose (0, 5))
    , (1, pure (Show YearView))
    , (1, pure (WriteAnswer Turned))
    , (1, Switch <$> elements [0, 1])
    , (1, Jump <$> elements [fromGregorian 2026 11 30, fromGregorian 2026 12 31])
    ]

-- | The moves of the corrections' and deletes' property: mostly the
-- reader's clicks on rows, saves, confirmations and cancels, answers of
-- reads and writes (made, refused, or lost after or before the write ran),
-- someone else correcting or deleting the row the reader has open or asked
-- to change, deleting it and adding an identical line, or swapping two
-- headers on its page, and the list read again; and, more rarely, the moves of the
-- first property that change the input, the view or the pages.
genEditMove :: Gen Move
genEditMove =
  frequency
    [ (12, Answer <$> choose (0, 7) <*> frequency [(8, pure True), (1, pure False)])
    , (2, pure Look)
    , (8, Click <$> arbitrary <*> frequency [(4, pure False), (1, pure True)] <*> choose (0, 9))
    , (5, SaveOpen <$> choose (0, 2) <*> choose (0, 1) <*> choose (0, 2))
    , (4, pure ConfirmOpen)
    , (1, pure CancelOpen)
    , (2, OtherRow <$> arbitrary <*> frequency [(3, pure True), (1, pure False)] <*> choose (0, 9))
    , (1, Recreate <$> arbitrary <*> frequency [(3, pure True), (1, pure False)] <*> choose (0, 9))
    , (1, Swap <$> choose (0, 9))
    , (6, WriteAnswer <$> frequency [(6, pure Written), (1, pure Turned), (1, pure LostAfter), (1, pure LostBefore)])
    , (1, pure Commit)
    , (1, pure Unlist)
    , (1, pure Rebuff)
    , (4, pure Refresh)
    , (1, pure Lag)
    , (1, Submit <$> choose (0, 1) <*> choose (0, 1) <*> choose (1, 3))
    , (2, TryAdding <$> choose (0, 2))
    , (1, Throw <$> choose (0, 2))
    , (1, Show <$> elements [minBound .. maxBound])
    , (1, pure Again)
    , (1, Settle <$> elements [SheetA, SheetB])
    , (1, Edit <$> choose (0, 4) <*> choose (0, length texts - 1))
    , (1, Rename <$> choose (0, 4) <*> elements [Just 10, Just 11, Nothing])
    , (1, Delete <$> choose (0, 4))
    , (1, Relocate False <$> choose (0, 4))
    , (1, Jump <$> elements [fromGregorian 2026 11 20, fromGregorian 2026 12 2, fromGregorian 2026 11 30])
    , (1, Reader <$> elements [0, 0, 0, 1])
    , (1, Sheet <$> elements [SheetA, SheetA, SheetA, SheetB])
    , (3, Act <$> arbitrary <*> choose (0, 9) <*> frequency [(4, pure Written), (1, pure Turned), (1, pure LostAfter)])
    , (1, SaveBehind <$> choose (0, 9))
    , (1, Orphan <$> choose (0, 9))
    , (1, RetryBound <$> choose (0, 9))
    , (1, Stale <$> choose (0, 9))
    , (1, Restored <$> choose (0, 9))
    ]

-- | The pages the corrections' property starts with: two pages of
-- November 2026 and one of December under the first sheet, and one of
-- November under the second, each with equal rows.
editPages :: [(PageId, ServerPage)]
editPages =
  [ (pageIdOf n, ServerPage {sheet, title, body, revision = n, place = 0})
  | (n, (sheet, title, body)) <- zip [0 ..] [(SheetA, "2026-11", twins), (SheetA, "2026-11", twinsAgain), (SheetA, "2026-12", twins), (SheetB, "2026-11", twins)]
  ]
  where
    twins = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 3 | food | 4.00 |  | Bread |\n| 3 | food | 4.00 |  | Bread |\n| 5 | home | 10.00 |  | Rent |\n| 3 | food | 4.00 |  | Bread |\n| 20 | food | 4.00 |  | Bread |\n| 20 | food | 4.00 |  | Bread |\n"
    twinsAgain = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 20 | food | 4.00 |  | Bread |\n| 20 | food | 4.00 |  | Bread |\n"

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
  , change :: Change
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
  , answers :: Map Ticket Answer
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
  , laterChecks :: [Property]
  -- ^ Checks made off the machine's steps (a write run on the server),
  -- taken into the checks at the end of the move.
  , clock :: Int
  -- ^ How many corrections and deletes of the reader's have changed a page
  -- on the server.
  , ownChanges :: [(PageId, Int)]
  -- ^ Each of those, by page, with the count after it ('clock').
  , committedAt :: Map WriteTicket Int
  -- ^ For each write run on the server, the 'clock' after it.
  , ranOn :: Map WriteTicket (Maybe (Text, Version))
  -- ^ For each correction or delete run on the server, its row's page's
  -- text and version right after the write ran ('Nothing': no such page).
  -- The write's answer tells of the page then. Someone else may change or
  -- delete the page before the answer arrives.
  , answerClock :: Map Ticket Int
  -- ^ For each read answered, the 'clock' when it was answered.
  , answerBody :: Map Ticket (Maybe (Text, Int))
  -- ^ For each read answered, the page's text on the server then.
  , openFrom :: Maybe Ticket
  -- ^ The read whose rows the open row was taken from, when it was opened.
  , keyFrom :: Map WriteTicket Ticket
  -- ^ For each correction or delete asked, the read its row's key was
  -- taken from.
  , othersChanged :: Set PageId
  , recreatedPages :: Set PageId
  -- ^ The pages on which someone else deleted a row and added it again.
  , swappedPages :: Set PageId
  -- ^ The pages on which someone else swapped two headers.
  , recreatedRefused :: Int
  -- ^ Corrections and deletes refused for a changed page, on a page whose
  -- row someone deleted and added again.
  , restoredRefused :: Int
  -- ^ Corrections and deletes refused on a page whose text is the text of
  -- their read again, at another version.
  , swappedRefused :: Int
  -- ^ Corrections and deletes refused for a changed page, on a page whose
  -- headers someone swapped.
  , settingsRefused :: Int
  -- ^ Corrections and deletes refused under other settings than their
  -- read's.
  , addHeldClick :: Int
  -- ^ Clicks on a row shown of a page only an add of the reader's holds.
  , savedHeld :: Int
  -- ^ Corrections and deletes saved from an open row while another write
  -- of the reader's held its page.
  -- ^ The pages on which someone else corrected or deleted a row.
  , seen :: [(PageId, RowKey)]
  -- ^ The rows as the reader last looked at them ('Look'): a click may
  -- come from this list after the rows changed.
  , changesMade :: Int
  , deletesMade :: Int
  , rowGone :: Int
  -- ^ Corrections and deletes refused because their row was gone.
  , openedTwin :: Int
  -- ^ Rows opened that have an equal row before them.
  , clickBusy :: Int
  -- ^ Clicks on a row shown on a page whose rows are not offered.
  , clickStale :: Int
  -- ^ Clicks on a row no longer shown.
  , closedNotice :: Int
  -- ^ Open rows closed with the notice.
  , changeLost :: Int
  -- ^ Corrections and deletes whose answer was lost.
  , changeRetried :: Int
  -- ^ Refused corrections and deletes tried again.
  , openWhileReading :: Int
  -- ^ Steps that left a row open while its page was being read again.
  , addAnswered :: Set PageId
  -- ^ The pages answers of the reader's adds named.
  , retriedHeld :: Int
  -- ^ Refused corrections and deletes tried again while a read since
  -- held their row.
  , retriedGone :: Int
  -- ^ Asks to try again a refused correction or delete whose row no read
  -- since holds, ignored.
  , answeredUnlisted :: Int
  -- ^ Corrections and deletes made whose page the input stopped listing
  -- before their answer.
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
start = startWith (serverOf startPages startSettings)

-- | The test's start on this server.
startWith :: Server -> (Sim, [Property])
startWith server0 =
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
      , laterChecks = []
      , clock = 0
      , ownChanges = []
      , committedAt = mempty
      , ranOn = mempty
      , answerClock = mempty
      , answerBody = mempty
      , openFrom = Nothing
      , keyFrom = mempty
      , othersChanged = mempty
      , recreatedPages = mempty
      , swappedPages = mempty
      , recreatedRefused = 0
      , restoredRefused = 0
      , swappedRefused = 0
      , settingsRefused = 0
      , addHeldClick = 0
      , savedHeld = 0
      , seen = []
      , changesMade = 0
      , deletesMade = 0
      , rowGone = 0
      , openedTwin = 0
      , clickBusy = 0
      , clickStale = 0
      , closedNotice = 0
      , changeLost = 0
      , changeRetried = 0
      , openWhileReading = 0
      , addAnswered = mempty
      , retriedHeld = 0
      , retriedGone = 0
      , answeredUnlisted = 0
      }
    []
    (Clock (fromGregorian 2026 11 20))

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
   in ( sim' {monthWithChange = sim'.monthWithChange + (if monthMoved then 1 else 0), laterChecks = []}
      , counterexample ("every read asked in one action is for a page listed in the input the action ended with, under its settings, for a month its period covers, after " <> show move <> ": " <> show wrong) (null wrong)
          : sim'.laterChecks
            <> checks'
      )

playMove :: (Sim, [Property]) -> Move -> (Sim, [Property])
playMove (sim, checks) = \case
  Show view -> timed sim {viewChanges = sim.viewChanges + (if view /= sim.model.view then 1 else 0)} checks (Viewed view)
  Answer n ok -> case splitAt (n `mod` max 1 (length sim.pending)) sim.pending of
    (earlier, (ticket, sent) : later) ->
      let answer = if ok then answerOf sim.server sent.sentBy sent.page sent.address sent.month sent.settings else NotRead "unreachable"
          listed = [(l.month, l.version) | l <- months sim.model, l.page == sent.page]
          listedAt = [l.address | l <- months sim.model, l.page == sent.page]
          counted =
            sim
              { pending = earlier <> later
              , answers = Map.insert ticket answer sim.answers
              , staleEpoch = sim.staleEpoch + (if sent.sentEra /= sim.era then 1 else 0)
              , oldVersion = sim.oldVersion + (if sent.sentEra == sim.era && listed /= [(sent.month, sent.version)] then 1 else 0)
              , movedAway = sim.movedAway + (if sent.sentEra == sim.era && listed == [(sent.month, sent.version)] && listedAt /= [sent.address] then 1 else 0)
              , renamedRefused = sim.renamedRefused + (if ok && sent.sentEra == sim.era && (case answer of Renamed _ -> True; _ -> False) then 1 else 0)
              , deletedRead = sim.deletedRead + (if ok && sent.sentEra == sim.era && Map.notMember sent.page sim.server.onServer then 1 else 0)
              , answerClock = Map.insert ticket sim.clock sim.answerClock
              , answerBody = Map.insert ticket ((\p -> (p.body, p.revision)) <$> Map.lookup sent.page sim.server.onServer) sim.answerBody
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
            (Nothing, Written) -> Just (commit sim ticket sent)
            (Nothing, LostAfter) -> Just (commit sim ticket sent)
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
              , changeLost = sim.changeLost + (if sending && answer == lost && sent.change /= Append then 1 else 0)
              }
       in stepped counted checks (Wrote ticket answer)
    [] -> (sim, checks)
  Commit -> case sim.writesOut of
    (ticket, sent) : rest
      | isNothing sent.committed ->
          let (sim', done) = commit sim ticket sent
           in (sim' {writesOut = (ticket, sent {committed = Just done}) : rest}, checks)
    _ -> (sim, checks)
  Shift -> case sim.writesOut of
    (_, WriteSent {committed = Just (Right (p, _, _, _), _)}) : _ -> (sim {server = (sim.server) {onServer = Map.adjust (\x -> x {place = 1 - x.place}) p sim.server.onServer}}, checks)
    _ -> (sim, checks)
  Sidestep -> foldl' play (sim, checks) [Commit, Shift, Refresh]
  Rebuff -> foldl' play (sim, checks) ([WriteAnswer Turned] <> replicate outAtOnce (Answer 0 True) <> [TryAdding 0])
  RenameOut target -> case sim.pending of
    (_, sent) : _ -> play (changed sim sent.page (\p -> p {title = maybe "Notes" (monthTitle . monthAt) target}), checks) (Answer 0 True)
    [] -> (sim, checks)
  VanishLost d c a -> foldl' play (sim, checks) [Submit d c a, Vanish, WriteAnswer LostAfter]
  Fresh d ->
    let month = dayPeriod (expenseOf d 0 1).day
        sv = sim.server
        kept = Map.filter (\x -> not (x.sheet == sim.shownSheet && x.title == monthTitle month)) sv.onServer
     in foldl' play (sim {server = sv {onServer = kept}}, checks) ([Submit d 0 1] <> replicate 3 (WriteAnswer Written) <> replicate (outAtOnce + 2) (Answer 0 True) <> [Lag])
  Act edit n how -> foldl' play (sim, checks) [Click edit False n, if edit then SaveOpen n 0 (n + 1) else ConfirmOpen, WriteAnswer how]
  SaveBehind n ->
    let (s1, c1) = play (sim, checks) (Click True False n)
     in case s1.model.open of
          Just o | o.asking == Editing -> foldl' play (stepped s1 c1 (Submitted (rowExpense o.row.month 1 1 1))) [SaveOpen 0 1 2]
          _ -> (s1, c1)
  Orphan n -> foldl' play (sim, checks) [Click False False n, ConfirmOpen, Unlist, WriteAnswer Written]
  RetryBound n -> foldl' play (sim, checks) ([Click True False n, SaveOpen 1 0 1, WriteAnswer Turned] <> replicate outAtOnce (Answer 0 True) <> [TryNewest])
  Stale n -> foldl' play (sim, checks) ([Look, Click True False n, OtherRow False True n, Refresh] <> replicate outAtOnce (Answer 0 True) <> [Click True True n])
  Restored n -> foldl' play (sim, checks) [Click False False n, Recreate True True n, ConfirmOpen, WriteAnswer Written]
  Switch k -> case k of
    0 -> foldl' play (sim, checks) [Reader 1, Answer 0 True, Answer 0 True, Reader 0]
    _ -> foldl' play (sim, checks) [Sheet SheetB, Answer 0 True, Answer 0 True, Sheet SheetA]
  TryNewest -> case lastMay [a.ticket | a <- sim.model.adding, a.change /= Append, NotAdded (Refused _) <- [a.state]] of
    Just t ->
      let row = any (\a -> a.ticket == t) sim.model.adding
       in stepped sim {addedAgain = sim.addedAgain + 1, changeRetried = sim.changeRetried + (if row then 1 else 0)} checks (AddAgain t)
    Nothing -> (sim, checks)
  Unlist ->
    let (s1, c1) = play (sim, checks) Commit
     in case s1.writesOut of
          (_, WriteSent {committed = Just (Right (p, _, _, _), _)}) : _ -> play (s1 {server = (s1.server) {onServer = Map.delete p s1.server.onServer}}, c1) Refresh
          _ -> (s1, c1)
  Vanish -> case sim.writesOut of
    (_, sent) : _
      | isNothing sent.committed
      , sent.change == Append
      , (p, _) : _ <- [(pid, x) | (pid, x) <- Map.toAscList sim.server.onServer, x.sheet == sent.sentSheet, x.title == monthTitle (dayPeriod sent.expense.day)] ->
          (sim {server = (sim.server) {onServer = Map.delete p sim.server.onServer}}, checks)
    _ -> (sim, checks)
  TryAdding n -> case drop (n `mod` max 1 (length (refusedIn sim.model))) (refusedIn sim.model) of
    t : _ ->
      let unconfirmed = any (\a -> a.ticket == t && isUnconfirmed a.state) sim.model.adding
          ofRow = any (\a -> a.ticket == t && a.change /= Append && not (isUnconfirmed a.state)) sim.model.adding
       in stepped sim {addedAgain = sim.addedAgain + 1, unconfirmedAgain = sim.unconfirmedAgain + (if unconfirmed then 1 else 0), changeRetried = sim.changeRetried + (if ofRow then 1 else 0)} checks (AddAgain t)
    [] -> (sim, checks)
  Throw n -> case drop (n `mod` max 1 (length (refusedIn sim.model))) (refusedIn sim.model) of
    t : _ -> stepped sim checks (Discarded t)
    [] -> (sim, checks)
  Look -> (sim {seen = [(l.page, rowKey r) | (l, r, _) <- readableShown sim.model]}, checks)
  Click edit old n ->
    let rows = if old then sim.seen else [(l.page, rowKey r) | (l, r, _) <- readableShown sim.model]
     in case atMay rows (n `mod` max 1 (length rows)) of
          Just (p, k) -> stepped sim checks ((if edit then EditOpened else DeleteAsked) p k)
          Nothing -> (sim, checks)
  SaveOpen d c a -> case sim.model.open of
    Just o | o.asking == Editing -> stepped sim checks (Saved o.number (rowExpense o.row.month d c a))
    _ -> (sim, checks)
  ConfirmOpen -> case sim.model.open of
    Just o | o.asking == Deleting -> stepped sim checks (Confirmed o.number)
    _ -> (sim, checks)
  CancelOpen -> maybe (sim, checks) (\o -> stepped sim checks (Closed o.number)) sim.model.open
  OtherRow deleting keyed n ->
    let target = targetOf sim
        pid = (fst <$> target) <|> pageAt sim n
     in case pid >>= \p -> (p,) <$> Map.lookup p sim.server.onServer of
          Just (p, sp)
            | Just month <- monthOfTitle sp.title
            , settings <- Map.findWithDefault defaultSettings sp.sheet sim.server.sheetSettings
            , Right m <- readMonth settings month sp.body
            , readable <- [r | r <- m.rows, isRight r.reading]
            , Just row <- (if keyed then find (\r -> Just (rowKey r) == (snd <$> target)) readable else Nothing) <|> atMay readable (n `mod` max 1 (length readable))
            , Right text <- (if deleting then deleteRow settings month (rowKey row) sp.body else replaceRow settings month (rowKey row) (otherExpense month n) sp.body) ->
                ((changed sim p (\q -> q {body = text})) {othersChanged = Set.insert p sim.othersChanged}, checks)
          _ -> (sim, checks)
  Recreate restore keyed n ->
    let target = targetOf sim
        pid = (fst <$> target) <|> pageAt sim n
     in case pid >>= \p -> (p,) <$> Map.lookup p sim.server.onServer of
          Just (p, sp)
            | Just month <- monthOfTitle sp.title
            , settings <- Map.findWithDefault defaultSettings sp.sheet sim.server.sheetSettings
            , Just text <- recreatedText settings month restore (if keyed then snd <$> target else Nothing) n sp.body ->
                ((changed sim p (\q -> q {body = text})) {othersChanged = Set.insert p sim.othersChanged, recreatedPages = Set.insert p sim.recreatedPages}, checks)
          _ -> (sim, checks)
  Swap n ->
    let pid = (fst <$> targetOf sim) <|> pageAt sim n
        headers = "| Day | Category | Amount | Paid by | Note |"
        swapped = "| Day | Note | Amount | Paid by | Category |"
        swapped' t
          | headers `T.isInfixOf` t = T.replace headers swapped t
          | otherwise = T.replace swapped headers t
     in case pid >>= \p -> (p,) <$> Map.lookup p sim.server.onServer of
          Just (p, sp) | swapped' sp.body /= sp.body -> ((changed sim p (\q -> q {body = swapped' q.body})) {othersChanged = Set.insert p sim.othersChanged, swappedPages = Set.insert p sim.swappedPages}, checks)
          _ -> (sim, checks)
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

-- | A month's page's text with a row taken out and an identical line
-- added as the table's last row ('Recreate'): the first of the table's
-- last two rows when asked to restore and they are equal (the text is
-- then the same again), else the row of the key, else the row at this
-- place.
recreatedText :: Settings -> YearMonth -> Bool -> Maybe RowKey -> Int -> Text -> Maybe Text
recreatedText settings month restore key n body = do
  m <- rightToMaybe (readMonth settings month body)
  place <- m.table
  row <- (if restore then lastTwin m.rows else Nothing) <|> (key >>= \k -> find (\r -> rowKey r == k) m.rows) <|> atMay m.rows (n `mod` max 1 (length m.rows))
  let without = [l | (i, l) <- zip [1 :: Int ..] (T.splitOn "\n" body), i /= row.line]
  pure (T.intercalate "\n" (take (place.lastLine - 1) without <> [row.source] <> drop (place.lastLine - 1) without))
  where
    lastTwin rows = case reverse rows of
      b : a : _ | a.source == b.source -> Just a
      _ -> Nothing

-- | The row someone else changes ('OtherRow', 'Recreate', 'Swap'): the
-- open row's, else the first correction's or delete's asked, by page and
-- key.
targetOf :: Sim -> Maybe (PageId, RowKey)
targetOf sim = ((\o -> (o.row.page, o.row.key)) <$> sim.model.open) <|> head [(r.page, r.key) | a <- sim.model.adding, Just r <- [rowOf a.change]]

-- | Run a write out on the server, as the host does: what it did, and
-- whether it made the page. The page it wrote is one nobody else replaces
-- the text of from then on.
--
-- A correction or a delete is checked as it runs. Its row's key was taken
-- from a read after which no correction or delete of the reader's changed
-- the page (rule 2). It is applied only to the text its row came from,
-- under the settings of that read: the test's own record of that read's
-- answer, not the text the write carries. On that text and under those
-- settings it is never refused as a changed page, and its row is found.
-- When it is written, the key's row is the only line changed, or taken
-- out.
commit :: Sim -> WriteTicket -> WriteSent -> (Sim, (Either Text (PageId, Address, Version, PageId), Bool))
commit sim ticket sent =
  let (server', written) = hostWrite sim.server sent.sentBy sent.sentSheet sent.change sent.expense
      madeNew = either (const False) (\(p, _, _, _) -> Map.notMember p sim.server.onServer) written
      settingsNow = Map.findWithDefault defaultSettings sent.sentSheet sim.server.sheetSettings
      bodyOf s p = (\x -> x.body) <$> Map.lookup p s.onServer
      changedPage = case (sent.change, written) of
        (Append, _) -> Nothing
        (_, Right (p, _, _, _)) | bodyOf sim.server p /= bodyOf server' p -> Just p
        _ -> Nothing
      keyed r removing =
        let keyRead = Map.lookup ticket sim.keyFrom
            readAt = keyRead >>= (`Map.lookup` sim.answerClock)
            bodyRead = join (keyRead >>= (`Map.lookup` sim.answerBody))
            settingsRead = (\x -> x.settings) <$> (keyRead >>= (`Map.lookup` sim.sentLog))
            ownSince = [c | (p, c) <- sim.ownChanges, p == r.page, maybe True (c >) readAt]
            bodyBefore = bodyOf sim.server r.page
            readBefore = (\x -> (x.body, x.revision)) <$> Map.lookup r.page sim.server.onServer
            sameRead = isJust bodyRead && readBefore == bodyRead && settingsRead == Just settingsNow
            restored = changedPage' && fmap fst readBefore == fmap fst bodyRead && readBefore /= bodyRead
            gone = written == Left (writeErrorText r.month RowGone)
            changedPage' = written == Left pageChanged
         in (
              [ counterexample ("a correction or a delete sent with a key from a read, after which no correction or delete of the reader's changed its page: " <> show (ticket, r, keyRead, ownSince)) (isJust readAt && null ownSince)
              , counterexample ("every correction or delete the server applied was applied to the text and the version its row came from, under the settings of that read: " <> show (r.page, written, bodyBefore, bodyRead, settingsRead, settingsNow)) (isLeft written || sameRead)
              , counterexample ("a correction or a delete on the text, the version and the settings of its read is not refused as a changed page, and finds its row: " <> show (r, written)) (not sameRead || not (gone || changedPage'))
              , counterexample ("a correction or a delete changes the key's row and no other line: " <> show (r, written)) (onlyKeyed settingsNow r removing bodyBefore (bodyOf server') written)
              ]
            , (gone || changedPage', changedPage' && settingsRead /= Just settingsNow, changedPage' && Set.member r.page sim.recreatedPages, changedPage' && Set.member r.page sim.swappedPages, restored)
            )
      (checks, (gone', bySettings, byRecreate, bySwap, byRestore)) = case sent.change of
        Append -> ([], (False, False, False, False, False))
        Replace r -> keyed r False
        Remove r -> keyed r True
      clock' = sim.clock + (if isJust changedPage then 1 else 0)
   in ( sim
          { server = server'
          , writtenPages = either (const identity) (\(p, _, _, _) -> Set.insert p) written sim.writtenPages
          , laterChecks = checks <> sim.laterChecks
          , clock = clock'
          , ownChanges = sim.ownChanges <> [(p, clock') | Just p <- [changedPage]]
          , committedAt = Map.insert ticket clock' sim.committedAt
          , ranOn = case rowOf sent.change of
              Just r -> Map.insert ticket ((\x -> (x.body, versionOf x.revision)) <$> Map.lookup r.page server'.onServer) sim.ranOn
              Nothing -> sim.ranOn
          , changesMade = sim.changesMade + (case sent.change of Replace _ | isJust changedPage -> 1; _ -> 0)
          , deletesMade = sim.deletesMade + (case sent.change of Remove _ | isJust changedPage -> 1; _ -> 0)
          , rowGone = sim.rowGone + (if gone' then 1 else 0)
          , settingsRefused = sim.settingsRefused + (if bySettings then 1 else 0)
          , recreatedRefused = sim.recreatedRefused + (if byRecreate then 1 else 0)
          , swappedRefused = sim.swappedRefused + (if bySwap then 1 else 0)
          , restoredRefused = sim.restoredRefused + (if byRestore then 1 else 0)
          }
      , (written, madeNew)
      )

-- | Whether a write's answer changed the key's row of the page as it was
-- before, and no other line: the same lines but that one, or, for a
-- delete, the lines without it. A refusal changed nothing.
onlyKeyed :: Settings -> RowRef -> Bool -> Maybe Text -> (PageId -> Maybe Text) -> Either Text (PageId, Address, Version, PageId) -> Bool
onlyKeyed settings r removing bodyBefore bodyAfter = \case
  Left _ -> True
  Right (p, _, _, _) -> case (bodyBefore, bodyAfter p) of
    (Just text, Just text')
      | Right m <- readMonth settings r.month text
      , Just row <- find (\x -> rowKey x == r.key) m.rows ->
          let ls = T.splitOn "\n" text
              ls' = T.splitOn "\n" text'
              others = [x | (i, x) <- zip [1 ..] ls, i /= row.line]
           in if removing
                then ls' == others
                else length ls' == length ls && [x | (i, x) <- zip [1 ..] ls', i /= row.line] == others
    _ -> False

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

-- | The writes a step sends: each one's ticket, what it does, and its
-- expense ('Nothing' for a delete, which sends none).
writesIn :: [Effect] -> [(WriteTicket, Change, Maybe Expense)]
writesIn effects =
  [ w
  | effect <- effects
  , w <- case effect of
      WriteExpense t e -> [(t, Append, Just e)]
      WriteChange t r e -> [(t, Replace r, Just e)]
      WriteDelete t r -> [(t, Remove r, Nothing)]
      _ -> []
  ]

-- | The row a correction or a delete writes.
rowOf :: Change -> Maybe RowRef
rowOf = \case
  Replace r -> Just r
  Remove r -> Just r
  Append -> Nothing

-- | A row's new values, by places, on a day of its month: few enough that
-- two corrections often make two equal rows.
rowExpense :: YearMonth -> Int -> Int -> Int -> Expense
rowExpense month d c a =
  Expense
    { day = addDays (fromIntegral (2 * (d `mod` 3) + 2)) (periodFirstDay month)
    , category = fromMaybe "food" (atMay ["food", "home"] (c `mod` 2))
    , amount = fromIntegral (a `mod` 3 + 1) * 400
    , payer = Unknown
    , note = "Bread"
    , noteInlines = []
    }

-- | Whether a write corrects a row.
isReplace :: Change -> Bool
isReplace = \case
  Replace _ -> True
  _ -> False

-- | The readable rows shown, each with its page and expense.
readableShown :: Model c -> [(Listed, Row, Expense)]
readableShown model = [(l, r, e) | Just s <- [shown model], (l, r) <- s.rows, Right e <- [r.reading]]

-- | Rule 2, stated apart from the machine: the rows of a page are offered
-- while no write of the page, an add included, waits, is out, is made and
-- its page not read since, or is refused, and no correction or delete of
-- the page is still out for a reader or a sheet before. An add is of the
-- page its answer named once made, and before that of every page listed
-- for its month. One whose answer did not arrive holds the page until a
-- read of it is kept.
offeredOn :: Model c -> PageId -> Bool
offeredOn model p = model.awayPage /= Just p && null [() | a <- model.adding, onPage a, holding a.state]
  where
    onPage a = case (a.state, a.change) of
      (Added q, _) -> q == p
      (_, Replace r) -> r.page == p
      (_, Remove r) -> r.page == p
      (_, Append) -> any (\l -> l.page == p && l.month == dayPeriod a.expense.day) (months model)
    holding = \case
      NotAdded (Unconfirmed _) -> not (any (\l -> l.page == p && heldIn model l) (months model))
      _ -> True

-- | Whether the rows of a page are held only by adds: offered if the
-- reader's adds are left out.
addHeld :: Model c -> PageId -> Bool
addHeld model p = not (offeredOn model p) && offeredOn model {adding = [a | a <- model.adding, a.change /= Append]} p

-- | Rule 3, stated apart from the machine: whether the read held of a
-- refused write's page is the read its row was taken from, by the test's
-- own record of the reads: the same text on the server when each was
-- answered, a table, under the same settings, which are the sheet's now.
boundIn :: Sim -> Map PageId Ticket -> Model c -> WriteTicket -> RowRef -> Bool
boundIn sim origins model t r = fromMaybe False $ do
  k <- Map.lookup t sim.keyFrom
  o <- Map.lookup r.page origins
  kSent <- Map.lookup k sim.sentLog
  answer <- Map.lookup o sim.answers
  pure
    ( isTable answer
        && Map.lookup o sim.answerBody == Map.lookup k sim.answerBody
        && kSent.settings == model.input.settings
        && any (\l -> l.page == r.page && l.month == r.month && heldIn model l) (months model)
    )

-- | The answer of the read held of a listed page, as 'shown' takes it.
heldAnswer :: Model c -> Listed -> Maybe Answer
heldAnswer model l = if heldIn model l then (\r -> r.answer) <$> Map.lookup l.page model.reads else Nothing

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
          , addAnswered = case event of
              Wrote t (Right (p, _, _, _)) | any (\a -> a.ticket == t && a.state == Sending && a.change == Append) prior.adding -> Set.insert p sim.addAnswered
              _ -> sim.addAnswered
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
                      (sent.sentEra, sent.address, sent.month, sent.version, sent.settings, answerState answer, t >= Map.findWithDefault (Ticket 0) l.page listedSince')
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
            let sent = writesIn effects
                places = mapMaybe (\t -> elemIndex t sim'.asked) sim'.sentNow
             in conjoin
                  [ counterexample (show (t, model.adding)) $
                      case break (\a -> a.ticket == t) model.adding of
                        (ahead, a : _) -> maybe True (== a.expense) e && a.change == c && a.state == Sending && all (\b -> b.state /= Waiting) ahead
                        _ -> False
                  | (t, c, e) <- sent
                  ]
                  .&&. counterexample (show (sim'.asked, sim'.sentNow)) (and (zipWith (<) places (drop 1 places)) && length places == length sim'.sentNow)
        , counterexample ("an expense leaves only once made and a read of its page asked after its write is kept, or the period does not cover its month, and then the rows shown hold it; or, a correction answered at the version it was bound to, at once, its page as it was when the write ran, " <> when') $
            conjoin
              [ counterexample (show (a, Map.lookup p origin', Map.lookup a.ticket sim'.answeredAt)) $
                  if p `notElem` map (\l -> l.page) (listedIn model)
                    then property True
                    else
                      if unwritten a
                        -- The page as the write left it on the server, not
                        -- as it is now: someone else may have changed or
                        -- deleted it between the write and its answer.
                        then counterexample "left at once though its page was written" (Map.lookup p prior.reads == Map.lookup p model.reads && maybe False (\r -> Map.lookup a.ticket sim'.ranOn == Just (Just (r.text, r.version))) (rowOf a.change))
                        else
                          (Map.member p model.reads && maybe False (\earliest -> maybe False (>= earliest) (Map.lookup p origin')) (Map.lookup a.ticket sim'.answeredAt))
                            -- The rows hold an expense added or a row
                            -- corrected, while nobody else changed a row of its
                            -- page, and no later correction or delete of the
                            -- reader's did. A delete may leave an equal row.
                            .&&. (if a.change == Append || isReplace a.change then (if Set.member p sim.othersChanged || ownAfter a.ticket p then property True else rowsHold model p a.expense) else property True)
              | (a, Just p) <- gone
              ]
              .&&. conjoin [counterexample ("left neither made nor refused: " <> show a) False | (a, Nothing) <- gone, isNothing (refusalOf a.state)]
        , counterexample ("an unconfirmed expense, or a refused correction or delete: the reads kept of the pages it may have written, or whose row may have changed, dropped, to be read again, " <> when') $
            conjoin
              [ counterexample (show p) (Map.notMember p model.reads)
              | Wrote _ (Left _) <- [event]
              , not epochChanged
              , p <- writtenOn
              ]
        , counterexample ("an unconfirmed expense never sent again by the machine itself, " <> when') $
            conjoin
              [ counterexample (show t) (t `notElem` [a.ticket | a <- prior.adding, isUnconfirmed a.state])
              | (t, _, _) <- writesIn effects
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
            not epochChanged || (null model.adding && null (writesIn effects))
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
        , counterexample ("the host asked to list the pages again, after every other effect of the step, exactly when an add's answer names a page the input does not list, or a write's a page it lists at another address, or an add is unconfirmed, " <> when') $
            let lists = length [() | ListAgain <- effects]
                sending t = any (\a -> a.ticket == t && a.state == Sending) prior.adding
                adding t = any (\a -> a.ticket == t && a.change == Append) prior.adding
                expected :: Int
                expected = case event of
                  Wrote t (Right (p, address, _, _))
                    | sending t
                    , listedAt <- [l.address | l <- prior.input.months, l.page == p]
                    , listedAt /= [address]
                    , adding t || not (null listedAt) ->
                        1
                  Wrote t (Left (Unconfirmed _)) | sending t, any (\a -> a.ticket == t && a.change == Append) prior.adding -> 1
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
        , counterexample ("rule 1: a row opened only as a row shown, readable, from a read held now, on a page whose rows are offered, with its page, month, key and values; any other click changes nothing, " <> when') $
            case event of
              EditOpened p k -> openedAs Editing p k
              DeleteAsked p k -> openedAs Deleting p k
              _ -> property True
        , counterexample ("rule 1: an open row is listed for its month, in the period, under the settings of its read, and the read held of its page is its read, or its page is being read again, or a read of it failed, " <> when') $
            case model.open of
              Nothing -> property True
              Just o ->
                counterexample (show o) $
                  any (\l -> l.page == o.row.page && l.month == o.row.month) (months model)
                    && maybe False (\per -> inPeriod per o.was.day) (period model)
                    && isNothing (otherRead o)
        , counterexample ("rule 1: an open row closed by the machine says why exactly when its page is no longer listed for its month, or, its day still shown, the read held of its page is not its read, " <> when') $
            case (prior.open, model.open) of
              (Just o, Nothing)
                | not epochChanged
                , not (answersOpen o.number) ->
                    let listed = any (\l -> l.page == o.row.page && l.month == o.row.month) (months model)
                        shownNow' = maybe False (\per -> inPeriod per o.was.day) (period model)
                     in model.notice === if not listed then Just "This expense's page is no longer this month's page." else if shownNow' then otherRead o else Nothing
              _ -> property True
        , counterexample ("rule 2: the rows of a page offered exactly while no write of it, an add included, waits, is out, is made and not read since, or is refused, " <> when') $
            conjoin [counterexample (show l.page) (editable model l.page === offeredOn model l.page) | rowsKinds, l <- months model]
        , counterexample ("rule 3: a refused correction or delete offers Try again exactly while the read held of its page is the read it is bound to, " <> when') $
            conjoin
              [ counterexample (show a) (mayAddAgain model a === boundIn sim' origin' model a.ticket r)
              | a@Adding {state = NotAdded (Refused _)} <- model.adding
              , Just r <- [rowOf a.change]
              ]
        , counterexample ("rule 3: a refused correction or delete sent again exactly when the read held of its page is the read it is bound to; any other ask to try it again changes nothing, " <> when') $
            case event of
              AddAgain t
                | Just a <- find (\a -> a.ticket == t) prior.adding
                , Just r <- rowOf a.change
                , NotAdded (Refused _) <- a.state ->
                    if boundIn sim sim.origin prior t r
                      then counterexample "sent again" (length model.adding == length prior.adding && map (\b -> b.ticket) model.adding /= map (\b -> b.ticket) prior.adding)
                      else (model, effects) === (prior, [])
              _ -> property True
        , counterexample ("rule 6: a page the input does not list is among the pages made only from an add's answer, " <> when') $
            conjoin [counterexample (show p) (Set.member p sim'.addAnswered) | p <- Map.keys model.made, not (any (\l -> l.page == p) model.input.months)]
        , counterexample ("rule 4: the rows and the sums shown do not come from the writes asked, " <> when') $
            not rowsKinds || shown model == shown model {adding = []}
        , counterexample ("rule 5: a correction or a delete whose answer did not arrive is not sent again, even when the reader asks, " <> when') $
            case event of
              AddAgain t | any (\a -> a.ticket == t && isUnconfirmed a.state && a.change /= Append) prior.adding -> (model.adding, writesIn effects) === (prior.adding, [])
              _ -> property True
        ]
      -- Whether a correction or a delete is among the writes, before or
      -- after the step: the rules of rows are checked only then.
      rowsKinds = any (\a -> a.change /= Append) (prior.adding <> model.adding)
      -- Whether the event is the reader's answer to the open row with this
      -- number.
      answersOpen n = case event of
        Closed m -> m == n
        Saved m _ -> m == n
        Confirmed m -> m == n
        EditOpened _ _ -> True
        DeleteAsked _ _ -> True
        _ -> False
      -- A click on a row: opened when the row is shown from a read held,
      -- readable, on a page whose rows are offered, bound to that read as
      -- the test recorded it (the server's text when it answered, the
      -- settings asked); else nothing changes.
      openedAs asking p k = case [(l, e) | (l, r, e) <- readableShown prior, l.page == p, rowKey r == k] of
        (l, e) : _
          | offeredOn prior p
          , Just t <- Map.lookup p sim.origin
          , Just (Just (text, revision)) <- Map.lookup t sim.answerBody
          , Just sent <- Map.lookup t sim.sentLog ->
              model.open === Just Open {number = prior.nextOpen, row = RowRef {page = p, month = l.month, key = k, text, version = versionOf revision, settings = sent.settings}, was = e, asking}
        _ -> (model, effects) === (prior, [])
      -- Why the read held of an open row's page is not the read it was
      -- opened on, in the words the reader is told, if it is not: the
      -- sheet's settings changed, or the page was read as another text or
      -- version (with or without a readable row of the key's line), under
      -- another title,
      -- or as no month.
      otherRead o
        | o.row.settings /= model.input.settings = Just "This expense's page changed since you saw it. Open the expense again to change it."
        | otherwise = case [a | l <- listedIn model, l.page == o.row.page, Just a <- [heldAnswer model l]] of
            Table t v m : _
              | t == o.row.text && v == o.row.version -> Nothing
              | any (\r -> r.source == o.row.key.source && isRight r.reading) m.rows -> Just "This expense's page changed since you saw it. Open the expense again to change it."
              | otherwise -> Just "This expense was changed or deleted since you saw it."
            Renamed _ : _ -> Just "This expense's page is no longer this month's page."
            Unreadable _ : _ -> Just "This expense's page changed since you saw it. Open the expense again to change it."
            _ -> Nothing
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
        -- A correction or a delete out for a reader or a sheet before:
        -- its page is read again, whatever the answer.
        Wrote t _ | prior.writeAway == Just t -> maybeToList prior.awayPage <> [p | Wrote _ (Right (p, _, _, _)) <- [event]]
        Wrote _ (Right (p, _, _, _)) -> [p]
        Wrote t (Left (Unconfirmed _))
          | Just a <- find (\a -> a.ticket == t && a.state == Sending) prior.adding -> case a.change of
              Append -> [l.page | l <- months prior, l.month == dayPeriod a.expense.day]
              Replace r -> [r.page]
              Remove r -> [r.page]
        -- A correction or a delete refused: its page is read again (rule 3).
        Wrote t (Left (Refused _))
          | Just a <- find (\a -> a.ticket == t && a.state == Sending) prior.adding
          , Just r <- rowOf a.change ->
              [r.page]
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
      -- Whether a correction left in this step answered at the version it
      -- was bound to: it wrote nothing.
      unwritten a = case (rowOf a.change, event) of
        (Just r, Wrote t (Right (_, _, v, _))) -> t == a.ticket && v == r.version
        _ -> False
      madeOn a = case (a.state, event) of
        (Added p, _) -> Just p
        (Sending, Wrote t (Right (p, _, _, _))) | t == a.ticket -> Just p
        _ -> Nothing
      -- The read a correction or delete asked in this step took its key
      -- from: the open row's, or, tried again, the refused one's.
      keyOf' t = case event of
        Saved _ _ -> sim.openFrom
        Confirmed _ -> sim.openFrom
        AddAgain old | t /= old -> Map.lookup old sim.keyFrom
        _ -> Nothing
      newOpen = fmap (\x -> x.number) prior.open /= fmap (\x -> x.number) model.open
      -- Whether a correction or a delete of the reader's changed the page
      -- after this write ran on the server.
      ownAfter t p = case Map.lookup t sim'.committedAt of
        Just at -> any (\(q, c) -> q == p && c > at) sim'.ownChanges
        Nothing -> p `elem` map fst sim'.ownChanges
      clicked = case event of
        EditOpened p k -> Just (p, k)
        DeleteAsked p k -> Just (p, k)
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
          , failedKept = sim'.failedKept + length [() | (_, Read {answer}) <- changedReads, not (isTable answer)]
          , settingsReread = sim'.settingsReread + (if model.input.settings /= prior.input.settings && not epochChanged && not (null reads') then 1 else 0)
          , bothPagesShown = sim'.bothPagesShown + length [() | Just s <- [shownNow], (m, ls) <- s.doubled, let got = [l | (l, Got _) <- s.pages, l.month == m], length got >= 2, length got == length ls]
          , twoMonthWeeks = sim'.twoMonthWeeks + (case shownNow of Just s | s.period.view == WeekView, length (ordNub [l.month | (l, Got _) <- s.pages]) == 2 -> 1; _ -> 0)
          , openFrom = case model.open of
              Just o | fmap (\x -> x.number) prior.open /= Just o.number -> Map.lookup o.row.page sim.origin
              _ -> sim.openFrom
          , keyFrom =
              foldl'
                (\m t -> maybe m (\r -> Map.insert t r m) (keyOf' t))
                sim.keyFrom
                [a.ticket | a <- model.adding, a.change /= Append, a.ticket `notElem` map (\b -> b.ticket) prior.adding]
          , openedTwin = sim'.openedTwin + (case (event, model.open) of (EditOpened _ _, Just o) | o.row.key.occurrence > 0, newOpen -> 1; (DeleteAsked _ _, Just o) | o.row.key.occurrence > 0, newOpen -> 1; _ -> 0)
          , clickBusy = sim'.clickBusy + length [() | Just (p, k) <- [clicked], any (\(l, r, _) -> l.page == p && rowKey r == k) (readableShown prior), not (offeredOn prior p)]
          , clickStale = sim'.clickStale + length [() | Just (p, k) <- [clicked], not (any (\(l, r, _) -> l.page == p && rowKey r == k) (readableShown prior))]
          , closedNotice = sim'.closedNotice + (if isJust model.notice && isNothing prior.notice then 1 else 0)
          , openWhileReading = sim'.openWhileReading + (case model.open of Just o | any (\l -> l.page == o.row.page && stateOf model l == Reading) (listedIn model) -> 1; _ -> 0)
          , retriedHeld = sim'.retriedHeld + length [() | AddAgain t <- [event], Just a <- [find (\a -> a.ticket == t) prior.adding], Just r <- [rowOf a.change], NotAdded (Refused _) <- [a.state], boundIn sim sim.origin prior t r]
          , retriedGone = sim'.retriedGone + length [() | AddAgain t <- [event], Just a <- [find (\a -> a.ticket == t) prior.adding], Just r <- [rowOf a.change], NotAdded (Refused _) <- [a.state], not (boundIn sim sim.origin prior t r), any (\l -> l.page == r.page && stateOf prior l /= Reading) (months prior)]
          , addHeldClick = sim'.addHeldClick + length [() | Just (p, k) <- [clicked], any (\(l, r, _) -> l.page == p && rowKey r == k) (readableShown prior), addHeld prior p]
          , savedHeld = sim'.savedHeld + length [() | Just o <- [prior.open], answersOpen o.number, isNothing (clicked), length model.adding > length prior.adding, not (offeredOn prior o.row.page)]
          , answeredUnlisted = sim'.answeredUnlisted + length [() | Wrote t (Right (p, _, _, _)) <- [event], any (\a -> a.ticket == t && a.state == Sending && a.change /= Append) prior.adding, not (any (\l -> l.page == p) prior.input.months)]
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
failedIn model l = heldIn model l && maybe False (not . isTable . (\r -> r.answer)) (Map.lookup l.page model.reads)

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
  WriteExpense t e -> written t e Append
  WriteChange t r e -> written t e (Replace r)
  WriteDelete t r -> written t (maybe (expenseOf 0 0 0) (\a -> a.expense) (find (\a -> a.ticket == t) sim.model.adding)) (Remove r)
  TellWrites _ -> sim
  TellDropped -> sim
  ListAgain -> sim
  where
    written t e change =
      sim
        { writesOut = sim.writesOut <> [(t, WriteSent {sentEra = sim.era, sentBy = sim.signedIn, sentSheet = sim.shownSheet, expense = e, change, committed = Nothing})]
        , sentNow = sim.sentNow <> [t]
        }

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
        Just s -> [(l, if unlisted l then st else answerState (answerOf sim.server sim.signedIn l.page l.address l.month sim.model.input.settings)) | (l, st) <- s.pages]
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
