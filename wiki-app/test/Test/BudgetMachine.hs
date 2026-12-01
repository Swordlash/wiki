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
module Test.BudgetMachine (spec) where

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
import Wiki.Core.Budget (Expense (..), Month (..), Row (..), Settings (..), YearMonth, defaultSettings)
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
-- title, its text (a place in 'texts'), its version, a number that every
-- change of the page makes new, and its place, which a move changes
-- without making a new version ('addressOf').
data ServerPage = ServerPage
  { sheet :: Sheet
  , title :: Text
  , body :: Int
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
  [ (pageIdOf n, ServerPage {sheet, title, body = n `mod` length texts, revision = n, place = 0})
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
    | otherwise -> maybe (Left "no text") (monthOfPage settings month p.title) (atMay texts p.body)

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
firstText = fromMaybe "" (head texts)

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
-- reads again.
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
  | Reader Int
  | Sheet Sheet
  | Tick Integer
  | Jump Day
  | Again
  deriving stock (Show)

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
    , (1, Reader <$> elements [0, 0, 1])
    , (1, Sheet <$> elements [SheetA, SheetA, SheetB])
    , (1, Tick <$> frequency [(3, choose (1, 6)), (1, choose (20, 70))])
    , (1, Jump <$> elements [fromGregorian 2026 10 29, fromGregorian 2026 11 30, fromGregorian 2026 12 31, fromGregorian 2027 1 1])
    , (1, pure Again)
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

-- | What the test knows as the moves are played: the model; the server;
-- the reader and the sheet the input was last given; the reader's day;
-- the number of the reader and sheet ('era'), new at each change of
-- either; the reads out, and every read sent, by ticket, with the answer
-- given to it; the ticket each page's kept read came from; how many times
-- each page was read at each address, version and settings under each era, and how
-- many more reads "Try again" and dropped answers allowed; and counts for
-- the coverage.
data Sim = Sim
  { model :: Model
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
  -- ^ For each page, the first ticket given since the input last listed
  -- it otherwise (another address, month or version, other settings,
  -- another reader or sheet, or not at all): what is shown of a page
  -- comes from a read made since.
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
timed :: Sim -> [Property] -> (Maybe Day -> Event) -> (Sim, [Property])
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
        , not (any (\l -> l.page == p && l.month == m) model.input.months) || s /= model.input.settings || not (covered m)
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
          listed = [(l.month, l.version) | l <- sim.model.input.months, l.page == sent.page]
          listedAt = [l.address | l <- sim.model.input.months, l.page == sent.page]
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
  Edit n t -> (maybe sim (\pid -> changed sim pid (\p -> p {body = t})) (pageAt sim n), checks)
  Add s m t ->
    let sv = sim.server
        pid = pageIdOf (1000 + Map.size sv.onServer + sv.versions)
     in (sim {server = sv {onServer = Map.insert pid ServerPage {sheet = s, title = monthTitle (monthAt m), body = t, revision = sv.versions, place = 0} sv.onServer, versions = sv.versions + 1}}, checks)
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
          s' = if epochChanged then s {era = s.era + 1, epochWithOut = s.epochWithOut + (if null s.pending then 0 else 1)} else s
       in timed s' cs (Inputs (given s'))

-- | Step the machine with an event, carry out its effects on the test's
-- side, and check them.
stepped :: Sim -> [Property] -> Event -> (Sim, [Property])
stepped sim checks event =
  let prior = sim.model
      (model, effects) = step event prior
      sim0 = sim {model}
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
        , counterexample ("each read of a page listed in a month the period covers, not held at its version under the settings of now, out under its ticket, " <> when') $
            conjoin
              [ case [l | l <- model.input.months, l.page == p] of
                  [l] ->
                    counterexample (show (l, model.today, model.view)) $
                      (asked == l.month)
                        && (s == model.input.settings)
                        && maybe False (\per -> l.month `elem` monthsOf per) (period model)
                        && (epochChanged || not (heldIn prior {input = model.input} l) || (event == Retry && failedIn prior l))
                        && Map.lookup t model.out == Just Asked {page = p, address = l.address, month = l.month, version = l.version, settings = s}
                  other -> counterexample (show other) False
              | ReadMonth t p asked s <- reads'
              ]
        , counterexample ("a page read once at an address, a version and settings under one reader and sheet, and once more for each try again or answer dropped, " <> when') $
            conjoin [counterexample (show k) (n <= 1 + Map.findWithDefault 0 k sim'.allowed) | (k, n) <- Map.toList sim'.readCounts]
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
        , [(l.address, l.month, l.version) | l <- prior.input.months, l.page == sent.page] /= [(sent.address, sent.month, sent.version)] || sent.settings /= prior.input.settings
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
          && [(l.address, l.month, l.version) | l <- model.input.months, l.page == sent.page] == [(sent.address, sent.month, sent.version)]
      obsolete' = Set.fromList [t | (t, sent) <- sim'.pending, Set.member t sim.obsolete || not (listedAsAsked sent)]
      cameBack = [() | Answered t _ <- [event], Set.member t sim.obsolete, Just sent <- [Map.lookup t sim.sentLog], listedAsAsked sent]
      -- How the input lists a page: its address, month and version,
      -- the settings, the reader and the sheet.
      listingIn m p = (m.input.reader, m.input.sheet, show m.input.settings :: Text, [(l.address, l.month, l.version) | l <- m.input.months, l.page == p])
      listedSince' =
        foldl'
          (\since l -> if listingIn prior l.page /= listingIn model l.page then Map.insert l.page prior.next since else since)
          sim.listedSince
          model.input.months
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
   in ( sim'
          { origin = origin'
          , listedSince = listedSince'
          , readAgain = sim'.readAgain + length askedAgain
          , obsolete = obsolete'
          , movedBack = sim'.movedBack + length cameBack
          , allowed = foldl' (\m k -> Map.insertWith (+) k 1 m) sim'.allowed (dropped <> droppedNow <> replaced <> forgotten)
          , atBound = sim'.atBound + (if Map.size model.out == outAtOnce then 1 else 0)
          , failedKept = sim'.failedKept + length [() | (_, Read {answer = Left _}) <- changedReads]
          , settingsReread = sim'.settingsReread + (if model.input.settings /= prior.input.settings && not epochChanged && not (null reads') then 1 else 0)
          , bothPagesShown = sim'.bothPagesShown + length [() | Just s <- [shownNow], (m, ls) <- s.doubled, let got = [l | (l, Got _) <- s.pages, l.month == m], length got >= 2, length got == length ls]
          , twoMonthWeeks = sim'.twoMonthWeeks + (case shownNow of Just s | s.period.view == WeekView, length (ordNub [l.month | (l, Got _) <- s.pages]) == 2 -> 1; _ -> 0)
          }
      , newChecks <> checks
      )

-- | Whether the model held a read of a listed page at its address,
-- version and month, under the settings of now, as 'shown' does.
heldIn :: Model -> Listed -> Bool
heldIn model l = case Map.lookup l.page model.reads of
  Just r -> r.address == l.address && r.version == l.version && r.month == l.month && r.settings == model.input.settings
  Nothing -> False

-- | Whether the model held a failed read of a listed page, as "Try
-- again" reads again.
failedIn :: Model -> Listed -> Bool
failedIn model l = heldIn model l && maybe False (isLeft . (\r -> r.answer)) (Map.lookup l.page model.reads)

-- | Carry out an effect on the test's side: a read sent under the reader
-- and sheet of the moment, at the address the input of the moment lists
-- the page at, as the surface finds the page's read in its input, and at
-- the version the model asked it at.
carry :: Sim -> Effect -> Sim
carry sim = \case
  ReadMonth t p m s ->
    let version = maybe (Version (UTCTime (fromGregorian 2026 1 1) 0)) (\a -> a.version) (Map.lookup t sim.model.out)
        address = fromMaybe (Address "nowhere") (head [l.address | l <- sim.model.input.months, l.page == p])
        sent = Sent {sentEra = sim.era, sentBy = sim.signedIn, page = p, address, month = m, version, settings = s}
     in sim
          { pending = sim.pending <> [(t, sent)]
          , sentLog = Map.insert t sent sim.sentLog
          , readCounts = Map.insertWith (+) (keyOf sim.era p address version s) 1 sim.readCounts
          , movedAsks = sim.movedAsks <> [(p, m, s)]
          }

-- | When the events stop: the list is read again, the reader tries the
-- failed reads again, and every read out answers, until none is out. Then
-- each page that had failed in the period is read exactly once more, and
-- every page of the period shows what the server holds now.
drain :: (Sim, [Property]) -> (Sim, [Property])
drain played =
  let refreshed = play played Refresh
      failedNow = Set.fromList [l.page | Just s <- [shown (fst refreshed).model], (l, Failed _) <- s.pages]
      countsBefore = (fst refreshed).readCounts
      (sim, checks) = answerAll (play refreshed Again)
      readsAfter p = sum [n | ((e, q, _, _, _), n) <- Map.toList sim.readCounts, e == sim.era, q == p] - sum [n | ((e, q, _, _, _), n) <- Map.toList countsBefore, e == sim.era, q == p]
      expected = case shown sim.model of
        Nothing -> []
        Just s -> [(l, either Failed Got (answerOf sim.server sim.signedIn l.page l.address l.month sim.model.input.settings)) | (l, _) <- s.pages]
      final =
        [ counterexample "each failed page in the period read exactly once more after trying again" $
            conjoin [counterexample (show p) (readsAfter p === 1) | p <- toList failedNow]
        , counterexample "every page of the period shows what the server holds now" $
            maybe [] (\s -> s.pages) (shown sim.model) === expected
        ]
   in (sim, final <> checks)
  where
    answerAll (s, cs)
      | null s.pending = (s, cs)
      | otherwise = answerAll (play (s, cs) (Answer 0 True))
