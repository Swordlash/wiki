-- | A budget's sheet ("Wiki.Plugin.Budget.Surface"), on the in-memory DOM
-- ("Test.Harness.MemDom"): the real surface, given the pages under a
-- sheet whose reads are held in a gate until the test answers them with a
-- text of its own; and the page view and "New page" with the plugin on
-- and off.
--
-- The surface's first render draws from its input alone and reads
-- nothing without a clock, as in the page the server renders. With a
-- clock it reads the pages of the period's months, both pages of a month
-- that has two; lists the period's expenses, by date or by category, a
-- note with its links to an absolute address only, with nothing of raw
-- HTML that loads anything, and with nothing its page hides; says which
-- rows and lines it
-- could not count, which page holds no table of expenses, and which page
-- could not be read, with "Try again"; and sums the period per category or per stretch
-- once no page is being read. A change of view reads only the months not
-- read yet. "Paid by" is shown with settlement on only. An empty sheet
-- says so.
--
-- The form to add an expense, with the host's real write held in a gate
-- of its own: its fields and defaults; an amount that cannot be read said
-- beside its field, with nothing sent; a submit that clears the form and
-- shows the expense as being added, then its row and the sums once the
-- write and the read have answered; a refusal, tried again and
-- discarded; who paid, for a reader, for an administrator and for the
-- sheet's author, the default of "Paid by" for any valid login, and an
-- expense with who paid refused when settlement was turned off before its
-- write; and no form for a reader who may not edit.
--
-- The rules over every order of answers and changes are the machine's
-- properties (wiki-plugin-budget's "Test.BudgetMachine").
module Test.BudgetDom (spec) where

import Data.Aeson (object)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (LocalTime (..), TimeOfDay (..), UTCTime (..), diffLocalTime, fromGregorian)
import Data.Time.Calendar.Month qualified as Time
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.Subscription qualified as HS
import Halogen.Trace qualified as Trace
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec hiding (pending)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, classify, counterexample, elements, forAll, listOf1, oneof, resize, suchThatMap)
import Wiki.Api.Plugins (PluginChoice (..), PluginId (..), PluginState (..), Plugins (..), noPlugins)
import Wiki.App.Backend (MonadWiki (..), Session, session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin.Host (ownWrite)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Common (Context (..), pageRouteOf, spacePathOf)
import Wiki.App.View.NewPage qualified as NewPage
import Wiki.App.View.Page qualified as Page
import Wiki.Core.Id (PageId (..), UserId (..))
import Wiki.Core.Markdown.Ast (Inline (..), MathKind (..), mentionsWhole)
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (budgetKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.User qualified as User
import Wiki.Plugin (Child (..), KindInput (..), KindOutput (..), PageText (..), PageWrite (..), ReaderClock (..), WriteFailure (..), WritesState (..), writesAtRest)
import Wiki.Plugin.Budget.Format (Expense (..), writtenExpense)
import Wiki.Plugin.Budget.Format qualified as Budget
import Wiki.Plugin.Budget.Machine qualified as M
import Wiki.Plugin.Budget.Surface (Typed (..), correctedExpense, expenseWrite, noteShown, openedWith, paidByDefault, payerKept, payerOfField, surface)
import Wiki.Plugin.Internal.Link (linkTo)
import Wiki.Plugin.Internal.Ref (PageRef (..))

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

run :: IORef MemState -> MemWiki MemDOM a -> MemDOM a
run = runMemWiki

-- | The sheet's text: the household's settings, PLN, settlement on, and a
-- category renamed.
sheetText :: Text
sheetText = "Our household's expenses.\n\n{.budget}\n- Currency: PLN\n- Settlement: on\n- Categories:\n  - home\n  - transport\n  - food (was groceries)\n  - pets\n"

-- | December's page: rent with a link in its note, groceries written under
-- the category's former name with a decimal comma and the currency's
-- code, and a name no category of the sheet has.
december :: Text
december =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-12-01 | home | 2100.00 | @ania | Rent for [December](https://example.org/rent) |"
    , "| 2026-12-02 | groceries | 42,50 PLN | Mama | Market, **fresh** |"
    , "| 2026-12-05 | gifts | 10.00 |  | Flowers |"
    ]

-- | A December page whose one row has a payer in inline code, which reads
-- as a name and looks like a mention, and a note with a spoiler.
coded :: Text
coded =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-12-05 | gifts | 10.00 | `@ada` | Flowers \\|\\|for Ann\\|\\| |"
    ]

-- | November's two pages: the second made by a second reader at once.
novemberFirst, novemberSecond :: Text
novemberFirst =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-11-30 | transport | 5.00 | @bartek | Bus |"
    , "| 2026-11-03 | food | 12.30 |  | Bread |"
    ]
novemberSecond =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-11-30 | food | 7.00 |  | Second page |"
    ]

-- | October's page: a row dated in another month, and a row cut off from
-- the table by a blank line.
october :: Text
october =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-10-04 | pets | 180.00 |  | Vet |"
    , "| 2026-11-01 | pets | 1.00 |  | wrong month |"
    , ""
    , "| 2026-10-09 | pets | 3.00 |  | cut off |"
    ]

-- | A December page whose note has a link of each kind: to an absolute
-- address, relative to the page, from the wiki's root, a wiki link, an
-- image, an e-mail address, and a link in raw HTML; raw HTML that would
-- load something (an image, a video, an audio player, a frame, an
-- object); a footnote reference, with its footnote under the table; and
-- text a page hides: a spoiler, one in raw HTML, a template's content,
-- and a spoiler in an image's caption.
noted :: Text
noted =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-12-01 | home | 2100.00 | @ania | [Rent](https://example.org/rent), [receipt](receipt.pdf), [team](/team), [[Groceries]], ![photo](photo.png), [mail](mailto:ann@example.org), <a href=\"/x\">raw</a>, <img src=\"https://example.org/x.png\">, <video src=\"https://example.org/v.mp4\"></video>, <audio src=\"https://example.org/a.mp3\"></audio>, <video><source src=\"https://example.org/s.mp4\"></video>, <iframe src=\"https://example.org/f\"></iframe>, <object data=\"https://example.org/o\"></object>, taxi[^1], \\|\\|spoiled words\\|\\|, <span class=\"spoiler\">raw spoiled</span>, <template>template spoiled</template>, ![cap \\|\\|image spoiled\\|\\|](photo.png) |"
    , ""
    , "[^1]: Paid in cash."
    ]

-- | A December page that hides words: a row whose amount cannot be
-- read, with a spoiler in its note, and one whose day's cell holds a
-- spoiler; and a line that looks like a row inside a block spoiler.
hiding :: Text
hiding =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-12-01 | food | lots |  | Dinner \\|\\|spoiled note\\|\\| |"
    , "| \\|\\|spoiled day\\|\\| | food | 1.00 |  | Lunch |"
    , ""
    , "[[!spoiler]]"
    , "| 2026-12-02 | food | 9.00 |  | spoiled line |"
    , "[[/spoiler]]"
    ]

-- | A December page whose table's header has a typo: no table of
-- expenses.
typo :: Text
typo = "| Day | Categry | Amount |\n|---|---|---|\n| 2026-12-01 | food | 2.00 |\n"

-- | The demo's team space, with a sheet "Household" under its home page
-- holding December, two pages of November, October and a page whose title
-- is no month; and where the router went.
data Wiki = Wiki
  { wiki :: IORef MemState
  , router :: Router Route
  , went :: IORef [Route]
  , spaces :: [Space]
  , team :: Space
  , sheet :: P.Page
  , admin :: Session
  , texts :: Map PageId Text
  -- ^ The text each month's page answers with.
  }

withWiki :: Text -> [(Text, Text)] -> (Wiki -> IO a) -> IO a
withWiki given months body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  router <- runMemDOM (run wiki (Router.newRouter "/" Unknown route))
  went <- newIORef []
  _ <- HS.subscribe (Router.changes router) (\r -> modifyIORef' went (<> [r]))
  (admin, spaces, team, sheet, texts) <- runMemDOM . run wiki $ do
    admin <- session
    spaces <- listSpaces
    team <- orPanic <$> getSpace (slugs ["team"])
    sheet <- orPanic <$> createPageOf budgetKind team.id Nothing "Household" given
    made <- for months $ \(title, text) -> (\p -> (p.id, text)) . orPanic <$> createPage team.id (Just sheet.id) title text
    pure (admin, spaces, team, sheet, Map.fromList made)
  outcome <- body Wiki {wiki, router, went, spaces, team, sheet, admin, texts}
  Router.stop router
  pure outcome

-- | The household's months, in the order made.
household :: [(Text, Text)]
household = [("2026-12", december), ("2026-11", novemberFirst), ("2026-11", novemberSecond), ("2026-10", october), ("Notes", "Not a month.")]

-- | The surface's input, for this reader's session and clock, the read of
-- each page under the sheet held in the gate.
inputOf :: Wiki -> Gate PageId (Either Text PageText) -> Maybe ReaderClock -> IO (KindInput (MemWiki MemDOM))
inputOf w gate time = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  pure
    KindInput
      { page = w.sheet
      , under = [Child {page = c, link = linkTo w.router (pageRouteOf w.spaces w.team ps c.id), readText = liftIO (hold gate c.id)} | c <- ps, c.parent == Just w.sheet.id]
      , write = \_ -> pure (Left (Refused "No write in this test."))
      , user = Nothing
      , login = Nothing
      , displayName = Nothing
      , mayAdminister = False
      , options = Nothing
      , refused = Nothing
      , writingOptions = False
      , settingsRead = True
      , mayEdit = True
      , reader = 0
      , clock = time
      }

-- | Noon of Wednesday 2 December 2026.
noon :: LocalTime
noon = LocalTime (fromGregorian 2026 12 2) (TimeOfDay 12 0 0)

-- | A reader's clock that stays at a time.
stopped :: LocalTime -> ReaderClock
stopped t = ReaderClock {readNow = pure t, waitUntil = \at -> pure (diffLocalTime at t)}

-- | Answer every read the gate holds with the page's text as the wiki
-- holds it now: as made, or with the expenses written since.
answerHeld :: Wiki -> Gate PageId (Either Text PageText) -> IO ()
answerHeld w gate = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  hs <- held gate
  for_ hs $ \h -> for_ (find' h.asked ps) $ \c -> do
    page <- orPanic <$> runMemDOM (run w.wiki (getPage w.team.id [w.sheet.slug, c.slug]))
    answer gate h (Right PageText {id = c.id, title = page.title, body = page.body, updatedAt = page.updatedAt})
  where
    find' p = headMay . filter (\c -> c.id == p)

-- | 'Reading' is who the surface's input says reads the sheet: their id,
-- login and name, and whether they administer the space.
data Reading = Reading {id :: Text, login :: Text, name :: Text, administers :: Bool}

-- | The editor, who may edit the space and administers nothing; and the
-- administrator, who made the sheet.
editorReading, adminReading :: Reading
editorReading = Reading {id = "user-editor", login = "editor", name = "Edgar Editor", administers = False}
adminReading = Reading {id = "user-admin", login = "admin", name = "Ada Admin", administers = True}

-- | The surface's input for a reader, with the host's real write of a page
-- under the sheet, held in a gate by the month's title until the test
-- lets it run ('Right') or refuses it with why ('Left'). The read of the
-- page the write answers is held in the gate of the reads.
writingInput :: Wiki -> Gate PageId (Either Text PageText) -> Gate Text (Either WriteFailure ()) -> Maybe ReaderClock -> Reading -> IO (KindInput (MemWiki MemDOM))
writingInput w gate writes time who = do
  base <- inputOf w gate time
  let ctx = viewContextAs w.router w.admin w.spaces 0
      ref = PageRef {space = w.team.id, spacePath = spacePathOf w.spaces w.team.id, path = [w.sheet.slug], page = w.sheet.id}
  pure
    base
      { write = \pw -> liftIO (hold writes pw.title) >>= either (pure . Left) (const (fmap heldRead <$> ownWrite ctx budgetKind ref pw))
      , user = Just (UserId who.id)
      , login = Just (User.Login who.login)
      , displayName = Just who.name
      , mayAdminister = who.administers
      }
  where
    -- The page written is read through the gate too, as the pages the
    -- input lists are.
    heldRead c = c {readText = liftIO (hold gate c.page.id)}

-- | Let every write the gate holds run.
writeHeld :: Gate Text (Either WriteFailure ()) -> IO ()
writeHeld writes = held writes >>= traverse_ (\h -> answer writes h (Right ()))

-- | The month page's text under the sheet, as the wiki holds it now.
monthText :: Wiki -> Text -> IO Text
monthText w title = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  case [c | c <- ps, c.parent == Just w.sheet.id, c.title == title] of
    c : _ -> (\p -> p.body) . orPanic <$> runMemDOM (run w.wiki (getPage w.team.id [w.sheet.slug, c.slug]))
    [] -> pure ""

-- | Someone else's save of the month's page with this title under the
-- sheet: its text changed so.
savedByOther :: Wiki -> Text -> (Text -> Text) -> IO ()
savedByOther w title f = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  case [c | c <- ps, c.parent == Just w.sheet.id, c.title == title] of
    c : _ -> runMemDOM . run w.wiki $ do
      p <- orPanic <$> getPage w.team.id [w.sheet.slug, c.slug]
      void (orPanic <$> savePage p.id p.updatedAt p.title (f p.body))
    [] -> expectationFailure ("no page " <> toS title)

-- | Click the element at this place among those the selector names.
clickNth :: View q i o -> Text -> Int -> IO ()
clickNth view selector n = findAll view selector >>= maybe (expectationFailure ("no " <> toS selector <> " at " <> show n)) clickNode . (`atMay` n)

-- | The states of the writes the surface told, in order.
writesTold :: View q i KindOutput -> IO [WritesState]
writesTold view = outputs view <&> \os -> [x | Writes x <- os]

-- | The text the form's field the selector names shows: its @value@
-- property, which typing sets, or else, in a field nothing typed into, its
-- @value@ attribute, as in a browser.
valueOf :: View q i o -> Text -> IO Text
valueOf view selector = do
  field <- element view selector
  property "value" field >>= \case
    Just (N.ScalarText t) -> pure t
    _ -> fromMaybe "" <$> N.attribute "value" field

-- | The titles of the pages the gate holds reads of, in order.
heldOf :: Wiki -> Gate PageId r -> IO [Text]
heldOf w gate = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  hs <- held gate
  pure [c.title | h <- hs, c <- ps, c.id == h.asked]

-- | The texts of the cells of a column of the expenses' table, in order.
column :: View q i o -> Text -> IO [Text]
column view cls = findAll view (".budget-expense ." <> cls) >>= traverse (fmap T.strip . N.textContent)

-- | The summary's rows, as their two cells' texts.
summaryRows :: View q i o -> IO [(Text, Text)]
summaryRows view = do
  rows <- findAll view ".budget-sums tr"
  for rows $ \r -> do
    cells <- N.childNodes r
    texts' <- traverse (fmap T.strip . N.textContent) cells
    pure (fromMaybe "" (head texts'), fromMaybe "" (atMay texts' 1))

-- | Click the button of a switch whose text is this.
press' :: View q i o -> Text -> IO ()
press' view label = do
  buttons <- findAll view ".budget-switch button"
  named <- filterM (fmap ((== label) . T.strip) . N.textContent) buttons
  maybe (expectationFailure ("no button " <> toS label)) clickNode (head named)

-- | An expense of 7.00 in "home" on 2 December 2026, paid by this payer.
sevenOn :: Budget.Payer -> Expense
sevenOn payer = Expense {day = fromGregorian 2026 12 2, category = "home", amount = 700, payer, note = "", noteInlines = []}

-- | A valid login ('User.parseLogin'), short, of ASCII letters, digits
-- and punctuation, often with punctuation first, last or inside, where a
-- mention ends early or Markdown reads something else.
genLogin :: Gen Text
genLogin = oneof [word, mixed, (<>) <$> marks <*> word, (<>) <$> word <*> marks, (\a m b -> a <> m <> b) <$> word <*> marks <*> word, (\m a n -> m <> a <> n) <$> marks <*> word <*> marks] `suchThatMap` valid
  where
    alnum = ['a' .. 'z'] <> ['A' .. 'C'] <> ['0' .. '9']
    punct = "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~" :: [Char]
    word = T.pack <$> resize 5 (listOf1 (elements alnum))
    marks = T.pack <$> resize 2 (listOf1 (elements punct))
    mixed = T.pack <$> resize 8 (listOf1 (elements (alnum <> punct)))
    valid = rightToMaybe . fmap (\l -> l.text) . User.parseLogin

spec :: Spec
spec = describe "a budget's sheet" $ do
  describe "the surface" $ do
    it "draws its first render from its input alone, and reads nothing without a clock" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      input <- inputOf w gate Nothing
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        held gate >>= (`shouldBe` []) . map (\h -> h.number)
        textOf view ".budget-reading" `shouldReturn` "Reading…"
        findAll view ".budget-views button" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Week", "Month", "Year"])
        findAll view ".budget-month" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["December 2026", "November 2026", "November 2026", "October 2026"])
        findAll view ".budget-settings dd"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["PLN", "On: the sheet shows who paid each expense", "home, transport, food (was groceries), pets"])
        isJust <$> find view ".budget-expenses" `shouldReturn` False

    it "reads the month's page once today is known, lists its expenses and sums them once read" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        heldOf w gate `shouldReturn` ["2026-12"]
        textOf view ".budget-period" `shouldReturn` "December 2026"
        textOf view ".budget-summary .budget-reading" `shouldReturn` "Reading…"
        answerHeld w gate
        settleHolding view (holds gate)
        column view "budget-day" `shouldReturn` ["Tue 1 Dec", "Wed 2 Dec", "Sat 5 Dec"]
        -- A former name counts under the category it is now; a name the
        -- sheet lacks is shown as written, and marked.
        column view "budget-category" `shouldReturn` ["home", "food", "gifts not a category of this sheet"]
        column view "budget-amount" `shouldReturn` ["2100.00 PLN", "42.50 PLN", "10.00 PLN"]
        column view "budget-payer" `shouldReturn` ["@ania", "Mama", ""]
        -- The note is drawn as Markdown: a link, and emphasis.
        (find view ".budget-note a" >>= traverse (N.attribute "href")) `shouldReturn` Just (Just "https://example.org/rent")
        textOf view ".budget-note strong" `shouldReturn` "fresh"
        summaryRows view `shouldReturn` [("home", "2100.00 PLN"), ("food", "42.50 PLN"), ("gifts not a category of this sheet", "10.00 PLN"), ("Total", "2152.50 PLN")]
        -- Nothing was counted out.
        isJust <$> find view ".budget-not-counted" `shouldReturn` False

    it "reads, for the week, only the months not read yet, both pages of November, and says November has two" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        answerHeld w gate
        settleHolding view (holds gate)
        press' view "Week"
        settleHolding view (holds gate)
        heldOf w gate `shouldReturn` ["2026-11", "2026-11"]
        textOf view ".budget-period" `shouldReturn` "30 November to 6 December 2026"
        -- December's rows are shown while November is read; the sums wait.
        column view "budget-day" `shouldReturn` ["Tue 1 Dec", "Wed 2 Dec", "Sat 5 Dec"]
        textOf view ".budget-summary .budget-reading" `shouldReturn` "Reading…"
        answerHeld w gate
        settleHolding view (holds gate)
        -- The rows of the week, from both pages of November: not the 3rd.
        column view "budget-day" `shouldReturn` ["Mon 30 Nov", "Mon 30 Nov", "Tue 1 Dec", "Wed 2 Dec", "Sat 5 Dec"]
        column view "budget-note" `shouldReturn` ["Bus", "Second page", "Rent for December", "Market, fresh", "Flowers"]
        textOf view ".budget-doubled" `shouldReturn` "November 2026 has two pages: page 1, page 2."
        lastMay <$> summaryRows view `shouldReturn` Just ("Total", "2164.50 PLN")
        press' view "Per day"
        settle view
        summaryRows view
          `shouldReturn` [ ("Mon 30 Nov", "12.00 PLN")
                         , ("Tue 1 Dec", "2100.00 PLN")
                         , ("Wed 2 Dec", "42.50 PLN")
                         , ("Thu 3 Dec", "0.00 PLN")
                         , ("Fri 4 Dec", "0.00 PLN")
                         , ("Sat 5 Dec", "10.00 PLN")
                         , ("Sun 6 Dec", "0.00 PLN")
                         , ("Total", "2164.50 PLN")
                         ]
        -- The year reads October only, and says what of it is not counted.
        press' view "Year"
        settleHolding view (holds gate)
        heldOf w gate `shouldReturn` ["2026-10"]
        answerHeld w gate
        settleHolding view (holds gate)
        findAll view ".budget-unreadable"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["Line 4: 2026-11-01 is not a day of October 2026. October 2026"])
        findAll view ".budget-outside"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["Line 6 looks like an expense and is not in the table, so it is not counted. October 2026"])
        lastMay <$> summaryRows view `shouldReturn` Just ("Total", "2356.80 PLN")
        -- The link of a row not counted opens its month's page.
        click view ".budget-unreadable a"
        settle view
      ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
      readIORef w.went `shouldReturn` [pageRouteOf w.spaces w.team ps c.id | c <- ps, c.title == "2026-10"]

    it "draws a note's links only to an absolute address, every other link, wiki link, image, raw HTML and footnote reference as its text, and nothing its page hides" $ withWiki sheetText [("2026-12", noted)] $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        answerHeld w gate
        settleHolding view (holds gate)
        -- Nothing that loads anything.
        filterM (\tag -> isJust <$> find view (".budget-note " <> tag)) ["img", "video", "audio", "iframe", "source", "object"] `shouldReturn` []
        -- Every anchor has an address, and an absolute one.
        anchors <- findAll view ".budget-note a"
        hrefs <- traverse (N.attribute "href") anchors
        hrefs `shouldBe` [Just "https://example.org/rent", Just "mailto:ann@example.org"]
        column view "budget-note" `shouldReturn` ["Rent, receipt, team, Groceries, photo, mail, raw, , , , , , , taxi, (hidden), (hidden), , cap (hidden)"]
        -- What the month's page hides is nowhere in the note.
        findAll view ".budget-note" >>= traverse N.textContent >>= (`shouldSatisfy` all (not . T.isInfixOf "spoiled"))

    it "says, under Not counted, a row's or a line's number and why, and nothing of its text that the page hides" $ withWiki sheetText [("2026-12", hiding)] $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        answerHeld w gate
        settleHolding view (holds gate)
        findAll view ".budget-unreadable"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["Line 3: \"lots\" is not an amount. December 2026", "Line 4: The day's cell is not a day of December 2026. December 2026"])
        findAll view ".budget-outside"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["Line 7 looks like an expense and is not in the table, so it is not counted. December 2026"])
        textOf view ".budget-sheet" >>= (`shouldSatisfy` (not . T.isInfixOf "spoiled"))

    it "says, under Not counted, which page has no table of expenses, one entry a page" $ withWiki sheetText [("2026-12", typo), ("2026-12", "Just notes, no table.\n")] $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        answerHeld w gate
        settleHolding view (holds gate)
        let sentence = "December 2026's page has no table of expenses: a table whose header names Day, Category and Amount. December 2026"
        findAll view ".budget-not-counted .budget-no-table" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` [sentence, sentence])
        lastMay <$> summaryRows view `shouldReturn` Just ("Total", "0.00 PLN")
        -- Each entry's link opens its own page.
        click view ".budget-no-table a"
        settle view
      ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
      readIORef w.went `shouldReturn` take 1 [pageRouteOf w.spaces w.team ps c.id | c <- ps, c.title == "2026-12"]

    it "lists the expenses by category, the sheet's first, and by date again" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        press' view "Week"
        settleHolding view (holds gate)
        answerHeld w gate
        settleHolding view (holds gate)
        press' view "By category"
        settle view
        column view "budget-note" `shouldReturn` ["Rent for December", "Bus", "Second page", "Market, fresh", "Flowers"]
        press' view "By date"
        settle view
        column view "budget-note" `shouldReturn` ["Bus", "Second page", "Rent for December", "Market, fresh", "Flowers"]

    it "says a page could not be read and that the sums leave it out, and reads it again on \"Try again\"" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        isJust <$> find view ".budget-failed" `shouldReturn` False
        held gate >>= traverse_ (\h -> answer gate h (Left "The server could not be reached."))
        settleHolding view (holds gate)
        textOf view ".budget-failed p" `shouldReturn` "December 2026 could not be read. The sums do not include it. The server could not be reached."
        lastMay <$> summaryRows view `shouldReturn` Just ("Total", "0.00 PLN")
        -- Failed, the page is not read again by itself.
        heldOf w gate `shouldReturn` []
        click view ".budget-failed button"
        settleHolding view (holds gate)
        heldOf w gate `shouldReturn` ["2026-12"]
        answerHeld w gate
        settleHolding view (holds gate)
        isJust <$> find view ".budget-failed" `shouldReturn` False
        lastMay <$> summaryRows view `shouldReturn` Just ("Total", "2152.50 PLN")

    it "reads a page again at its new address when its read made at the old one fails" $ withWiki sheetText [("2026-12", december)] $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        heldOf w gate `shouldReturn` ["2026-12"]
        -- The page moves, at the same version, while its read is out.
        setInput view input {under = [Child {page = c.page, link = linkTo w.router Unknown, readText = c.readText} | c <- input.under]}
        settleHolding view (holds gate)
        heldOf w gate `shouldReturn` ["2026-12"]
        held gate >>= traverse_ (\h -> answer gate h (Left "Another page is at this page's address now."))
        settleHolding view (holds gate)
        isJust <$> find view ".budget-failed" `shouldReturn` False
        heldOf w gate `shouldReturn` ["2026-12"]

    it "shows who paid only with settlement on" $ withWiki (T.replace "Settlement: on" "Settlement: off" sheetText) household $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        answerHeld w gate
        settleHolding view (holds gate)
        column view "budget-amount" `shouldReturn` ["2100.00 PLN", "42.50 PLN", "10.00 PLN"]
        column view "budget-payer" `shouldReturn` []
        findAll view ".budget-expenses th" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Day", "Category", "Amount", "Note", "Actions"])
        findAll view ".budget-settings dd" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldSatisfy` (\ds -> atMay ds 1 == Just "Off"))

    it "says an empty sheet has no expenses, and how to add some to whoever may edit it" $ withWiki "Nothing yet.\n" [] $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        textOf view ".budget-empty" `shouldReturn` "No expenses yet. Add the first one below; it goes on a page under this sheet titled with its month, such as 2026-12."
        heldOf w gate `shouldReturn` []
        -- The defaults: no currency, settlement off, the seven categories.
        findAll view ".budget-settings dd"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["None named", "Off", "home, transport, food, health, entertainment, pets, other"])
        setInput view input {mayEdit = False}
        settle view
        textOf view ".budget-empty" `shouldReturn` "No expenses yet."

  describe "adding an expense" $ do
    it "offers the form to a reader who may edit: today, the sheet's categories in their order, the amount in the sheet's currency, a note" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate <> holds writes)
        findAll view ".budget-add label > span" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Day", "Category", "Amount in PLN", "Note"])
        valueOf view ".budget-add input[name=day]" `shouldReturn` "2026-12-02"
        findAll view ".budget-add select option" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["home", "transport", "food", "pets"])
        -- The first category is the default: its option's attribute, which
        -- a reader's choice outlasts.
        (findAll view ".budget-add select option" >>= traverse (N.attribute "selected")) `shouldReturn` [Just "", Nothing, Nothing, Nothing]
        valueOf view ".budget-add input[name=amount]" `shouldReturn` ""
        -- With settlement on, a reader who administers nothing pays
        -- themselves: no field asks.
        isJust <$> find view ".budget-add input[name=paid-by]" `shouldReturn` False
        setInput view input {mayEdit = False}
        settleHolding view (holds gate <> holds writes)
        isJust <$> find view ".budget-add" `shouldReturn` False

    it "says beside the amount that it cannot be read, and sends nothing" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate <> holds writes)
        click view ".budget-add button[type=submit]"
        settleHolding view (holds gate <> holds writes)
        textOf view ".budget-add-problem" `shouldReturn` "Write the amount."
        typeInto view ".budget-add input[name=amount]" "12,3,4"
        click view ".budget-add button[type=submit]"
        settleHolding view (holds gate <> holds writes)
        textOf view ".budget-add-problem" `shouldReturn` "“12,3,4” is not an amount. Write it as 12.50 or 12,50."
        (find view ".budget-add input[name=amount]" >>= traverse (N.attribute "aria-invalid")) `shouldReturn` Just (Just "true")
        held writes >>= (`shouldBe` []) . map (\h -> h.asked)
        isJust <$> find view ".budget-pending" `shouldReturn` False
        -- What is typed stays, to be corrected.
        valueOf view ".budget-add input[name=amount]" `shouldReturn` "12,3,4"

    -- The library renders a component only when its state is not the
    -- same value ("Halogen.Trace"'s 'Trace.StateChanged' says each time).
    it "changes no state while the reader types with no problem shown, and clears a problem shown at the first keystroke" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      events <- newIORef []
      bracket (Trace.subscribe (\e -> atomicModifyIORef' events (\es -> (e : es, ())))) identity $ \_ ->
        withView (run w.wiki) surface input $ \view -> do
          let quiet = settleHolding view (holds gate <> holds writes)
          quiet
          answerHeld w gate
          quiet
          root <- headMay <$> N.childNodes view.container
          -- How many times a component of the view changed its state.
          let changes = do
                es <- readIORef events
                mine <- filterM (\i -> (\n -> isJust root && (N.toNative <$> n) == root) <$> Trace.rootNode i) (ordNub [e.tag.id | e <- es])
                pure (length [() | e <- es, e.tag.id `elem` mine, Trace.StateChanged {} <- [e.what]])
          typedFrom <- changes
          typeInto view ".budget-add input[name=amount]" "12"
          typeInto view ".budget-add input[name=note]" "Bread"
          quiet
          changes `shouldReturn` typedFrom
          -- A problem shown: the next keystroke clears it, which is a
          -- change of the state.
          typeInto view ".budget-add input[name=amount]" "x"
          click view ".budget-add button[type=submit]"
          quiet
          isJust <$> find view ".budget-add-problem" `shouldReturn` True
          shown <- changes
          typeInto view ".budget-add input[name=amount]" "12"
          quiet
          isJust <$> find view ".budget-add-problem" `shouldReturn` False
          changes >>= (`shouldSatisfy` (> shown))
          held writes >>= (`shouldBe` []) . map (\h -> h.asked)

    it "clears the form at a submit and shows the expense as being added, then its row and the sums once written and read" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        typeInto view ".budget-add input[name=amount]" "12,30"
        typeInto view ".budget-add input[name=note]" "Bread"
        oldFields <- findAll view ".budget-add input"
        click view ".budget-add button[type=submit]"
        quiet
        -- A new form: its fields are new elements, with the defaults, and
        -- the focus is in its amount, for the next expense.
        traverse N.isConnected oldFields `shouldReturn` map (const False) oldFields
        valueOf view ".budget-add input[name=amount]" `shouldReturn` ""
        valueOf view ".budget-add input[name=note]" `shouldReturn` ""
        valueOf view ".budget-add input[name=day]" `shouldReturn` "2026-12-02"
        (element view ".budget-add input[name=amount]" >>= N.performedOn) `shouldReturn` [N.Called "focus"]
        textOf view ".budget-pending-what" `shouldReturn` "Wed 2 Dec · home · 12.30 PLN · @editor · Bread"
        textOf view ".budget-pending-state" `shouldReturn` "Adding…"
        held writes >>= (`shouldBe` ["2026-12"]) . map (\h -> h.asked)
        writesTold view >>= (`shouldSatisfy` any (\x -> x.out == 1))
        -- The write runs: December's page has the row; the page is read
        -- again, and until that read answers the expense is still being
        -- added.
        writeHeld writes
        quiet
        monthText w "2026-12" >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 12.30 | @editor | Bread |")
        heldOf w gate `shouldReturn` ["2026-12"]
        textOf view ".budget-pending-state" `shouldReturn` "Adding…"
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        column view "budget-note" `shouldReturn` ["Rent for December", "Market, fresh", "Bread", "Flowers"]
        lastMay <$> summaryRows view `shouldReturn` Just ("Total", "2164.80 PLN")
        lastMay <$> writesTold view `shouldReturn` Just writesAtRest

    it "makes the month's page for a month that has none, and asks the page view to list the pages again" $ withWiki sheetText [] $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        textOf view ".budget-empty" `shouldReturn` "No expenses yet. Add the first one below; it goes on a page under this sheet titled with its month, such as 2026-12."
        typeInto view ".budget-add input[name=amount]" "5"
        click view ".budget-add button[type=submit]"
        quiet
        writeHeld writes
        quiet
        -- The page made is read through the write's answer, not the input.
        monthText w "2026-12" `shouldReturn` "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2026-12-02 | home | 5.00 | @editor |  |\n"
        heldOf w gate `shouldReturn` ["2026-12"]
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        column view "budget-amount" `shouldReturn` ["5.00 PLN"]
        findAll view ".budget-month" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["December 2026"])
        (\os -> length [() | ListAgain <- os]) <$> outputs view `shouldReturn` 1

    it "keeps a refused expense with why, adds it again on \"Try again\" and takes it away on \"Discard\"" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        typeInto view ".budget-add input[name=amount]" "3"
        click view ".budget-add button[type=submit]"
        quiet
        held writes >>= traverse_ (\h -> answer writes h (Left (Refused "The server could not be reached.")))
        quiet
        textOf view ".budget-refused .budget-pending-state" `shouldReturn` "Not added: The server could not be reached."
        lastMay <$> writesTold view `shouldReturn` Just WritesState {out = 0, waiting = 0, refused = 1}
        click view ".budget-refused button.retry"
        quiet
        held writes >>= (`shouldBe` ["2026-12"]) . map (\h -> h.asked)
        textOf view ".budget-pending-state" `shouldReturn` "Adding…"
        held writes >>= traverse_ (\h -> answer writes h (Left (Refused "Still not.")))
        quiet
        textOf view ".budget-refused .budget-pending-state" `shouldReturn` "Not added: Still not."
        findAll view ".budget-refused button" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Try again", "Discard"])
        click view ".budget-refused button:not(.retry)"
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        monthText w "2026-12" >>= (`shouldSatisfy` (not . T.isInfixOf "| 3.00 |"))

    it "says an expense whose write's answer was lost may have been added, with its month's page, reads the month again, and adds it again or discards it" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
            lose = held writes >>= traverse_ (\h -> answer writes h (Left (Unconfirmed "The connection dropped. Look at the page before adding it again.")))
        quiet
        answerHeld w gate
        quiet
        typeInto view ".budget-add input[name=amount]" "3"
        click view ".budget-add button[type=submit]"
        quiet
        lose
        quiet
        textOf view ".budget-unconfirmed .budget-pending-state" `shouldReturn` "It may have been added: The connection dropped. Look at the page before adding it again."
        textOf view ".budget-unconfirmed .budget-pending-page a" `shouldReturn` "December 2026"
        findAll view ".budget-unconfirmed button" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Add again", "Discard"])
        lastMay <$> writesTold view `shouldReturn` Just WritesState {out = 0, waiting = 0, refused = 1}
        -- December's page is read again, and its answer does not take the
        -- expense out: an equal row may be another expense.
        heldOf w gate `shouldReturn` ["2026-12"]
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-unconfirmed" `shouldReturn` True
        map (\h -> h.asked) <$> held writes `shouldReturn` []
        -- "Add again" sends it again.
        click view ".budget-unconfirmed button.retry"
        quiet
        held writes >>= (`shouldBe` ["2026-12"]) . map (\h -> h.asked)
        textOf view ".budget-pending-state" `shouldReturn` "Adding…"
        writeHeld writes
        quiet
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        -- Another, lost too, and discarded.
        typeInto view ".budget-add input[name=amount]" "4"
        click view ".budget-add button[type=submit]"
        quiet
        lose
        quiet
        click view ".budget-unconfirmed button:not(.retry)"
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        lastMay <$> writesTold view `shouldReturn` Just writesAtRest
      december' <- monthText w "2026-12"
      december' `shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 3.00 | @editor |  |"
      december' `shouldSatisfy` (not . T.isInfixOf "| 4.00 |")

    it "links every page of the month under an expense whose write's answer was lost, since the write may be on either" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        typeInto view ".budget-add input[name=day]" "2026-11-30"
        typeInto view ".budget-add input[name=amount]" "3"
        click view ".budget-add button[type=submit]"
        quiet
        held writes >>= traverse_ (\h -> answer writes h (Left (Unconfirmed "The connection dropped.")))
        quiet
        findAll view ".budget-unconfirmed .budget-pending-page a" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["November 2026, page 1", "November 2026, page 2"])

    it "asks the page view to list the pages again when a lost answer's month has no page, and says the sheet lists none" $ withWiki sheetText [] $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        typeInto view ".budget-add input[name=amount]" "5"
        click view ".budget-add button[type=submit]"
        quiet
        held writes >>= traverse_ (\h -> answer writes h (Left (Unconfirmed "The connection dropped.")))
        quiet
        textOf view ".budget-unconfirmed .budget-pending-page" `shouldReturn` "The sheet lists no page for this month."
        isJust <$> find view ".budget-unconfirmed .budget-pending-page a" `shouldReturn` False
        (\os -> length [() | ListAgain <- os]) <$> outputs view `shouldReturn` 1

    -- The write's answer names the page at an address it has left (the
    -- page moved before the answer came): the sheet reads the page as the
    -- input lists it, not through the answer.
    it "reads the page a write wrote through the input's listing of it, when the input lists it" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      base <- inputOf w gate (Just (stopped noon))
      let december' = [c | c <- base.under, c.page.title == "2026-12"]
          answered = [c {link = linkTo w.router Unknown, readText = pure (Left "Read through the write's answer.")} | c <- december']
          input = base {write = \_ -> pure (maybe (Left (Refused "No page.")) Right (head answered))}
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate)
        quiet
        answerHeld w gate
        quiet
        typeInto view ".budget-add input[name=amount]" "2"
        click view ".budget-add button[type=submit]"
        quiet
        heldOf w gate `shouldReturn` ["2026-12"]
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-failed" `shouldReturn` False
        isJust <$> find view ".budget-pending" `shouldReturn` False
        (\os -> length [() | ListAgain <- os]) <$> outputs view `shouldReturn` 1

    it "writes the reader as who paid, and gives the sheet's administrators and its author a field for it" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      -- The space's administrator: the field holds their own login, and
      -- a name typed there is who paid.
      admin <- writingInput w gate writes (Just (stopped noon)) adminReading
      withView (run w.wiki) surface admin $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        findAll view ".budget-add label > span" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Day", "Category", "Amount in PLN", "Paid by", "Note"])
        valueOf view ".budget-add input[name=paid-by]" `shouldReturn` "@admin"
        typeInto view ".budget-add input[name=paid-by]" "Mama"
        typeInto view ".budget-add input[name=amount]" "7"
        click view ".budget-add button[type=submit]"
        quiet
        valueOf view ".budget-add input[name=paid-by]" `shouldReturn` "@admin"
        writeHeld writes
        quiet
      monthText w "2026-12" >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 7.00 | Mama |  |")
      -- The sheet's author, who administers nothing: the field too.
      author <- writingInput w gate writes (Just (stopped noon)) adminReading {administers = False}
      withView (run w.wiki) surface author $ \view -> do
        settleHolding view (holds gate <> holds writes)
        valueOf view ".budget-add input[name=paid-by]" `shouldReturn` "@admin"
      -- Someone else, who administers nothing: no field.
      editor <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface editor $ \view -> do
        settleHolding view (holds gate <> holds writes)
        isJust <$> find view ".budget-add input[name=paid-by]" `shouldReturn` False

    -- The race the walk met in a browser: the reader types while the
    -- sheet renders for another reason, and the field's input event is
    -- handled after that render. Here the field's value is set as typing
    -- sets it, with no event at all, and a read's answer renders the sheet.
    it "keeps what is typed in a field through a render for another reason, and sends it, though no input event told it" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      admin <- writingInput w gate writes (Just (stopped noon)) adminReading
      withView (run w.wiki) surface admin $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        typeInto view ".budget-add input[name=amount]" "12,30"
        click view ".budget-add button[type=submit]"
        quiet
        paidBy <- element view ".budget-add input[name=paid-by]"
        atomicModifyIORef' paidBy.props (\ps -> (Map.insert "value" (N.ScalarText "Mama") ps, ()))
        -- The months' reads answer: the sheet renders its rows.
        answerHeld w gate
        quiet
        column view "budget-amount" `shouldReturn` ["2100.00 PLN", "42.50 PLN", "10.00 PLN"]
        valueOf view ".budget-add input[name=paid-by]" `shouldReturn` "Mama"
        typeInto view ".budget-add input[name=amount]" "7"
        click view ".budget-add button[type=submit]"
        quiet
        -- The first write, then the second, which waited its turn.
        writeHeld writes
        quiet
        writeHeld writes
        quiet
      monthText w "2026-12" >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 7.00 | Mama |  |")

    it "adds an expense in the category chosen, and the next in the first category again, from a new list" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        -- The reader chooses "food": the list's value, then its change.
        categories <- element view ".budget-add select"
        atomicModifyIORef' categories.props (\ps -> (Map.insert "value" (N.ScalarText "food") ps, ()))
        N.dispatch "change" (object []) categories
        typeInto view ".budget-add input[name=amount]" "8"
        click view ".budget-add button[type=submit]"
        quiet
        N.isConnected categories `shouldReturn` False
        writeHeld writes
        quiet
        typeInto view ".budget-add input[name=amount]" "9"
        click view ".budget-add button[type=submit]"
        quiet
        writeHeld writes
        quiet
      december' <- monthText w "2026-12"
      december' `shouldSatisfy` T.isInfixOf "| 2026-12-02 | food | 8.00 | @editor |  |"
      december' `shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 9.00 | @editor |  |"

    -- The list's value changed with no change event the program handled:
    -- as when the sheet's categories were reordered under the reader's
    -- choice, and the browser kept another option selected.
    it "adds the expense in the category the list shows, not the one the form last heard of" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        categories <- element view ".budget-add select"
        atomicModifyIORef' categories.props (\ps -> (Map.insert "value" (N.ScalarText "food") ps, ()))
        N.dispatch "change" (object []) categories
        quiet
        atomicModifyIORef' categories.props (\ps -> (Map.insert "value" (N.ScalarText "pets") ps, ()))
        typeInto view ".budget-add input[name=amount]" "6"
        click view ".budget-add button[type=submit]"
        quiet
        textOf view ".budget-pending-what" `shouldReturn` "Wed 2 Dec · pets · 6.00 PLN · @editor"
        writeHeld writes
        quiet
      monthText w "2026-12" >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | pets | 6.00 | @editor |  |")

    it "reads who paid from the field: @ and a login is that user, other text a name, nothing unknown" $
      map payerOfField ["@ania", " @ania ", "Mama", "", "  ", "@", "@x y", "ania"]
        `shouldBe` [Budget.Login "ania", Budget.Login "ania", Budget.Named "Mama", Budget.Unknown, Budget.Unknown, Budget.Named "@", Budget.Named "@x y", Budget.Named "ania"]

    -- The write reads the sheet's settings when it runs: settlement may
    -- have been turned off since the expense was made with a payer.
    it "refuses an expense with who paid when settlement is off at its write, and writes one without, or with settlement on" $ do
      let off = T.replace "Settlement: on" "Settlement: off" sheetText
          changeOf payer = (expenseWrite (sevenOn payer)).change
          refusal = "Settlement was turned off on this sheet, so who paid cannot be saved. Discard this expense and add it again."
      changeOf (Budget.Login "admin") off Nothing `shouldBe` Left refusal
      changeOf (Budget.Login "admin") off (Just december) `shouldBe` Left refusal
      changeOf (Budget.Named "Mama") off (Just december) `shouldBe` Left refusal
      payerKept (Budget.readSettings off) (sevenOn (Budget.Named "Mama")) `shouldBe` Left refusal
      changeOf Budget.Unknown off (Just december) `shouldBe` Right (december <> "| 2026-12-02 | home | 7.00 |  |  |\n")
      changeOf (Budget.Login "admin") sheetText (Just december) `shouldBe` Right (december <> "| 2026-12-02 | home | 7.00 | @admin |  |\n")
      changeOf (Budget.Named "Mama") sheetText (Just december) `shouldBe` Right (december <> "| 2026-12-02 | home | 7.00 | Mama |  |\n")

    -- A login that a mention cannot name whole (@ada.@, @_ann_@) is
    -- written bare, as a person named by it. A login that holds an @\@@
    -- may be refused: its cell may hold a mention of someone else
    -- (@x\@ada@ mentions @ada@), which the writer refuses whatever the
    -- field holds. A login that starts with @\@@ is left out: its default
    -- @\@\@ada@ is written as a person named so, and bare it would name
    -- another user; the next property checks it names no one else.
    prop "fills Paid by with the reader's own login, which the expense is written with" $
      forAll (genLogin `suchThatMap` (\l -> l <$ guard (not ("@" `T.isPrefixOf` l)))) $ \l ->
        let payer = payerOfField (paidByDefault l)
            expected = if mentionsWhole l then Budget.Login l else Budget.Named l
            written = (expenseWrite (sevenOn payer)).change sheetText Nothing
         in classify (mentionsWhole l) "a mention names it"
              . classify (T.any (== '@') l) "holds an @"
              . counterexample (toS (paidByDefault l) <> " reads as " <> show payer <> ", written: " <> show written)
              $ if isRight written then (writtenExpense (Budget.readSettings sheetText) (sevenOn payer)).payer == expected else T.any (== '@') l

    -- Bare, @\@ada@ would be read as the user @ada@.
    prop "never fills Paid by with text that names another user" $
      forAll (oneof [genLogin, ("@" <>) <$> genLogin] `suchThatMap` (rightToMaybe . fmap (\l -> l.text) . User.parseLogin)) $ \l ->
        let payer = payerOfField (paidByDefault l)
         in counterexample (toS (paidByDefault l) <> " reads as " <> show payer) $ case payer of
              Budget.Login other -> other == l
              _ -> True

  describe "the form to correct a row (correctedExpense)" $ do
    let settings = Budget.readSettings sheetText
        row = either (panic . show) identity . Budget.readMonth settings (Time.YearMonth 2026 12)
        was = case (row coded).rows of
          r : _ -> either (panic . show) identity r.reading
          [] -> panic "no row"
        opened = M.Open {number = 0, row = M.RowRef {page = PageId "p", month = Time.YearMonth 2026 12, key = Budget.RowKey "" 0 1, text = "", version = M.Version (UTCTime (fromGregorian 2026 12 1) 0), settings = Budget.defaultSettings}, was, asking = M.Editing}
        shown = openedWith settings was
    it "gives the row's own value for a field left as it opened, though its text reads as something else" $ do
      -- Inline code in "Paid by" reads as the name "@ada", and the field
      -- shows it as "@ada", which the field reads as the user ada.
      (was.payer, shown.typedPayer, payerOfField "@ada") `shouldBe` (Budget.Named "@ada", Just "@ada", Budget.Login "ada")
      correctedExpense settings opened shown {typedAmount = "12"} `shouldBe` Right (Budget.Expense was.day was.category 1200 was.payer was.note was.noteInlines)
      -- Changed, the field is read.
      ((\e -> e.payer) <$> correctedExpense settings opened shown {typedPayer = Just "@ania"}) `shouldBe` Right (Budget.Login "ania")
      -- Without the field (a reader who does not administer), the row's.
      correctedExpense settings opened shown {typedPayer = Nothing} `shouldBe` Right was
    it "keeps a note left as it opened with its inlines, and gives a note typed as its text" $ do
      ((\e -> (e.note, e.noteInlines)) <$> correctedExpense settings opened shown) `shouldBe` Right (was.note, was.noteInlines)
      ((\e -> (e.note, e.noteInlines)) <$> correctedExpense settings opened shown {typedNote = " Roses "}) `shouldBe` Right ("Roses", [Str "Roses"])

  describe "correcting and deleting an expense" $ do
    it "opens the form in the row's place with the row's values, saves what its fields show with the payer kept, and offers no Edit on the page until it is read again" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        length <$> findAll view ".budget-edit-button" `shouldReturn` 3
        clickNth view ".budget-edit-button" 0
        quiet
        -- A reader who does not administer the sheet: no "Paid by".
        findAll view ".budget-edit-form label > span" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Day", "Category", "Amount in PLN", "Note"])
        valueOf view ".budget-edit-form input[name=day]" `shouldReturn` "2026-12-01"
        valueOf view ".budget-edit-form input[name=amount]" `shouldReturn` "2100.00"
        valueOf view ".budget-edit-form input[name=note]" `shouldReturn` "Rent for [December](https://example.org/rent)"
        (findAll view ".budget-edit-form select option" >>= traverse (N.attribute "selected")) `shouldReturn` [Just "", Nothing, Nothing, Nothing]
        -- The other rows stay.
        column view "budget-note" `shouldReturn` ["Market, fresh", "Flowers"]
        typeInto view ".budget-edit-form input[name=amount]" "2000"
        click view ".budget-edit-form button[type=submit]"
        quiet
        isJust <$> find view ".budget-edit-form" `shouldReturn` False
        textOf view ".budget-pending-state" `shouldReturn` "Changing…"
        -- The row keeps its old values, and December's rows offer nothing,
        -- until the write and a read after it.
        column view "budget-amount" `shouldReturn` ["2100.00 PLN", "42.50 PLN", "10.00 PLN"]
        length <$> findAll view ".budget-edit-button" `shouldReturn` 0
        held writes >>= (`shouldBe` ["2026-12"]) . map (\h -> h.asked)
        lastMay <$> writesTold view `shouldReturn` Just WritesState {out = 1, waiting = 0, refused = 0}
        writeHeld writes
        quiet
        monthText w "2026-12" `shouldReturn` T.replace "| 2100.00 |" "| 2000.00 |" december
        textOf view ".budget-pending-state" `shouldReturn` "Changing…"
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        column view "budget-amount" `shouldReturn` ["2000.00 PLN", "42.50 PLN", "10.00 PLN"]
        length <$> findAll view ".budget-edit-button" `shouldReturn` 3
        lastMay <$> writesTold view `shouldReturn` Just writesAtRest

    it "sends nothing on Cancel; asks in the row before a delete, sends nothing on Cancel, and deletes the row on Delete" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 0
        quiet
        click view ".budget-edit-form button[type=button]"
        quiet
        isJust <$> find view ".budget-edit-form" `shouldReturn` False
        clickNth view ".budget-delete-button" 2
        quiet
        textOf view ".budget-delete-ask > span" `shouldReturn` "Delete this expense?"
        click view ".budget-delete-ask button:not(.danger)"
        quiet
        isJust <$> find view ".budget-delete-ask" `shouldReturn` False
        held writes >>= (`shouldBe` []) . map (\h -> h.asked)
        isJust <$> find view ".budget-pending" `shouldReturn` False
        clickNth view ".budget-delete-button" 2
        quiet
        click view ".budget-delete-ask button.danger"
        quiet
        textOf view ".budget-pending-what" `shouldReturn` "Sat 5 Dec · gifts · 10.00 PLN · Flowers"
        textOf view ".budget-pending-state" `shouldReturn` "Deleting…"
        writeHeld writes
        quiet
        monthText w "2026-12" `shouldReturn` T.unlines (take 4 (T.lines december))
        answerHeld w gate
        quiet
        column view "budget-note" `shouldReturn` ["Rent for December", "Market, fresh"]
        isJust <$> find view ".budget-pending" `shouldReturn` False

    it "refuses a change once someone else changed its page since, though not its row, says why, reads the page again, and offers only Discard" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
            buttons = findAll view ".budget-refused button" >>= traverse (fmap T.strip . N.textContent)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 0
        quiet
        typeInto view ".budget-edit-form input[name=amount]" "2000"
        click view ".budget-edit-form button[type=submit]"
        quiet
        -- Someone else corrects another row before the write runs: the row
        -- the reader corrects is still there, as it was.
        savedByOther w "2026-12" (T.replace "| 10.00 |" "| 11.00 |")
        writeHeld writes
        quiet
        textOf view ".budget-refused .budget-pending-state" `shouldReturn` "Not changed: This expense's page changed since you saw it."
        lastMay <$> writesTold view `shouldReturn` Just WritesState {out = 0, waiting = 0, refused = 1}
        -- The page is read again; until then, and after, since the read is
        -- of another text than the one the change was bound to, only
        -- "Discard": sent again, the change would be refused again.
        heldOf w gate `shouldReturn` ["2026-12"]
        buttons `shouldReturn` ["Discard"]
        answerHeld w gate
        quiet
        column view "budget-amount" `shouldReturn` ["2100.00 PLN", "42.50 PLN", "11.00 PLN"]
        buttons `shouldReturn` ["Discard"]
        -- Refused, the change holds the page until it is discarded.
        length <$> findAll view ".budget-edit-button" `shouldReturn` 0
        monthText w "2026-12" `shouldReturn` T.replace "| 10.00 |" "| 11.00 |" december
        click view ".budget-refused button:not(.retry)"
        quiet
        isJust <$> find view ".budget-pending" `shouldReturn` False
        length <$> findAll view ".budget-edit-button" `shouldReturn` 3

    it "offers Try again on a refused change once a read of its page since is still of the text the change was bound to, and sends it again" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
            buttons = findAll view ".budget-refused button" >>= traverse (fmap T.strip . N.textContent)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 0
        quiet
        typeInto view ".budget-edit-form input[name=amount]" "2000"
        click view ".budget-edit-form button[type=submit]"
        quiet
        held writes >>= traverse_ (\h -> answer writes h (Left (Refused "The server could not be reached.")))
        quiet
        textOf view ".budget-refused .budget-pending-state" `shouldReturn` "Not changed: The server could not be reached."
        buttons `shouldReturn` ["Discard"]
        answerHeld w gate
        quiet
        buttons `shouldReturn` ["Try again", "Discard"]
        length <$> findAll view ".budget-edit-button" `shouldReturn` 0
        click view ".budget-refused button.retry"
        quiet
        textOf view ".budget-pending-state" `shouldReturn` "Changing…"
        writeHeld writes
        quiet
        monthText w "2026-12" `shouldReturn` T.replace "| 2100.00 |" "| 2000.00 |" december

    it "writes only the cell changed: a payer in inline code, which a reader who does not administer cannot name, and a note the row hides stay; the list of writes hides the note too" $ withWiki sheetText [("2026-12", coded)] $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        column view "budget-note" `shouldReturn` ["Flowers (hidden)"]
        clickNth view ".budget-edit-button" 0
        quiet
        typeInto view ".budget-edit-form input[name=amount]" "12"
        click view ".budget-edit-form button[type=submit]"
        quiet
        textOf view ".budget-pending-what" `shouldReturn` "Sat 5 Dec · gifts · 12.00 PLN · @ada · Flowers (hidden)"
        writeHeld writes
        quiet
        monthText w "2026-12" `shouldReturn` T.replace "| 10.00 |" "| 12.00 |" coded
        answerHeld w gate
        quiet
        -- A delete waiting shows the note as the row does.
        clickNth view ".budget-delete-button" 0
        quiet
        click view ".budget-delete-ask button.danger"
        quiet
        textOf view ".budget-pending-what" `shouldReturn` "Sat 5 Dec · gifts · 12.00 PLN · @ada · Flowers (hidden)"
        findAll view ".budget-pending" >>= traverse N.textContent >>= (`shouldSatisfy` all (not . T.isInfixOf "for Ann"))

    it "says a change whose answer was lost may have been made, links its page, offers no repeat, and reads the page again" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-delete-button" 1
        quiet
        click view ".budget-delete-ask button.danger"
        quiet
        held writes >>= traverse_ (\h -> answer writes h (Left (Unconfirmed "The connection dropped.")))
        quiet
        textOf view ".budget-unconfirmed .budget-pending-state" `shouldReturn` "It may have been deleted: The connection dropped."
        textOf view ".budget-unconfirmed .budget-pending-page a" `shouldReturn` "December 2026"
        findAll view ".budget-unconfirmed button" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Discard"])
        lastMay <$> writesTold view `shouldReturn` Just WritesState {out = 0, waiting = 0, refused = 1}
        heldOf w gate `shouldReturn` ["2026-12"]
        answerHeld w gate
        quiet
        -- Read again, the page's rows are offered: a correction is bound to
        -- a read asked after the write. The lost one stays until discarded.
        length <$> findAll view ".budget-edit-button" `shouldReturn` 3
        isJust <$> find view ".budget-unconfirmed" `shouldReturn` True
        map (\h -> h.asked) <$> held writes `shouldReturn` []

    it "offers no Edit on a page while an expense added to it is under way, keeps an open form while the page is read again, and closes it, saying why, once read as another text" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 0
        quiet
        typeInto view ".budget-edit-form input[name=note]" "Rent, corrected"
        noteField <- element view ".budget-edit-form input[name=note]"
        -- The two other rows offer Edit.
        length <$> findAll view ".budget-edit-button" `shouldReturn` 2
        -- An expense added to December: while it is under way, no row of
        -- the page offers Edit, since the add changes the text a
        -- correction would be bound to.
        typeInto view ".budget-add input[name=amount]" "5"
        click view ".budget-add button[type=submit]"
        quiet
        length <$> findAll view ".budget-edit-button" `shouldReturn` 0
        -- Its write made, the page is read again; the form stays meanwhile.
        writeHeld writes
        quiet
        heldOf w gate `shouldReturn` ["2026-12"]
        N.isConnected noteField `shouldReturn` True
        valueOf view ".budget-edit-form input[name=note]" `shouldReturn` "Rent, corrected"
        -- Read as another text, the page's form closes and says why.
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-edit-form" `shouldReturn` False
        textOf view ".budget-notice" `shouldReturn` "This expense's page changed since you saw it. Open the expense again to change it."
        length <$> findAll view ".budget-edit-button" `shouldReturn` 4

    it "closes the open row and says why when a newer read of its page is another text, though the row is still there" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 0
        quiet
        savedByOther w "2026-12" (<> "\nPaid from the shared account.\n")
        -- The list read again gives the page's new version.
        input' <- writingInput w gate writes (Just (stopped noon)) editorReading
        setInput view input'
        quiet
        -- While the page is read again, the form stays.
        isJust <$> find view ".budget-edit-form" `shouldReturn` True
        answerHeld w gate
        quiet
        isJust <$> find view ".budget-edit-form" `shouldReturn` False
        textOf view ".budget-notice" `shouldReturn` "This expense's page changed since you saw it. Open the expense again to change it."
        column view "budget-amount" `shouldReturn` ["2100.00 PLN", "42.50 PLN", "10.00 PLN"]

    it "says why the open row closed in the empty sheet, when its page leaves the list and the sheet has no other month" $ withWiki sheetText [("2026-12", december)] $ \w -> do
      gate <- newGate
      writes <- newGate
      input <- writingInput w gate writes (Just (stopped noon)) editorReading
      withView (run w.wiki) surface input $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 0
        quiet
        -- The list read again has no month: the page was deleted.
        setInput view input {under = []}
        quiet
        isJust <$> find view ".budget-edit-form" `shouldReturn` False
        isJust <$> find view ".budget-empty" `shouldReturn` True
        textOf view ".budget-notice" `shouldReturn` "This expense's page is no longer this month's page."

    it "gives the sheet's administrator Paid by, filled with the row's payer, and a reader who may not edit no Edit or Delete" $ withWiki sheetText household $ \w -> do
      gate <- newGate
      writes <- newGate
      admin <- writingInput w gate writes (Just (stopped noon)) adminReading
      withView (run w.wiki) surface admin $ \view -> do
        let quiet = settleHolding view (holds gate <> holds writes)
        quiet
        answerHeld w gate
        quiet
        clickNth view ".budget-edit-button" 1
        quiet
        -- A category the sheet names by a former name stays as written.
        findAll view ".budget-edit-form select option" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["groceries", "home", "transport", "food", "pets"])
        valueOf view ".budget-edit-form input[name=paid-by]" `shouldReturn` "Mama"
        typeInto view ".budget-edit-form input[name=paid-by]" "@admin"
        click view ".budget-edit-form button[type=submit]"
        quiet
        writeHeld writes
        quiet
        -- Only the payer's cell changes: the amount, untouched, stays as
        -- written, with its decimal comma and its code.
        monthText w "2026-12" >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | groceries | 42,50 PLN | @admin | Market, **fresh** |")
        answerHeld w gate
        quiet
        length <$> findAll view ".budget-row-actions" `shouldReturn` 4
        setInput view admin {mayEdit = False}
        quiet
        length <$> findAll view ".budget-row-actions" `shouldReturn` 0
        column view "budget-payer" `shouldReturn` ["@ania", "@admin", ""]

  describe "a note's inlines (noteShown)" $ do
    it "keeps text, its styles, code, math, mentions and links to an absolute address, and makes everything else its text" $ do
      let wiki = [("class", "wikilink")]
      map
        noteShown
        [ [Link [] "https://example.org/rent" "Rent" [Str "rent"]]
        , [Link [] "HTTP://example.org" "" [Str "loud"]]
        , [Link [] "mailto:ann@example.org" "" [Str "mail"]]
        , [Link [] "receipt.pdf" "" [Emph [Str "receipt"]]]
        , [Link [] "/team/groceries" "" [Str "root"]]
        , [Link [] "../2026-11" "" [Str "up"]]
        , [Link [] "#top" "" [Str "here"]]
        , [Link [] "//example.org/x" "" [Str "no scheme"]]
        , [Link [] "http:page" "" [Str "no slashes"]]
        , [Link [] "attachment:bill.pdf" "" [Str "bill"]]
        , [Link wiki "Groceries" "" [Str "Groceries"]]
        , [Link wiki "https://example.org" "" [Str "wiki"]]
        , [Image [] "photo.png" "" [Str "photo"]]
        , [Image [] "https://example.org/photo.png" "" [Str "far"]]
        , [Image [] "photo.png" "" []]
        , [Str "a ", Strong [Link [] "x" "" [Str "b"]], Str " c ", Link [] "y" "" [Str "d"], Str " e"]
        , [Link [] "https://example.org" "" [Str "see ", Image [] "i.png" "" [Str "it"]]]
        , [Mention "ania", Code [] "x", Emoji "tada" "🎉"]
        , [Str "a", SoftBreak, Str "b", LineBreak, Str "c"]
        , [Strikeout [Str "gone"], Hidden [Str "secret"], Math InlineMath "x^2", Math DisplayMath "y"]
        , [Link [] "https://example.org" "" [Str "see ", Hidden [Str "secret"]]]
        , [Link [] "page" "" [Hidden [Str "secret"]]]
        , [Image [] "p.png" "" [Str "cap ", Hidden [Str "secret"]]]
        , [Marked [] [Hidden [Str "secret"]]]
        , [RawHtml "<span class=\"spoiler\">", Str "secret", RawHtml "</span>"]
        , [RawHtml "<template>", Str "secret", RawHtml "</template>", Str " after"]
        , [RawHtml "<b>", Strong [Str "bold"], RawHtml "</b>"]
        , [Str "img ", RawHtml "<img src=\"https://example.org/x.png\">"]
        , [RawHtml "<a href=\"https://example.org\">", Str "raw", RawHtml "</a>"]
        , [RawHtml "<video src=\"https://example.org/v.mp4\">", RawHtml "</video>", RawHtml "<!-- note -->"]
        , [Str "taxi", FootnoteRef 1 "1"]
        , [Marked [("class", "step")] [Strong [Str "marked"]]]
        , [Str "a", InlinePause 1 3, Str "b", MisplacedPause 1 5 "No pause here."]
        , [Link [] "https://example.org" "" [Str "x ", RawHtml "<img src=\"https://example.org/i.png\">", FootnoteRef 2 "2"]]
        ]
        `shouldBe` [ [Link [] "https://example.org/rent" "Rent" [Str "rent"]]
                   , [Link [] "HTTP://example.org" "" [Str "loud"]]
                   , [Link [] "mailto:ann@example.org" "" [Str "mail"]]
                   , [Emph [Str "receipt"]]
                   , [Str "root"]
                   , [Str "up"]
                   , [Str "here"]
                   , [Str "no scheme"]
                   , [Str "no slashes"]
                   , [Str "bill"]
                   , [Str "Groceries"]
                   , [Str "wiki"]
                   , [Str "photo"]
                   , [Str "far"]
                   , []
                   , [Str "a ", Strong [Str "b"], Str " c d e"]
                   , [Link [] "https://example.org" "" [Str "see it"]]
                   , [Mention "ania", Code [] "x", Emoji "tada" "🎉"]
                   , [Str "a", SoftBreak, Str "b", LineBreak, Str "c"]
                   , [Strikeout [Str "gone"], Str "(hidden)", Math InlineMath "x^2", Math DisplayMath "y"]
                   , [Link [] "https://example.org" "" [Str "see (hidden)"]]
                   , [Str "(hidden)"]
                   , [Str "cap (hidden)"]
                   , [Str "(hidden)"]
                   , [Str "(hidden)"]
                   , [Str " after"]
                   , [Strong [Str "bold"]]
                   , [Str "img "]
                   , [Str "raw"]
                   , []
                   , [Str "taxi"]
                   , [Str "marked"]
                   , [Str "ab"]
                   , [Link [] "https://example.org" "" [Str "x "]]
                   ]

  describe "the page view" $ do
    let offForMe = noPlugins {mine = Map.fromList [(PluginId "budget", PluginChoice {state = PluginOff, options = Nothing})]}
        pageInput w known ps path = Page.Input {context = (viewContextAs w.router w.admin w.spaces 0) {plugins = known}, space = w.team, pages = ps, path = slugs path, version = Nothing, feed = Nothing, clock = Nothing}
    it "shows a sheet's text, then the sheet, and the sheet as a document while the plugin is off, for the reader or for the wiki" $ withWiki sheetText household $ \w -> do
      ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
      withView (run w.wiki) Page.component (pageInput w noPlugins ps ["household"]) $ \view -> do
        settle view
        textOf view ".page-text" >>= (`shouldSatisfy` T.isInfixOf "Our household's expenses.")
        drawn <- html view
        T.breakOn "budget-sheet" drawn `shouldSatisfy` (T.isInfixOf "page-text" . fst)
        textOf view ".budget-reading" `shouldReturn` "Reading…"
      for_ [offForMe, noPlugins {offForWiki = Set.fromList [PluginId "budget"]}] $ \known ->
        withView (run w.wiki) Page.component (pageInput w known ps ["household"]) $ \view -> do
          settle view
          isJust <$> find view ".budget-sheet" `shouldReturn` False
          -- The settings are the list they are written as.
          findAll view ".page-text li" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldSatisfy` elem "Currency: PLN")

  describe "New page" $ do
    let newPage w known ps = NewPage.Input {context = (viewContextAs w.router w.admin w.spaces 0) {plugins = known}, space = w.team, pages = ps, parent = Nothing}
        offForMe = noPlugins {mine = Map.fromList [(PluginId "budget", PluginChoice {state = PluginOff, options = Nothing})]}
        kindsOffered view = findAll view ".new-page-kind-choice" >>= traverse (fmap (T.takeWhile (/= ' ') . T.strip) . N.textContent)
    it "offers a budget while the plugin is on, with its two templates, and makes a sheet with settlement from the second" $ withWiki sheetText household $ \w -> do
      ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
      withView (run w.wiki) NewPage.component (newPage w offForMe ps) $ \view -> do
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation", "Calendar"]
      withView (run w.wiki) NewPage.component (newPage w noPlugins ps) $ \view -> do
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation", "Calendar", "Budget"]
        typeInto view ".new-page-title" "Our money"
        kinds <- findAll view ".new-page-kind-choice input"
        maybe (expectationFailure "no fourth kind offered") clickNode (atMay kinds 3)
        settle view
        starts <- findAll view ".new-page-choice" >>= traverse (fmap T.strip . N.textContent)
        map (T.unwords . T.words) starts `shouldBe` ["Blank An empty page.", "Budget Built in.", "Budget with settlement Built in."]
        inputs <- findAll view ".new-page-choice input"
        maybe (expectationFailure "no second template offered") clickNode (atMay inputs 2)
        click view ".new-page-form button[type=submit]"
        settle view
      made <- runMemDOM (run w.wiki (getPage w.team.id (slugs ["our-money"])))
      ((\p -> (p.kind, "- Settlement: on" `T.isInfixOf` p.body, "- Currency:\n" `T.isInfixOf` p.body)) <$> made) `shouldBe` Right (budgetKind, True, True)
