-- | A budget's sheet ("Wiki.App.Plugin.Budget"), on the in-memory DOM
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
-- The rules over every order of answers and changes are the machine's
-- properties ("Test.BudgetMachine").
module Test.BudgetDom (spec) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (LocalTime (..), TimeOfDay (..), diffLocalTime, fromGregorian)
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.Subscription qualified as HS
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec hiding (pending)
import Wiki.Api.Plugins (PluginChoice (..), PluginId (..), PluginState (..), Plugins (..), noPlugins)
import Wiki.App.Backend (MonadWiki (..), Session, session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin (Child (..), KindInput (..), PageText (..), ReaderClock (..), WriteFailure (..), linkTo)
import Wiki.App.Plugin.Budget (noteShown, surface)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Common (Context (..), pageRouteOf)
import Wiki.App.View.NewPage qualified as NewPage
import Wiki.App.View.Page qualified as Page
import Wiki.Core.Id (PageId, UserId (..))
import Wiki.Core.Markdown.Ast (Inline (..), MathKind (..))
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (budgetKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))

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

-- | Answer every read the gate holds with the page's own text.
answerHeld :: Wiki -> Gate PageId (Either Text PageText) -> IO ()
answerHeld w gate = do
  ps <- orPanic <$> runMemDOM (run w.wiki (listPages w.team.id))
  hs <- held gate
  for_ hs $ \h -> for_ (find' h.asked ps) $ \c -> answer gate h (Right PageText {id = c.id, title = c.title, body = Map.findWithDefault "" c.id w.texts, updatedAt = c.updatedAt})
  where
    find' p = headMay . filter (\c -> c.id == p)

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
        findAll view ".budget-expenses th" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Day", "Category", "Amount", "Note"])
        findAll view ".budget-settings dd" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldSatisfy` (\ds -> atMay ds 1 == Just "Off"))

    it "says an empty sheet has no expenses, and how to add some to whoever may edit it" $ withWiki "Nothing yet.\n" [] $ \w -> do
      gate <- newGate
      input <- inputOf w gate (Just (stopped noon))
      withView (run w.wiki) surface input $ \view -> do
        settleHolding view (holds gate)
        textOf view ".budget-empty" `shouldReturn` "No expenses yet. To add some, make a page under this sheet titled with the month, such as 2026-12, holding a table with the columns Day, Category, Amount, Paid by and Note."
        heldOf w gate `shouldReturn` []
        -- The defaults: no currency, settlement off, the seven categories.
        findAll view ".budget-settings dd"
          >>= traverse (fmap T.strip . N.textContent)
          >>= (`shouldBe` ["None named", "Off", "home, transport, food, health, entertainment, pets, other"])
        setInput view input {mayEdit = False}
        settle view
        textOf view ".budget-empty" `shouldReturn` "No expenses yet."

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
