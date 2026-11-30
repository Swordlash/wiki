-- | The start page's "Today" ("Wiki.App.Plugin.Calendar.Brief") on the
-- in-memory DOM ("Test.Harness.MemDom"), over the demo's wiki: the real
-- section, given the host's reads of the calendars' pages
-- ("Wiki.App.Plugin.Host"'s 'ownPages') over the in-memory backend and a
-- clock fixed at noon of 27 November 2026.
--
-- The host first: a list answers a calendar with the pages directly under
-- it, no page under those; another kind of page is no calendar; a page
-- that is not there is gone; a calendar looked for in a space it has left
-- is found where it is now; a read refuses another page found at a
-- reference's path.
--
-- Then the section: nothing for a reader with no subscription; before the
-- start page settles, or without a clock, the heading and its place, as
-- the server renders it, and nothing asked; then today's entries in one
-- list, whole-day first and then by the hour, each with its calendar's
-- name, a highlighted one bold, a done task struck and a missed one red
-- and named so; the highlighted tasks missed on the days before under
-- "Still to do"; the calendars with no page today; a calendar gone with
-- "Unsubscribe"; a failed read with "Try again", which reads it again.
--
-- The rules over every order of answers are the machine's properties
-- ("Test.CalendarBriefMachine").
module Test.CalendarBriefDom (spec) where

import Data.Aeson (Value, object, (.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (LocalTime (..), TimeOfDay (..), fromGregorian)
import Halogen qualified as H
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec hiding (pending)
import Wiki.App.Backend (MonadWiki (..), Session, session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin (OptionsChange (..), OwnPage (..), OwnPages (..), PageText (..), Plugin (..), ReaderClock (..), StartInput (..), StartSection (..), Unreached (..))
import Wiki.App.Plugin.Calendar (calendar)
import Wiki.App.Plugin.Host (ownPages)
import Wiki.App.Plugin.Host.Ref (PageRef (..))
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Common (Context)
import Wiki.Core.Id (PageId (..), UserId (..))
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (calendarKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

run :: IORef MemState -> MemWiki MemDOM a -> MemDOM a
run = runMemWiki

-- | The demo's team space with two calendars: "Work", with today's page
-- and the 25th's, and a page under today's; and "Home", with the 26th's
-- only. A document "Notes" in the space, and the projects' space.
data Wiki = Wiki
  { wiki :: IORef MemState
  , router :: Router Route
  , spaces :: [Space]
  , team :: Space
  , projects :: Space
  , work :: P.Page
  , home :: P.Page
  , notes :: P.Page
  , today :: P.Page
  , admin :: Session
  }

withWiki :: (Wiki -> IO a) -> IO a
withWiki body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  router <- runMemDOM (run wiki (Router.newRouter "/" Unknown route))
  w <- runMemDOM . run wiki $ do
    admin <- session
    team <- orPanic <$> getSpace (slugs ["team"])
    projects <- orPanic <$> getSpace (slugs ["team", "projects"])
    work <- orPanic <$> createPageOf calendarKind team.id Nothing "Work" ""
    today <- orPanic <$> createPage team.id (Just work.id) "2026-11-27" "{.day}\n- 15:00 Review\n- ! Plan the week\n- [ ] ! 09:00 Call the bank\n- [x] 08:00 Coffee\n- [ ] 18:00 Shop\n"
    _ <- orPanic <$> createPage team.id (Just today.id) "2026-11-28" "Not a day of Work: under a day."
    _ <- orPanic <$> createPage team.id (Just work.id) "2026-11-25" "{.day}\n- [ ] ! Send the invoice\n- [ ] Not highlighted\n- [x] ! Done already\n"
    home <- orPanic <$> createPageOf calendarKind team.id Nothing "Home" ""
    _ <- orPanic <$> createPage team.id (Just home.id) "2026-11-26" "{.day}\n- ! Water the plants\n"
    notes <- orPanic <$> createPage team.id Nothing "Notes" "Not a calendar."
    spaces <- listSpaces
    pure Wiki {wiki, router, spaces, team, projects, work, home, notes, today, admin}
  outcome <- body w
  Router.stop router
  pure outcome

contextOf :: Wiki -> Context
contextOf w = viewContextAs w.router w.admin w.spaces 0

-- | The clock fixed at noon of 27 November 2026.
noon :: ReaderClock
noon = ReaderClock {readNow = pure (LocalTime (fromGregorian 2026 11 27) (TimeOfDay 12 0 0)), waitUntil = \_ -> pure 3600}

-- | Options subscribed to these calendars, in their space.
subscribedTo :: Wiki -> [P.Page] -> Maybe Value
subscribedTo w cs = Just (object ["subscriptions" .= [object ["page" .= c.id, "space" .= w.team.id] | c <- cs]])

-- | The section's input for the administrator, settled, with the clock.
inputOf :: OwnPages (MemWiki MemDOM) -> Maybe Value -> StartInput (MemWiki MemDOM)
inputOf own options =
  StartInput
    { user = Just (UserId "user-admin")
    , reader = 0
    , options
    , refused = Nothing
    , writingOptions = False
    , settingsRead = True
    , pageSettled = True
    , clock = Just noon
    , own
    }

section :: H.Component (Const Void) (StartInput (MemWiki MemDOM)) OptionsChange (MemWiki MemDOM)
section = case (calendar :: Plugin (MemWiki MemDOM)).start of
  Just s -> s.surface
  Nothing -> panic "the calendar brings no section of the start page"

listIn :: Wiki -> [(PageId, Maybe Space)] -> IO (Map PageId (Either Unreached OwnPage))
listIn w wanted = runMemDOM (run w.wiki ((ownPages (contextOf w) (Just calendarKind)).list [(p, (\s -> s.id) <$> sp) | (p, sp) <- wanted]))

spec :: Spec
spec = describe "the start page's Today" $ do
  describe "the host's reads of a plugin's own pages" $ do
    it "lists a calendar with the pages directly under it, and no page under those" $ withWiki $ \w -> do
      listed <- listIn w [(w.work.id, Just w.team)]
      case Map.lookup w.work.id listed of
        Just (Right o) -> sort (map (\(c, _) -> c.title) o.under) `shouldBe` ["2026-11-25", "2026-11-27"]
        other -> expectationFailure ("not listed: " <> show (void <$> other))
    it "refuses a page of another kind, and gives a page that is not there as gone" $ withWiki $ \w -> do
      listed <- listIn w [(w.notes.id, Just w.team), (PageId "no-such-page", Just w.team)]
      (either Just (const Nothing) <$> Map.lookup w.notes.id listed) `shouldBe` Just (Just (NotOwnKind "Notes"))
      (either Just (const Nothing) <$> Map.lookup (PageId "no-such-page") listed) `shouldBe` Just (Just Gone)
    it "finds a calendar where it is now when it has left the space it was known in" $ withWiki $ \w -> do
      listed <- listIn w [(w.home.id, Just w.projects)]
      (isRight <$> Map.lookup w.home.id listed) `shouldBe` Just True
    it "asks the backend for a space the tab's list of spaces does not hold, rather than calling the calendar gone" $ withWiki $ \w -> do
      let unknowing = viewContextAs w.router w.admin [] 0
      listed <- runMemDOM (run w.wiki ((ownPages unknowing (Just calendarKind)).list [(w.home.id, Nothing)]))
      case Map.lookup w.home.id listed of
        Just (Right o) -> o.page.title `shouldBe` "Home"
        other -> expectationFailure ("not listed: " <> show (void <$> other))
    it "reads a page by its reference, and refuses another page found at its path" $ withWiki $ \w -> do
      listed <- listIn w [(w.work.id, Just w.team)]
      let own = ownPages (contextOf w) (Just calendarKind)
      case Map.lookup w.work.id listed of
        Just (Right o) -> do
          let (_, todayRef) = fromMaybe (panic "no day") (head [x | x@(c, _) <- o.under, c.title == "2026-11-27"])
          ((\p -> p.title) <$>) <$> runMemDOM (run w.wiki (own.readPage todayRef)) `shouldReturn` Right "2026-11-27"
          runMemDOM (run w.wiki (own.readPage PageRef {space = todayRef.space, path = todayRef.path, page = w.notes.id, route = todayRef.route})) >>= (`shouldSatisfy` isLeft)
        _ -> expectationFailure "not listed"

  describe "the section" $ do
    it "draws nothing for a reader with no subscription" $ withWiki $ \w -> do
      withView (run w.wiki) section (inputOf (ownPages (contextOf w) (Just calendarKind)) Nothing) $ \view -> do
        settle view
        isJust <$> find view ".start-brief" `shouldReturn` False

    it "draws its heading and its place, and reads nothing, before the start page settles or without a clock" $ withWiki $ \w -> do
      asked <- newIORef (0 :: Int)
      let own0 = ownPages (contextOf w) (Just calendarKind)
          counted = own0 {list = \x -> liftIO (atomicModifyIORef' asked (\n -> (n + 1, ()))) >> own0.list x}
          unsettled = (inputOf counted (subscribedTo w [w.work])) {pageSettled = False}
      server <- withView (run w.wiki) section unsettled {clock = Nothing} $ \view -> settle view >> html view
      withView (run w.wiki) section unsettled $ \view -> do
        settle view
        html view `shouldReturn` server
        textOf view ".start-brief-title" `shouldReturn` "Today"
        textOf view ".start-brief-status" `shouldReturn` "Reading your calendars…"
        readIORef asked `shouldReturn` 0
        setInput view unsettled {pageSettled = True}
        settle view
        readIORef asked `shouldReturn` 1

    it "lists today's entries, whole-day first and then by the hour, each with its calendar and its marks" $ withWiki $ \w -> do
      withView (run w.wiki) section (inputOf (ownPages (contextOf w) (Just calendarKind)) (subscribedTo w [w.work, w.home])) $ \view -> do
        settle view
        (findAll view ".start-brief-body > .start-brief-list .start-brief-label" >>= traverse textContent) `shouldReturn` ["Plan the week", "Coffee", "Call the bank", "Review", "Shop"]
        (findAll view ".start-brief-body > .start-brief-list .start-brief-calendar" >>= traverse textContent) `shouldReturn` replicate 5 "Work"
        (findAll view ".start-brief-body > .start-brief-list .start-brief-highlight .start-brief-label" >>= traverse textContent) `shouldReturn` ["Plan the week", "Call the bank"]
        (findAll view ".start-brief-body > .start-brief-list .start-brief-done .start-brief-label" >>= traverse textContent) `shouldReturn` ["Coffee"]
        -- 09:00 has passed at noon: the task to do is missed, and says so.
        (findAll view ".start-brief-body > .start-brief-list .start-brief-missed .start-brief-label" >>= traverse textContent) `shouldReturn` ["Call the bank"]
        textOf view ".start-brief-body > .start-brief-list .start-brief-missed .visually-hidden" `shouldReturn` "Missed: "
        -- A screen reader hears what each task is, as in the calendar's
        -- month; an entry that is no task is named nothing.
        (findAll view ".start-brief-body > .start-brief-list .visually-hidden" >>= traverse textContent) `shouldReturn` ["Done: ", "Missed: ", "To do: "]
        (findAll view ".start-brief-body > .start-brief-list .start-brief-entry:not(.start-brief-done):not(.start-brief-missed) .visually-hidden" >>= traverse textContent) `shouldReturn` ["To do: "]
        -- The highlighted task not done of the 25th, under its date; not
        -- the one not highlighted, nor the one done.
        textOf view ".start-brief-date" `shouldReturn` "Wednesday, 25 November"
        (findAll view ".start-brief-earlier .start-brief-label" >>= traverse textContent) `shouldReturn` ["Send the invoice"]
        -- Home has no page today.
        textOf view ".start-brief-no-page" `shouldReturn` "No page for today in Home."
        find view ".start-brief" >>= traverse N.attributeList >>= (`shouldBe` Just ["true"]) . fmap (\as -> [v | ((_, k), v) <- as, k == "data-drawn"])

    it "says when there is nothing for today" $ withWiki $ \w -> do
      withView (run w.wiki) section (inputOf (ownPages (contextOf w) (Just calendarKind)) (subscribedTo w [w.home])) $ \view -> do
        settle view
        textOf view ".start-brief-empty" `shouldReturn` "Nothing for today."

    it "offers to unsubscribe from a calendar that is gone or no calendar, as an edit of the options" $ withWiki $ \w -> do
      let options = subscribedTo w [w.notes]
      withView (run w.wiki) section (inputOf (ownPages (contextOf w) (Just calendarKind)) options) $ \view -> do
        settle view
        textOf view ".start-brief-gone" >>= (`shouldSatisfy` T.isInfixOf "“Notes” is no longer a calendar.")
        click view ".start-brief-unsubscribe"
        settle view
        ((\os -> [edit options | ChangeOptions edit <- os]) <$> outputs view) `shouldReturn` [Right Nothing]

    it "says how many days could not be read, and reads them again on Try again" $ withWiki $ \w -> do
      failing <- newIORef True
      let own0 = ownPages (contextOf w) (Just calendarKind)
          own = own0 {readPage = \r -> liftIO (readIORef failing) >>= bool (own0.readPage r) (pure (Left "The network is down."))}
      withView (run w.wiki) section (inputOf own (subscribedTo w [w.work])) $ \view -> do
        settle view
        textOf view ".start-brief-failed p" `shouldReturn` "The entries of 2 days could not be read."
        writeIORef failing False
        click view ".start-brief-failed .retry"
        settle view
        textOf view ".start-brief-failed" `shouldReturn` ""
        (findAll view ".start-brief-body > .start-brief-list .start-brief-label" >>= traverse textContent) `shouldReturn` ["Plan the week", "Coffee", "Call the bank", "Review", "Shop"]

    it "says nothing for today only once every calendar is listed and today's pages read, and never over a failure" $ withWiki $ \w -> do
      let own0 = ownPages (contextOf w) (Just calendarKind)
          down = own0 {list = \wanted -> pure (Map.fromList [(p, Left (Unlisted "The network is down.")) | (p, _) <- wanted])}
      -- Home has no page today; its list fails: what today holds is not
      -- known, and the failure says so.
      withView (run w.wiki) section (inputOf down (subscribedTo w [w.home])) $ \view -> do
        settle view
        isJust <$> find view ".start-brief-empty" `shouldReturn` False
        textOf view ".start-brief-failed p" >>= (`shouldSatisfy` T.isInfixOf "could not be")
      -- The same, listed: nothing for today.
      withView (run w.wiki) section (inputOf own0 (subscribedTo w [w.home])) $ \view -> do
        settle view
        textOf view ".start-brief-empty" `shouldReturn` "Nothing for today."

    it "points to the calendar's own page for a space that asks each time it is opened" $ withWiki $ \w -> do
      let own0 = ownPages (contextOf w) (Just calendarKind)
          gated = own0 {list = \wanted -> pure (Map.fromList [(p, Left Gated) | (p, _) <- wanted])}
      withView (run w.wiki) section (inputOf gated (subscribedTo w [w.work])) $ \view -> do
        settle view
        textOf view ".start-brief-locked" `shouldReturn` "An encrypted calendar that asks for your passkey or password each time: its entries are shown on its own page."
        (find view ".start-brief-locked a" >>= traverse (N.attribute "href")) `shouldReturn` Just (Just ("/l/" <> w.work.id.text <> "/"))
        isJust <$> find view ".start-brief-empty" `shouldReturn` False
