-- | A route followed away from a budget's sheet while an expense is being
-- written ("Wiki.App.Shell"'s 'Wiki.App.Shell.KindWritesOut'), on the
-- in-memory DOM: the whole shell over the demo's wiki, the sheet's page
-- shown, and the host's save of a month's page held in a gate until the
-- test lets it run or refuses it.
--
-- While the write is out, a link followed shows that a change is being
-- saved, with a busy mark and a way to leave without waiting, and the
-- page stays. The write made, the shell goes on to the route by itself; the
-- write refused, the question closes and the sheet shows the refusal;
-- "Leave without waiting" leaves at once; back at the sheet's address
-- while it waits, the reader stays there once the write is made. While
-- the sheet shows a refused expense, a link followed asks whether to leave
-- and lose it ('Wiki.App.Shell.KindWritesRefused'): Stay keeps the page
-- and the expense, Leave follows the link; discarded, nothing is asked.
-- An expense whose save's answer was lost asks the same. Under that
-- question the sheet still works: "Try again" or "Discard" closes it, and
-- the reader stays.
--
-- And what keeps the sheet on the screen with its expenses: an expense
-- whose save's answer was lost has the space's pages listed again, and
-- only listed, so that a page someone else made under the sheet shows,
-- and a list that fails (the connection down) changes nothing; and a
-- reload for another reason (the ticks of the sheet's tasks saved) that
-- fails keeps the sheet while expenses are being added.
--
-- The question names everything leaving would lose, each count of the
-- writes a fact of its own (an expense refused beside one still being
-- added), and closes at any change of them (one of two refused
-- discarded), or when the reader goes back to the sheet; expenses dropped
-- unsaved (another reader, or the sheet gone from the screen) close the
-- wait, and the reader stays. Underneath: a list of the pages waits for a
-- load of the space out, and a load started while a list is out is
-- followed by one more list; a load that fails and keeps the content
-- takes no ticket from a list out; and a failed fetch lets go of its own
-- addresses only.
-- The page view's own rule, that
-- only the surface mounted now counts, and the machine's, that the state
-- is told at each change, are tested with them ("Test.BudgetDom",
-- wiki-plugin-budget's "Test.BudgetMachine").
module Test.BudgetLeaveDom (spec) where

import Control.Monad.IO.Unlift (MonadUnliftIO, withRunInIO)
import Control.Monad.Primitive (PrimMonad)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.UUID (MonadUUID (..))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Class (MonadAttributes, MonadBrowserDOM, MonadDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec
import Wiki.App (component, input)
import Wiki.App.Assistant (MonadAssistant)
import Wiki.App.Assistant.Sync (MonadVault)
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), UrlOwner (..), WikiError (..))
import Wiki.App.Backend.Admin (MonadAdmin (..))
import Wiki.App.Backend.Comments (MonadComments)
import Wiki.App.Backend.Encrypted (MonadEncryption)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Backend.Notifications (MonadNotifications)
import Wiki.App.Backend.Plugins (MonadPlugins)
import Wiki.App.Backend.Stars (MonadStars)
import Wiki.App.Backend.WhatsNew (MonadWhatsNew)
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.DemoUsers (MonadDemoUsers)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Route (Route (..), route)
import Wiki.App.Security (MonadSecurity)
import Wiki.App.Shell qualified as Shell
import Wiki.App.View.Common (WritesState (..))
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (PageKind (..), budgetKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

-- | 'Holder' is the demo's backend with the saves of a page and the
-- creates held in the gate, by what they write, until the test lets each
-- run ('Right') or refuses it ('Left'); and a switch that cuts the
-- connection ('Holding''s @offline@).
newtype Holder m a = Holder (ReaderT Holding m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadUnliftIO, PrimMonad)

-- | 'Holding' is what 'Holder' holds: the gate of the writes, and whether
-- the connection is down. While it is, a read of a space, of its pages or
-- of a page answers 'Unreachable', and so does the read of the session,
-- by throwing it, as the HTTP backend does. The writes the gate lets go
-- are not cut. And whether the lists of a space's pages are held in the
-- gate too (as @"list"@), and the owners of addresses: each a new number,
-- and those let go, in order.
data Holding = Holding
  { gate :: Gate Text (Either WikiError ())
  , offline :: IORef Bool
  , holdLists :: IORef Bool
  , owners :: IORef Int
  , released :: IORef [UrlOwner]
  }

instance MonadTrans Holder where
  lift = Holder . lift

deriving newtype instance (MonadDOM m) => MonadDOM (Holder m)

deriving newtype instance (MonadAttributes m) => MonadAttributes (Holder m)

deriving newtype instance (MonadBrowserDOM m) => MonadBrowserDOM (Holder m)

instance (MonadIslands m) => MonadIslands (Holder m)

instance (MonadUUID m) => MonadUUID (Holder m) where
  generateV4 = lift generateV4

instance (MonadWiki m, MonadIO m) => MonadWiki (Holder m) where
  savePageKeepingDraft p v t b = heldBy ("save " <> t) >>= either (pure . Left) (const (lift (savePageKeepingDraft p v t b)))
  createPageOf k s p t b = heldBy ("create " <> t) >>= either (pure . Left) (const (lift (createPageOf k s p t b)))
  getSpace path = cut (lift (getSpace path))
  listPages space = do
    holding <- Holder ask >>= liftIO . readIORef . (\h -> h.holdLists)
    allowed <- if holding then heldBy "list" else pure (Right ())
    either (pure . Left) (const (cut (lift (listPages space)))) allowed
  newUrlOwner = Holder ask >>= \h -> liftIO (atomicModifyIORef' h.owners (\n -> (n + 1, UrlOwner (n + 1))))
  releaseUrls o = Holder ask >>= \h -> liftIO (modifyIORef' h.released (<> [o]))
  getPage space path = cut (lift (getPage space path))
  session = isOffline >>= \o -> if o then liftIO (throwIO down) else lift session

instance (MonadWiki m, MonadUnliftIO m) => MonadLoad (Holder m) where
  atOnce = fmap Just
  attempt p = withRunInIO (\run -> try (run p))

instance (MonadAdmin m) => MonadAdmin (Holder m)

instance (MonadComments m) => MonadComments (Holder m)

instance (MonadNotifications m) => MonadNotifications (Holder m)

instance (MonadStars m) => MonadStars (Holder m)

instance (MonadWhatsNew m) => MonadWhatsNew (Holder m)

instance (MonadSecurity m) => MonadSecurity (Holder m)

instance (MonadAssistant m, MonadIO m) => MonadAssistant (Holder m)

instance (MonadVault m) => MonadVault (Holder m)

instance (MonadEncryption m) => MonadEncryption (Holder m)

instance (MonadDemoUsers m) => MonadDemoUsers (Holder m)

instance (MonadPlugins m, MonadIO m) => MonadPlugins (Holder m)

-- | Wait until the test lets this write go.
heldBy :: (MonadIO m) => Text -> Holder m (Either WikiError ())
heldBy what = Holder ask >>= \h -> liftIO (hold h.gate what)

-- | Whether the connection is down now.
isOffline :: (MonadIO m) => Holder m Bool
isOffline = Holder ask >>= liftIO . readIORef . (\h -> h.offline)

-- | A read, or 'Unreachable' while the connection is down.
cut :: (MonadIO m) => Holder m (Either WikiError a) -> Holder m (Either WikiError a)
cut read' = isOffline >>= \o -> if o then pure (Left down) else read'

-- | What a read answers while the connection is down.
down :: WikiError
down = Unreachable "The connection is down."

-- | The sheet's text: settlement off, the default categories, and a task.
sheetText :: Text
sheetText = "Our household's expenses.\n\n- [ ] Pay the rent\n"

-- | December's page, with one expense.
december :: Text
december = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2026-12-01 | home | 2100.00 |  | Rent |\n"

-- | The shell over the demo's wiki, the administrator signed in, with a
-- sheet "Household" in the team space holding December's page, at the
-- sheet's page; the body gets the view, the router, the wiki, the gate and a way to
-- settle while the gate holds what it holds.
withSheet :: (View Shell.Query (Shell.Input (Holder (MemWiki MemDOM))) Void -> Router Route -> IORef MemState -> Gate Text (Either WikiError ()) -> IO () -> IO a) -> IO a
withSheet body = withSheetOffline (\view router wiki gate quiet _ -> body view router wiki gate quiet)

-- | 'withSheet', with the switch that cuts the connection given to the
-- body too.
withSheetOffline :: (View Shell.Query (Shell.Input (Holder (MemWiki MemDOM))) Void -> Router Route -> IORef MemState -> Gate Text (Either WikiError ()) -> IO () -> IORef Bool -> IO a) -> IO a
withSheetOffline body = withSheetHolding (\view router wiki h quiet -> body view router wiki h.gate quiet h.offline)

-- | 'withSheet', with all of what the backend holds given to the body.
withSheetHolding :: (View Shell.Query (Shell.Input (Holder (MemWiki MemDOM))) Void -> Router Route -> IORef MemState -> Holding -> IO () -> IO a) -> IO a
withSheetHolding body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  gate <- newGate
  offline <- newIORef False
  holdLists <- newIORef False
  owners <- newIORef 0
  released <- newIORef []
  let holding = Holding {gate, offline, holdLists, owners, released}
      run :: Holder (MemWiki MemDOM) a -> MemDOM a
      run (Holder p) = runMemWiki wiki (runReaderT p holding)
  _ <- runMemDOM . runMemWiki wiki $ do
    team <- orPanic <$> getSpace (slugs ["team"])
    sheet <- orPanic <$> createPageOf budgetKind team.id Nothing "Household" sheetText
    orPanic <$> createPage team.id (Just sheet.id) "2026-12" december
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  Router.redirect router (Page (slugs ["team"]) (slugs ["household"]))
  let quiet view = settleHolding view (holds gate)
  result <- withView run (component @Void) (input router) $ \view -> do
    quiet view
    body view router wiki holding (quiet view)
  Router.stop router
  pure result

-- | Add an expense of this amount with the sheet's form: natively the
-- page view has no clock, so the day is typed.
addExpense :: View q i o -> Text -> IO ()
addExpense view amount = do
  typeInto view ".budget-add input[name=day]" "2026-12-02"
  typeInto view ".budget-add input[name=amount]" amount
  click view ".budget-add button[type=submit]"

-- | December's text as the wiki holds it now.
decemberNow :: IORef MemState -> IO Text
decemberNow wiki = runMemDOM . runMemWiki wiki $ do
  team <- orPanic <$> getSpace (slugs ["team"])
  (\p -> p.body) . orPanic <$> getPage team.id (slugs ["household", "2026-12"])

-- | The texts of the expenses being added, in order.
pendingTexts :: View q i o -> IO [Text]
pendingTexts view = findAll view ".budget-pending-expense" >>= traverse (fmap T.strip . N.textContent)

-- | The months the sheet lists.
monthsListed :: View q i o -> IO [Text]
monthsListed view = findAll view ".budget-month" >>= traverse (fmap T.strip . N.textContent)

-- | Whether the sheet is shown.
sheetShown :: View q i o -> IO Bool
sheetShown view = isJust <$> find view ".budget-sheet"

spec :: Spec
spec = describe "a route followed away from a budget's sheet while an expense is written, and the sheet kept through lists and reloads" $ do
  it "waits, saying a change is being saved, and goes on to the route by itself once the expense is written" $ withSheet $ \view _ wiki gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= (`shouldBe` ["save 2026-12"]) . map (\h -> h.asked)
    click view ".wiki-brand"
    quiet
    -- The busy mark is three dots, hidden from screen readers.
    textOf view ".leave-waiting p" >>= (`shouldSatisfy` T.isSuffixOf "A change to this page is being saved. The page you asked for opens once it is saved.")
    (find view ".leave-waiting .busy-dots" >>= traverse (N.attribute "aria-hidden")) `shouldReturn` Just (Just "true")
    (find view ".leave-waiting" >>= traverse (\n -> (,) <$> N.attribute "role" n <*> N.attribute "aria-busy" n)) `shouldReturn` Just (Just "status", Just "true")
    textOf view ".leave-waiting button" `shouldReturn` "Leave without waiting"
    -- Not a question: no Leave and no Stay.
    isJust <$> find view ".leave-confirm button.danger" `shouldReturn` False
    sheetShown view `shouldReturn` True
    held gate >>= traverse_ (\h -> answer gate h (Right ()))
    quiet
    decemberNow wiki >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 4.00 |  |  |")
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` False

  it "closes the wait and stays on the sheet, which shows why, when the expense is refused" $ withSheet $ \view _ wiki gate quiet -> do
    addExpense view "4"
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-waiting" `shouldReturn` True
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` True
    textOf view ".budget-refused .budget-pending-state" >>= (`shouldSatisfy` T.isPrefixOf "Not added: ")
    decemberNow wiki `shouldReturn` december

  it "leaves at once on \"Leave without waiting\"" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "4"
    quiet
    click view ".wiki-brand"
    quiet
    click view ".leave-waiting button"
    settle view
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` False
    -- The write's fork went with the sheet.
    held gate >>= traverse_ (\h -> answer gate h (Right ()))
    settle view

  it "stays, and follows nothing once the expense is written, when the reader goes back to the sheet's address while it waits" $ withSheet $ \view router wiki gate quiet -> do
    addExpense view "4"
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-waiting" `shouldReturn` True
    -- Back, as the browser's button: the route shown again.
    Router.redirect router (Page (slugs ["team"]) (slugs ["household"]))
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    held gate >>= traverse_ (\h -> answer gate h (Right ()))
    quiet
    decemberNow wiki >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 4.00 |  |  |")
    sheetShown view `shouldReturn` True

  it "asks before leaving a refused expense: Stay keeps it, Leave follows the link" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    textOf view ".budget-refused .budget-pending-state" >>= (`shouldSatisfy` T.isPrefixOf "Not added: ")
    let asked = do
          click view ".wiki-brand"
          quiet
          textOf view ".leave-confirm p" `shouldReturn` "This page has a change to its expenses that was not saved. Leave the page and lose it?"
          findAll view ".leave-confirm button" >>= traverse (fmap T.strip . N.textContent) >>= (`shouldBe` ["Leave", "Stay"])
          sheetShown view `shouldReturn` True
    asked
    click view ".leave-confirm button:not(.danger)"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    isJust <$> find view ".budget-refused" `shouldReturn` True
    asked
    click view ".leave-confirm button.danger"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` False

  it "asks the same before leaving an expense whose save's answer was lost, which may have been added" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left (Unreachable "the network")))
    quiet
    textOf view ".budget-unconfirmed .budget-pending-state" >>= (`shouldSatisfy` T.isPrefixOf "It may have been added: ")
    click view ".wiki-brand"
    quiet
    textOf view ".leave-confirm p" `shouldReturn` "This page has a change to its expenses that was not saved. Leave the page and lose it?"
    sheetShown view `shouldReturn` True

  it "keeps the sheet's buttons working under the question, and closes it, staying, when the refused expense is tried again" $ withSheet $ \view _ wiki gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    click view ".wiki-brand"
    quiet
    textOf view ".leave-confirm p" `shouldReturn` "This page has a change to its expenses that was not saved. Leave the page and lose it?"
    -- The sheet's buttons are there under the question.
    click view ".budget-refused button.retry"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    textOf view ".budget-pending-state" `shouldReturn` "Adding…"
    held gate >>= traverse_ (\h -> answer gate h (Right ()))
    quiet
    decemberNow wiki >>= (`shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 4.00 |  |  |")
    -- The link was not followed once the expense was written.
    sheetShown view `shouldReturn` True
    -- Followed again, it leaves.
    click view ".wiki-brand"
    quiet
    sheetShown view `shouldReturn` False

  it "closes the question, staying, when the refused expense is discarded under it" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` True
    click view ".budget-refused button:not(.retry)"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` True
    isJust <$> find view ".budget-pending" `shouldReturn` False

  it "lists the space's pages again when an expense's answer was lost, and shows a page someone else made under the sheet" $ withSheet $ \view _ wiki gate quiet -> do
    monthsListed view `shouldReturn` ["December 2026"]
    addExpense view "4"
    quiet
    -- Someone else makes November's page.
    _ <- runMemDOM . runMemWiki wiki $ do
      team <- orPanic <$> getSpace (slugs ["team"])
      sheet <- orPanic <$> getPage team.id (slugs ["household"])
      orPanic <$> createPage team.id (Just sheet.id) "2026-11" "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
    held gate >>= traverse_ (\h -> answer gate h (Left (Unreachable "the network")))
    quiet
    monthsListed view `shouldReturn` ["December 2026", "November 2026"]
    isJust <$> find view ".budget-unconfirmed" `shouldReturn` True

  it "keeps the sheet and its expenses as they were when the pages cannot be listed again" $ withSheetOffline $ \view _ _ gate quiet offline -> do
    addExpense view "3"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    addExpense view "4"
    quiet
    pendingTexts view >>= (`shouldBe` 2) . length
    -- The connection goes down as the save's answer is lost: the list
    -- asked then fails.
    writeIORef offline True
    held gate >>= traverse_ (\h -> answer gate h (Left (Unreachable "the network")))
    quiet
    sheetShown view `shouldReturn` True
    isJust <$> find view ".budget-refused:not(.budget-unconfirmed)" `shouldReturn` True
    isJust <$> find view ".budget-unconfirmed" `shouldReturn` True
    pendingTexts view >>= (`shouldBe` 2) . length
    monthsListed view `shouldReturn` ["December 2026"]
    -- Nothing but the list was read again: no reload failed.
    isJust <$> find view ".stale-reload" `shouldReturn` False

  it "keeps the sheet and the expenses being added when a reload for another reason fails" $ withSheetOffline $ \view _ wiki gate quiet offline -> do
    addExpense view "4"
    quiet
    addExpense view "5"
    quiet
    pendingTexts view >>= (`shouldBe` 2) . length
    -- The sheet's task ticked and saved (the save is not held, nor cut):
    -- the shell reloads, and every read of the reload fails.
    click view "input[data-task=\"0\"]"
    quiet
    writeIORef offline True
    click view ".page-ticks-save"
    quiet
    isJust <$> find view ".page-ticks-save" `shouldReturn` False
    sheetShown view `shouldReturn` True
    isJust <$> find view ".stale-reload" `shouldReturn` True
    pendingTexts view >>= (`shouldBe` 2) . length
    -- Back online, both expenses are written.
    writeIORef offline False
    held gate >>= traverse_ (\h -> answer gate h (Right ()))
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Right ()))
    quiet
    december' <- decemberNow wiki
    december' `shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 4.00 |  |  |"
    december' `shouldSatisfy` T.isInfixOf "| 2026-12-02 | home | 5.00 |  |  |"

  it "names everything leaving would lose in one question: ticks and an expense not added" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    click view "input[data-task=\"0\"]"
    quiet
    click view ".wiki-brand"
    quiet
    textOf view ".leave-confirm p" `shouldReturn` "This page has ticked tasks that are not saved and a change to its expenses that was not saved. Leave the page and lose them?"
    click view ".leave-confirm button.danger"
    quiet
    sheetShown view `shouldReturn` False

  it "names an expense still being added beside ticks, and does not wait for it silently" $ withSheet $ \view _ _ _ quiet -> do
    addExpense view "4"
    quiet
    click view "input[data-task=\"0\"]"
    quiet
    click view ".wiki-brand"
    quiet
    textOf view ".leave-confirm p" `shouldReturn` "This page has ticked tasks that are not saved and a change to its expenses still being saved, which leaving now does not wait for. Leave the page and lose them?"
    click view ".leave-confirm button:not(.danger)"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` True

  it "closes the question about a refused expense when the reader goes back to the sheet's address" $ withSheet $ \view router _ gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` True
    Router.redirect router (Page (slugs ["team"]) (slugs ["household"]))
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    isJust <$> find view ".budget-refused" `shouldReturn` True

  it "stays, closing the wait, when the expenses waited for are dropped for another reader" $ withSheet $ \view _ wiki _ quiet -> do
    -- The editor administers the wiki, and so sees the sheet too.
    _ <- runMemDOM . runMemWiki wiki $ setAdministrator (UserId "user-editor") True
    addExpense view "4"
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-waiting" `shouldReturn` True
    -- Another of the demo's users: the sheet forgets the expense.
    click view ".user-switcher-toggle"
    quiet
    click view ".user-option[data-login=editor]"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` True
    isJust <$> find view ".budget-pending" `shouldReturn` False

  it "keeps the addresses of the page kept on the screen when its fetch fails" $ withSheetHolding $ \view _ _ h quiet -> do
    addExpense view "4"
    quiet
    -- The ticks saved: the shell reloads, and the page is fetched again,
    -- under a new owner of its addresses.
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    lastOwner <- readIORef h.owners
    releasedBefore <- length <$> readIORef h.released
    -- Again with the connection down: the fetch fails, and the page stays
    -- with the expense being added.
    writeIORef h.offline True
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    isJust <$> find view ".stale-reload" `shouldReturn` True
    sheetShown view `shouldReturn` True
    releasedNow <- drop releasedBefore <$> readIORef h.released
    -- Only the failed fetch's owner is let go, none from before it.
    releasedNow `shouldSatisfy` (not . null)
    releasedNow `shouldSatisfy` all (\(UrlOwner o) -> o > lastOwner)

  it "lists the pages again only once the load of the space out has answered" $ withSheetHolding $ \view _ _ h quiet -> do
    addExpense view "4"
    quiet
    writeIORef h.holdLists True
    -- A reload, the ticks saved: its load of the space is held at its
    -- list of the pages.
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    sort . map (\x -> x.asked) <$> held h.gate `shouldReturn` ["list", "save 2026-12"]
    -- The save's answer is lost: the pages are to be listed again, but
    -- not while the load is out.
    held h.gate >>= traverse_ (\x -> when (x.asked == "save 2026-12") (answer h.gate x (Left (Unreachable "the network"))))
    quiet
    map (\x -> x.asked) <$> held h.gate `shouldReturn` ["list"]
    -- The load answers: then the list is asked, once.
    held h.gate >>= traverse_ (\x -> answer h.gate x (Right ()))
    quiet
    map (\x -> x.asked) <$> held h.gate `shouldReturn` ["list"]
    held h.gate >>= traverse_ (\x -> answer h.gate x (Right ()))
    quiet
    held h.gate >>= (`shouldBe` []) . map (\x -> x.asked)
    sheetShown view `shouldReturn` True

  it "names an expense refused beside one still being added, rather than wait for the second alone" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "3"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    addExpense view "4"
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-waiting" `shouldReturn` False
    textOf view ".leave-confirm p" `shouldReturn` "This page has a change to its expenses that was not saved and a change to its expenses still being saved, which leaving now does not wait for. Leave the page and lose them?"

  it "closes the question when one of two refused expenses is discarded" $ withSheet $ \view _ _ gate quiet -> do
    for_ ["3", "4"] $ \amount -> do
      addExpense view amount
      quiet
      held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
      quiet
    length <$> findAll view ".budget-refused" `shouldReturn` 2
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` True
    click view ".budget-refused button:not(.retry)"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    length <$> findAll view ".budget-refused" `shouldReturn` 1
    sheetShown view `shouldReturn` True

  -- The shell's harness has no encrypted space, which a sign-out seals:
  -- the rule 'Wiki.App.Shell.sealScreen' asks ('loses') is checked here
  -- as the shell computes it.
  it "counts expenses waiting their turn as lost when the content is sealed, and the one request out alone as not" $ do
    let losesWith w = Shell.losesAny (Shell.unsavedOf False False [w])
    losesWith WritesState {out = 1, waiting = 2, refused = 0} `shouldBe` True
    losesWith WritesState {out = 0, waiting = 1, refused = 0} `shouldBe` True
    losesWith WritesState {out = 0, waiting = 0, refused = 1} `shouldBe` True
    losesWith WritesState {out = 1, waiting = 0, refused = 0} `shouldBe` False
    Shell.waitsOnly (Shell.unsavedOf False False [WritesState {out = 1, waiting = 2, refused = 0}]) `shouldBe` True
    Shell.waitsOnly (Shell.unsavedOf False False [WritesState {out = 1, waiting = 0, refused = 1}]) `shouldBe` False

  it "stays, closing the wait, when the sheet goes from the screen with its expense unsaved" $ withSheet $ \view _ wiki _ quiet -> do
    addExpense view "4"
    quiet
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-waiting" `shouldReturn` True
    -- Someone makes the sheet a document; the ticks saved read it again.
    _ <- runMemDOM . runMemWiki wiki $ do
      team <- orPanic <$> getSpace (slugs ["team"])
      sheet <- orPanic <$> getPage team.id (slugs ["household"])
      orPanic <$> setPageKind sheet.id Document
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    sheetShown view `shouldReturn` False
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    -- The link was not followed: the page is still the household's.
    textOf view ".page-text" >>= (`shouldSatisfy` T.isInfixOf "Our household's expenses.")

  it "takes a list's answer after a load of the space that failed and kept the content" $ withSheetHolding $ \view _ wiki h quiet -> do
    addExpense view "4"
    quiet
    writeIORef h.holdLists True
    -- The save's answer is lost: the pages are listed again, held.
    held h.gate >>= traverse_ (\x -> answer h.gate x (Left (Unreachable "the network")))
    quiet
    map (\x -> x.asked) <$> held h.gate `shouldReturn` ["list"]
    -- A reload, the ticks saved, while the list is out: its load of the
    -- space fails, and the content stays.
    writeIORef h.offline True
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    isJust <$> find view ".stale-reload" `shouldReturn` True
    -- Back online, someone makes November; the list answers with it.
    writeIORef h.offline False
    _ <- runMemDOM . runMemWiki wiki $ do
      team <- orPanic <$> getSpace (slugs ["team"])
      sheet <- orPanic <$> getPage team.id (slugs ["household"])
      orPanic <$> createPage team.id (Just sheet.id) "2026-11" "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
    held h.gate >>= traverse_ (\x -> answer h.gate x (Right ()))
    quiet
    monthsListed view `shouldReturn` ["December 2026", "November 2026"]

  it "lists the pages once more when a load of the space started while a list was out" $ withSheetHolding $ \view _ wiki h quiet -> do
    addExpense view "4"
    quiet
    writeIORef h.holdLists True
    -- The save's answer is lost: the pages are listed again, held.
    held h.gate >>= traverse_ (\x -> answer h.gate x (Left (Unreachable "the network")))
    quiet
    firstList <- held h.gate
    map (\x -> x.asked) firstList `shouldBe` ["list"]
    -- A reload, the ticks saved, while the list is out: its load of the
    -- space is held at its own list of the pages.
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    loads <- filter (\x -> x.number `notElem` map (\y -> y.number) firstList) <$> held h.gate
    map (\x -> x.asked) loads `shouldBe` ["list"]
    -- The load is read first, before November is made, and answers first.
    traverse_ (\x -> answer h.gate x (Right ())) loads
    quiet
    monthsListed view `shouldReturn` ["December 2026"]
    -- Someone makes November; the first list is read after it, and
    -- answers last. Its answer is older than the load's by its ask, so it
    -- is not taken; and neither answer says which the server read first.
    _ <- runMemDOM . runMemWiki wiki $ do
      team <- orPanic <$> getSpace (slugs ["team"])
      sheet <- orPanic <$> getPage team.id (slugs ["household"])
      orPanic <$> createPage team.id (Just sheet.id) "2026-11" "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
    traverse_ (\x -> answer h.gate x (Right ())) firstList
    quiet
    -- One more list, asked once both have answered, is what is shown.
    map (\x -> x.asked) <$> held h.gate `shouldReturn` ["list"]
    held h.gate >>= traverse_ (\x -> answer h.gate x (Right ()))
    quiet
    held h.gate >>= (`shouldBe` []) . map (\x -> x.asked)
    monthsListed view `shouldReturn` ["December 2026", "November 2026"]

  -- The other order: the list answers first, the load last. A server
  -- that read the load first would make the load's answer the older one,
  -- so one more list follows here too.
  it "lists the pages once more when the list out answers before the load started after it" $ withSheetHolding $ \view _ wiki h quiet -> do
    addExpense view "4"
    quiet
    writeIORef h.holdLists True
    held h.gate >>= traverse_ (\x -> answer h.gate x (Left (Unreachable "the network")))
    quiet
    firstList <- held h.gate
    map (\x -> x.asked) firstList `shouldBe` ["list"]
    click view "input[data-task=\"0\"]"
    quiet
    click view ".page-ticks-save"
    quiet
    loads <- filter (\x -> x.number `notElem` map (\y -> y.number) firstList) <$> held h.gate
    map (\x -> x.asked) loads `shouldBe` ["list"]
    traverse_ (\x -> answer h.gate x (Right ())) firstList
    quiet
    _ <- runMemDOM . runMemWiki wiki $ do
      team <- orPanic <$> getSpace (slugs ["team"])
      sheet <- orPanic <$> getPage team.id (slugs ["household"])
      orPanic <$> createPage team.id (Just sheet.id) "2026-11" "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
    traverse_ (\x -> answer h.gate x (Right ())) loads
    quiet
    map (\x -> x.asked) <$> held h.gate `shouldReturn` ["list"]
    held h.gate >>= traverse_ (\x -> answer h.gate x (Right ()))
    quiet
    held h.gate >>= (`shouldBe` []) . map (\x -> x.asked)
    monthsListed view `shouldReturn` ["December 2026", "November 2026"]

  it "does not show a list of the pages asked for the reader before, after the reader changed" $ withSheetHolding $ \view _ wiki h quiet -> do
    -- The editor administers the wiki, and so sees the sheet too.
    _ <- runMemDOM . runMemWiki wiki $ setAdministrator (UserId "user-editor") True
    addExpense view "4"
    quiet
    writeIORef h.holdLists True
    -- The save's answer is lost: the pages are listed again, held.
    held h.gate >>= traverse_ (\x -> answer h.gate x (Left (Unreachable "the network")))
    quiet
    firstList <- held h.gate
    map (\x -> x.asked) firstList `shouldBe` ["list"]
    -- Another of the demo's users: the space is loaded again for them,
    -- its list of the pages held.
    click view ".user-switcher-toggle"
    quiet
    click view ".user-option[data-login=editor]"
    quiet
    sheetShown view `shouldReturn` True
    loads <- filter (\x -> x.number `notElem` map (\y -> y.number) firstList) <$> held h.gate
    map (\x -> x.asked) loads `shouldBe` ["list"]
    -- November is made, and the list asked before the change answers
    -- with it, first: it is not shown to the new reader.
    _ <- runMemDOM . runMemWiki wiki $ do
      team <- orPanic <$> getSpace (slugs ["team"])
      sheet <- orPanic <$> getPage team.id (slugs ["household"])
      orPanic <$> createPage team.id (Just sheet.id) "2026-11" "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n"
    traverse_ (\x -> answer h.gate x (Right ())) firstList
    quiet
    monthsListed view `shouldReturn` ["December 2026"]
    -- The new reader's load, and the list after it, answer.
    let drain = held h.gate >>= \hs -> unless (null hs) (traverse_ (\x -> answer h.gate x (Right ())) hs >> quiet >> drain)
    drain
    monthsListed view `shouldReturn` ["December 2026", "November 2026"]

  it "follows a link at once once the refused expense is discarded" $ withSheet $ \view _ _ gate quiet -> do
    addExpense view "4"
    quiet
    held gate >>= traverse_ (\h -> answer gate h (Left Forbidden))
    quiet
    click view ".budget-refused button:not(.retry)"
    quiet
    isJust <$> find view ".budget-pending" `shouldReturn` False
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` False

  it "follows a link at once when no expense is being written" $ withSheet $ \view _ _ _ quiet -> do
    click view ".wiki-brand"
    quiet
    isJust <$> find view ".leave-confirm" `shouldReturn` False
    sheetShown view `shouldReturn` False
