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
-- An expense whose save's answer was lost asks the same.
-- The page view's own rule, that
-- only the surface mounted now counts, and the machine's, that the state
-- is told at each change, are tested with them ("Test.BudgetDom",
-- "Test.BudgetMachine").
module Test.BudgetLeaveDom (spec) where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Primitive (PrimMonad)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.UUID (MonadUUID (..))
import Data.IORef (IORef)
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
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), WikiError (..))
import Wiki.App.Backend.Admin (MonadAdmin)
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
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (budgetKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

-- | 'Holder' is the demo's backend with the saves of a page and the
-- creates held in the gate, by what they write, until the test lets each
-- run ('Right') or refuses it ('Left'), when there is a gate.
newtype Holder m a = Holder (ReaderT (Maybe (Gate Text (Either WikiError ()))) m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadUnliftIO, PrimMonad)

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

instance (MonadWiki m, MonadIO m) => MonadLoad (Holder m) where
  atOnce = fmap Just
  attempt = fmap Right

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

-- | Wait, when there is a gate, until the test lets this write go.
heldBy :: (MonadIO m) => Text -> Holder m (Either WikiError ())
heldBy what = Holder ask >>= maybe (pure (Right ())) (\gate -> liftIO (hold gate what))

-- | The sheet's text: settlement off, the default categories.
sheetText :: Text
sheetText = "Our household's expenses.\n"

-- | December's page, with one expense.
december :: Text
december = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2026-12-01 | home | 2100.00 |  | Rent |\n"

-- | The shell over the demo's wiki, the administrator signed in, with a
-- sheet "Household" in the team space holding December's page, at the
-- sheet's page; the body gets the view, the router, the wiki, the gate and a way to
-- settle while the gate holds what it holds.
withSheet :: (View Shell.Query (Shell.Input (Holder (MemWiki MemDOM))) Void -> Router Route -> IORef MemState -> Gate Text (Either WikiError ()) -> IO () -> IO a) -> IO a
withSheet body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  gate <- newGate
  let run :: Holder (MemWiki MemDOM) a -> MemDOM a
      run (Holder p) = runMemWiki wiki (runReaderT p (Just gate))
  _ <- runMemDOM . runMemWiki wiki $ do
    team <- orPanic <$> getSpace (slugs ["team"])
    sheet <- orPanic <$> createPageOf budgetKind team.id Nothing "Household" sheetText
    orPanic <$> createPage team.id (Just sheet.id) "2026-12" december
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  Router.redirect router (Page (slugs ["team"]) (slugs ["household"]))
  let quiet view = settleHolding view (holds gate)
  result <- withView run (component @Void) (input router) $ \view -> do
    quiet view
    body view router wiki gate (quiet view)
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

-- | Whether the sheet is shown.
sheetShown :: View q i o -> IO Bool
sheetShown view = isJust <$> find view ".budget-sheet"

spec :: Spec
spec = describe "a route followed away from a budget's sheet while an expense is written" $ do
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
          textOf view ".leave-confirm p" `shouldReturn` "This page has an expense that was not added. Leave the page and lose it?"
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
    textOf view ".leave-confirm p" `shouldReturn` "This page has an expense that was not added. Leave the page and lose it?"
    sheetShown view `shouldReturn` True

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
