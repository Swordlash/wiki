-- | The calendar's options in the settings' "Plugins"
-- ("Wiki.App.Plugin.Calendar.Settings"), on the in-memory DOM over the
-- in-memory backend: what the host lets it make in the reader's personal
-- space ("Wiki.App.Plugin.Host"'s 'ownPersonal'), "Add calendar" while the
-- space is off and while it is on, and the section that shows it.
module Test.CalendarSettingsDom (spec) where

import Data.Aeson (Value, object, (.=))
import Data.IORef (IORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec
import Wiki.Api.Plugins (PluginId (..))
import Wiki.App (component, input)
import Wiki.App.Backend (MonadWiki (..), Session, session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin (Link, OptionsChange (..), OptionsInput (..), OptionsOutput (..), OwnPage (..), OwnPages (..), Personal (..), Plugin (..), Unreached (..), linkAddress)
import Wiki.App.Plugin.Calendar (calendar)
import Wiki.App.Plugin.Calendar.Options (Subscription (..), maxSubscriptions, subscriptions, tooMany)
import Wiki.App.Plugin.Calendar.Settings qualified as Settings
import Wiki.App.Plugin.Host (capabilities, ownPages, ownPersonal)
import Wiki.App.Route (Route (..), SettingsSection (..), route)
import Wiki.App.Shell qualified as Shell
import Wiki.App.View.Common (Context, ownSpace)
import Wiki.Core.Id (PageId (..), UserId (..))
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (calendarKind)
import Wiki.Core.Space (Space (..), rootPage)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

run :: IORef MemState -> MemWiki MemDOM a -> MemDOM a
run = runMemWiki

-- | The demo's wiki as the administrator, with their personal space
-- enabled or not.
data Rig = Rig
  { wiki :: IORef MemState
  , router :: Router Route
  , admin :: Session
  , spaces :: [Space]
  }

withRig :: Bool -> (Rig -> IO a) -> IO a
withRig enabled body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  router <- runMemDOM (run wiki (Router.newRouter "/" Unknown route))
  (admin, spaces) <- runMemDOM . run wiki $ do
    when enabled (void (orPanic <$> setPersonalSpace True))
    (,) <$> session <*> listSpaces
  outcome <- body Rig {wiki, router, admin, spaces}
  Router.stop router
  pure outcome

contextOf :: Rig -> Context
contextOf r = viewContextAs r.router r.admin r.spaces 0

-- | The options' input for the administrator, with these options.
inputOf :: Rig -> Maybe Value -> OptionsInput (MemWiki MemDOM)
inputOf r options =
  OptionsInput
    { user = Just (UserId "user-admin")
    , options
    , refused = Nothing
    , adopted = False
    , can = capabilities ctx (calendar @(MemWiki MemDOM)).manifest
    , reader = 0
    , writingOptions = False
    , settingsRead = True
    , pageSettled = True
    , own = Just (ownPages ctx (Just calendarKind))
    , personal = ownPersonal ctx (Just calendarKind)
    }
  where
    ctx = contextOf r

-- | The calendars in the wiki: every page of the calendar's kind.
calendarsIn :: Rig -> IO [P.Page]
calendarsIn r = filter (\p -> p.kind == calendarKind) . Map.elems . (\st -> st.pages) <$> readIORef r.wiki

-- | The edits the surface told, each applied to these options.
told :: View q i OptionsOutput -> Maybe Value -> IO [Either Text (Maybe Value)]
told view held' = (\os -> [edit held' | EditOptions (ChangeOptions edit) <- os]) <$> outputs view

-- | The reader's personal space.
ownSpaceOf :: Rig -> IO Space
ownSpaceOf r = maybe (panic "no personal space") pure (ownSpace (contextOf r))

spec :: Spec
spec = describe "the calendar's options" $ do
  describe "the host's capability in the reader's personal space" $ do
    it "makes a page of the calendar's kind at the top of the reader's own personal space, and nowhere else" $ withRig True $ \r -> do
      own <- ownSpaceOf r
      earlier <- calendarsIn r
      personal <- either (const (panic "no capability")) pure (ownPersonal (contextOf r) (Just calendarKind) :: Either Link (Personal (MemWiki MemDOM)))
      made <- runMemDOM (run r.wiki (personal.make "Calendar" "The first text."))
      (pid, sid) <- either (panic . show) pure made
      sid `shouldBe` own.id
      madePage <- maybe (panic "not made") pure . Map.lookup pid . (\st -> st.pages) =<< readIORef r.wiki
      (madePage.space, madePage.parent, madePage.kind, madePage.title) `shouldBe` (own.id, rootPage own, calendarKind, "Calendar")
      later <- calendarsIn r
      map (\p -> (p.space, p.parent, p.body)) (filter (`notElem` earlier) later) `shouldBe` [(own.id, rootPage own, "The first text.")]
      listed <- runMemDOM (run r.wiki personal.pages)
      map (\o -> o.page.id) <$> listed `shouldBe` Right [pid]
    it "gives no capability while the personal space is not enabled, only the link to Profile" $ withRig False $ \r ->
      case ownPersonal (contextOf r) (Just calendarKind) :: Either Link (Personal (MemWiki MemDOM)) of
        Left enable -> linkAddress enable `shouldBe` "/settings/profile/"
        Right _ -> expectationFailure "a capability without a personal space"

  describe "Add calendar" $ do
    it "is described as disabled while the personal space is off, keeps its place in the Tab order, and does nothing" $ withRig False $ \r ->
      withView (run r.wiki) Settings.component (inputOf r Nothing) $ \view -> do
        settle view
        button <- element view ".calendar-add"
        N.attribute "aria-disabled" button `shouldReturn` Just "true"
        N.attribute "aria-describedby" button `shouldReturn` Just "calendar-add-why"
        N.attribute "title" button `shouldReturn` Just "Enable your personal space in Profile to unlock this."
        N.attribute "disabled" button `shouldReturn` Nothing
        textOf view "#calendar-add-why" `shouldReturn` "Enable your personal space in Profile to unlock this."
        (find view "#calendar-add-why a" >>= traverse (N.attribute "href")) `shouldReturn` Just (Just "/settings/profile/")
        click view ".calendar-add"
        press view ".calendar-add" "Enter"
        settle view
        length <$> outputs view `shouldReturn` 0
        calendarsIn r >>= (`shouldBe` []) . map (\p -> p.id)

    it "subscribes to a calendar in the personal space not subscribed to, and makes none" $ withRig True $ \r -> do
      own <- ownSpaceOf r
      existing <- runMemDOM (run r.wiki (orPanic <$> createPageOf calendarKind own.id Nothing "Mine" ""))
      withView (run r.wiki) Settings.component (inputOf r Nothing) $ \view -> do
        settle view
        click view ".calendar-add"
        settle view
        map (fmap subscriptions) <$> told view Nothing `shouldReturn` [Right [Subscription {page = existing.id, space = own.id}]]
      map (\p -> p.id) <$> calendarsIn r `shouldReturn` [existing.id]

    it "subscribes to a calendar anywhere in the personal space, under another page too, and not to a template" $ withRig True $ \r -> do
      own <- ownSpaceOf r
      (nested, template) <- runMemDOM . run r.wiki $ do
        notes <- orPanic <$> createPage own.id Nothing "Notes" ""
        nested <- orPanic <$> createPageOf calendarKind own.id (Just notes.id) "Deep" ""
        template <- orPanic <$> createPageOf calendarKind own.id Nothing "A template" ""
        _ <- orPanic <$> setPageTemplate template.id True
        pure (nested, template)
      withView (run r.wiki) Settings.component (inputOf r Nothing) $ \view -> do
        settle view
        click view ".calendar-add"
        settle view
        map (fmap subscriptions) <$> told view Nothing `shouldReturn` [Right [Subscription {page = nested.id, space = own.id}]]
      Set.fromList . map (\p -> p.id) <$> calendarsIn r `shouldReturn` Set.fromList [nested.id, template.id]

    it "makes a calendar in the personal space when it has none, subscribes to it, and lists it once the options say so" $ withRig True $ \r -> do
      own <- ownSpaceOf r
      withView (run r.wiki) Settings.component (inputOf r Nothing) $ \view -> do
        settle view
        click view ".calendar-add"
        settle view
        made <- calendarsIn r
        map (\p -> (p.space, p.title)) made `shouldBe` [(own.id, "Calendar")]
        edits <- told view Nothing
        map (fmap subscriptions) edits `shouldBe` [Right [Subscription {page = (fromMaybe (panic "none") (head made)).id, space = own.id}]]
        -- The shell holds the options the edit gives: the calendar's row.
        for_ (head edits) $ either (panic . show) (\o -> setInput view (inputOf r o))
        settle view
        textOf view ".calendar-subscribed a" `shouldReturn` "Calendar"

    it "makes no second calendar on a second press after a failure between the making and the subscribing" $ withRig True $ \r -> do
      let given = inputOf r Nothing
          -- The making's answer lost: the calendar is made, the press fails.
          lost = (\p -> p {make = \t b -> p.make t b >> pure (Left "The network is down.")}) <$> given.personal
      withView (run r.wiki) Settings.component given {personal = lost} $ \view -> do
        settle view
        click view ".calendar-add"
        settle view
        textOf view ".calendar-options-problem" `shouldReturn` "The network is down."
        length <$> outputs view `shouldReturn` 0
        click view ".calendar-add"
        settle view
        made <- calendarsIn r
        length made `shouldBe` 1
        map (fmap subscriptions) <$> told view Nothing `shouldReturn` [Right [Subscription {page = (fromMaybe (panic "none") (head made)).id, space = (fromMaybe (panic "none") (head made)).space}]]

    it "takes no second press while one is under way" $ withRig True $ \r -> do
      gate <- newGate
      let given = inputOf r Nothing
          waiting = (\p -> Personal {pages = liftIO (hold gate ()) >> p.pages, make = p.make}) <$> given.personal
      withView (run r.wiki) Settings.component given {personal = waiting} $ \view -> do
        settle view
        click view ".calendar-add"
        settleHolding view (holds gate)
        (element view ".calendar-add" >>= N.attribute "aria-busy") `shouldReturn` Just "true"
        click view ".calendar-add"
        settleHolding view (holds gate)
        length <$> held gate `shouldReturn` 1
        held gate >>= traverse_ (\h -> answer gate h ())
        settle view
        length <$> calendarsIn r `shouldReturn` 1
        length <$> outputs view `shouldReturn` 1

  describe "the rows and the refusals" $ do
    it "says the host's refusal of the last edit" $ withRig True $ \r ->
      withView (run r.wiki) Settings.component (inputOf r Nothing) {refused = Just "Your options could not be saved."} $ \view -> do
        settle view
        textOf view ".calendar-options-problem" `shouldReturn` "Your options could not be saved."

    it "gives every subscribed row what it can say and Unsubscribe, a calendar that could not be read and a locked one too, with Try again" $ withRig True $ \r -> do
      let given = inputOf r (Just (object ["subscriptions" .= [object ["page" .= p, "space" .= ("s" :: Text)] | p <- ["unread" :: Text, "locked"]]]))
          own0 = fromMaybe (panic "no reads") given.own
          answered = own0 {list = \wanted -> pure (Map.fromList [(p, Left (if p == PageId "unread" then Unlisted "The network is down." else KeyNeeded "locked")) | (p, _) <- wanted])}
      withView (run r.wiki) Settings.component given {own = Just answered} $ \view -> do
        settle view
        textOf view ".calendar-options-unread" `shouldReturn` "A calendar that could not be read."
        length <$> findAll view ".calendar-subscribed .calendar-unsubscribe" `shouldReturn` 2
        isJust <$> find view ".calendar-subscribed .start-brief-locked" `shouldReturn` True
        isJust <$> find view ".calendar-options .retry" `shouldReturn` True

    it "makes nothing with the subscriptions at their most, and says so" $ withRig True $ \r -> do
      let fifty = Just (object ["subscriptions" .= [object ["page" .= ("p" <> show i :: Text), "space" .= ("s" :: Text)] | i <- [1 .. maxSubscriptions]]])
      withView (run r.wiki) Settings.component (inputOf r fifty) $ \view -> do
        settle view
        click view ".calendar-add"
        settle view
        textOf view ".calendar-options-problem" `shouldReturn` tooMany
        length <$> outputs view `shouldReturn` 0
      calendarsIn r >>= (`shouldBe` []) . map (\x -> x.id)

  describe "the settings' section Plugins" $ do
    it "shows no calendar's options while the calendar is off for the wiki" $ do
      wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin"), pluginsOff = Set.fromList [PluginId "calendar"]})
      router <- runMemDOM (run wiki (Router.newRouter "/" Unknown route))
      Router.redirect router (UserSettings PluginsSection)
      withView (run wiki) (component @Void) (input router) {Shell.sectionsAtOnce = True} $ \view -> do
        settle view
        length <$> findAll view ".settings-plugin-options[data-plugin=calendar]" `shouldReturn` 0
      Router.stop router
    it "shows the calendar's options after the list of plugins" $
      withRig False $ \r -> do
        Router.redirect r.router (UserSettings PluginsSection)
        withView (run r.wiki) (component @Void) (input r.router) {Shell.sectionsAtOnce = True} $ \view -> do
          settle view
          textOf view ".settings-plugin-options[data-plugin=calendar] .calendar-options h3" `shouldReturn` "Calendar"
          textOf view ".settings-plugin-options[data-plugin=calendar] .calendar-options-none" `shouldReturn` "You are subscribed to no calendar. “Today” on the start page shows the entries of the calendars you subscribe to."
          length <$> findAll view ".settings-plugin-options[data-plugin=assistant]" `shouldReturn` 0
