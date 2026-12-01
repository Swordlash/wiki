-- | The calendar ("Wiki.App.Plugin.Calendar"), a kind of page a plugin
-- brings, in the real views on the in-memory DOM ("Test.Harness.MemDom"),
-- over the demo's wiki: "New page" ("Wiki.App.View.NewPage") offers the
-- kind while the plugin is on and not while it is off, and the page view
-- ("Wiki.App.View.Page") shows a calendar's month and days after its text
-- while the plugin is on, and the calendar as a document while it is off.
-- Which days are listed, and in which order, is the plugin's pure
-- function's ("Test.Plugins").
--
-- The month itself is FullCalendar's, in a browser only
-- ("Test.Browser.Contents"): natively its element stays empty, and a test
-- dispatches the events the month's island sends it.
module Test.CalendarDom (spec) where

import Data.Aeson (object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.Subscription qualified as HS
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec hiding (pending)
import Wiki.Api.Plugins (PluginChoice (..), PluginId (..), PluginState (..), Plugins (..), noPlugins)
import Wiki.App.Backend (MonadWiki (..), Session (..), WikiError (..), anonymousIn, session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki, switchUser)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin.Calendar.Options (tooMany)
import Wiki.App.Route (Route (..), route)
import Wiki.App.Route qualified as R
import Wiki.App.View.Common (Context (..), ViewOutput (..), pageRouteOf)
import Wiki.App.View.NewPage qualified as NewPage
import Wiki.App.View.Page qualified as Page
import Wiki.Core.Access (Access (..))
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Page (PageSummary)
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (PageKind (..), calendarKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.User (Standing (..))

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

-- | Let every wait held go, until none is held.
drain :: HeldWaits -> IO ()
drain waits = pending waits >>= \ws -> unless (null ws) (traverse_ release ws >> drain waits)

-- | The team's space of the demo, with a calendar "Days" under its home
-- page holding two days, a page whose title is no date and a template
-- titled with a date, and an empty calendar "Plans" in its projects.
data Wiki = Wiki
  { wiki :: IORef MemState
  , router :: Router Route
  , went :: IORef [Route]
  -- ^ Where the router went, in order.
  , spaces :: [Space]
  , team :: Space
  , projects :: Space
  , days :: P.Page
  , admin :: Session
  }

run :: IORef MemState -> MemWiki MemDOM a -> MemDOM a
run = runMemWiki

withWiki :: (Wiki -> IO a) -> IO a
withWiki body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  router <- runMemDOM (run wiki (Router.newRouter "/" Unknown route))
  went <- newIORef []
  _ <- HS.subscribe (Router.changes router) (\r -> modifyIORef' went (<> [r]))
  (admin, spaces, team, projects, days) <- runMemDOM . run wiki $ do
    admin <- session
    spaces <- listSpaces
    team <- orPanic <$> getSpace (slugs ["team"])
    projects <- orPanic <$> getSpace (slugs ["team", "projects"])
    days <- orPanic <$> createPageOf calendarKind team.id Nothing "Days" "What the team does, day by day."
    for_ ["2026-11-25", "2026-11-27", "Notes"] $ \t -> orPanic <$> createPage team.id (Just days.id) t ("About " <> t <> ".")
    template <- orPanic <$> createPage team.id (Just days.id) "2026-11-26" "A template."
    _ <- orPanic <$> setPageTemplate template.id True
    _ <- orPanic <$> createPageOf calendarKind projects.id Nothing "Plans" ""
    pure (admin, spaces, team, projects, days)
  outcome <- body Wiki {wiki, router, went, spaces, team, projects, days, admin}
  Router.stop router
  pure outcome

-- | The pages of a space, as the shell gives them to its views.
pagesOf :: Wiki -> Space -> IO [PageSummary]
pagesOf w s = orPanic <$> runMemDOM (run w.wiki (listPages s.id))

-- | The plugins as the server keeps them, with the calendar off for the
-- reader alone, or for the whole wiki.
offForMe, offForWiki' :: Plugins
offForMe = noPlugins {mine = Map.fromList [(PluginId "calendar", PluginChoice {state = PluginOff, options = Nothing})]}
offForWiki' = noPlugins {offForWiki = Set.fromList [PluginId "calendar"]}

-- | The page view's input for a page of a space, for this reader, with
-- the plugins as given.
pageInput :: Wiki -> Session -> Plugins -> Space -> [PageSummary] -> [Text] -> Page.Input
pageInput w who known s ps path =
  Page.Input {context = (viewContextAs w.router who w.spaces 0) {plugins = known}, space = s, pages = ps, path = slugs path, version = Nothing, feed = Nothing, clock = Nothing}

-- | The texts of the days the view lists, in order.
listedDays :: View q i o -> IO [Text]
listedDays view = findAll view ".calendar-day" >>= traverse (fmap T.strip . textContent)

-- | The element the calendar's month is drawn in.
month :: View q i o -> IO N.NativeNode
month view = find view ".calendar-month" >>= maybe (panic "no element for the month") pure

-- | The kinds "New page" offers, by their labels' first word.
kindsOffered :: View q i o -> IO [Text]
kindsOffered view = findAll view ".new-page-kind-choice" >>= traverse (fmap (T.takeWhile (/= ' ') . T.strip) . textContent)

spec :: Spec
spec = describe "the calendar, a plugin's kind of page" $ do
  describe "New page" $ do
    let newPage w known = NewPage.Input {context = (viewContextAs w.router w.admin w.spaces 0) {plugins = known}, space = w.team, pages = [], parent = Nothing}
    it "offers a calendar while the plugin is on, and not while it is off" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) NewPage.component (newPage w noPlugins) {NewPage.pages = ps} $ \view -> do
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation", "Calendar", "Budget"]
        setInput view (newPage w offForMe) {NewPage.pages = ps}
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation", "Budget"]
        setInput view (newPage w offForWiki') {NewPage.pages = ps}
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation", "Budget"]
        -- Before this session's read of what is on answers, or when it
        -- failed, the context holds the defaults: no plugin's kind yet.
        let unread = newPage w noPlugins
        setInput view unread {NewPage.context = unread.context {pluginsRead = False, settingsRead = False}, NewPage.pages = ps}
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation"]
        -- What is on read, the list of external plugins not (slow, or
        -- failed): the calendar is offered.
        setInput view unread {NewPage.context = unread.context {pluginsRead = False, settingsRead = True}, NewPage.pages = ps}
        settle view
        kindsOffered view `shouldReturn` ["Document", "Presentation", "Calendar", "Budget"]

    it "keeps a calendar chosen when a refresh of the external plugins' list fails, and makes it" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      let form = newPage w noPlugins
      withView (run w.wiki) NewPage.component form {NewPage.pages = ps} $ \view -> do
        settle view
        typeInto view ".new-page-title" "Kept"
        choices <- findAll view ".new-page-kind-choice input"
        maybe (expectationFailure "no third kind offered") clickNode (atMay choices 2)
        settle view
        setInput view form {NewPage.context = form.context {pluginsRead = False}, NewPage.pages = ps}
        settle view
        (traverse checked =<< findAll view ".new-page-kind-choice input") `shouldReturn` [False, False, True, False]
        click view ".new-page-form button[type=submit]"
        settle view
      ((\p -> p.kind) <$>) <$> runMemDOM (run w.wiki (getPage w.team.id (slugs ["kept"]))) `shouldReturn` Right calendarKind

    it "makes a calendar, and a document when the plugin goes off while a calendar is chosen" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) NewPage.component (newPage w noPlugins) {NewPage.pages = ps} $ \view -> do
        settle view
        typeInto view ".new-page-title" "Week"
        choices <- findAll view ".new-page-kind-choice input"
        maybe (expectationFailure "no third kind offered") clickNode (atMay choices 2)
        settle view
        setInput view (newPage w offForMe) {NewPage.pages = ps}
        settle view
        click view ".new-page-form button[type=submit]"
        settle view
      made <- runMemDOM (run w.wiki (getPage w.team.id (slugs ["week"])))
      (\p -> p.kind) <$> made `shouldBe` Right Document
      withView (run w.wiki) NewPage.component (newPage w noPlugins) {NewPage.pages = ps} $ \view -> do
        settle view
        typeInto view ".new-page-title" "Month"
        choices <- findAll view ".new-page-kind-choice input"
        maybe (expectationFailure "no third kind offered") clickNode (atMay choices 2)
        settle view
        click view ".new-page-form button[type=submit]"
        settle view
      again <- runMemDOM (run w.wiki (getPage w.team.id (slugs ["month"])))
      (\p -> p.kind) <$> again `shouldBe` Right calendarKind

    -- Codex's first round on #401: the fetch of a space's template waits,
    -- and the plugin went off meanwhile; the create went on with the
    -- calendar's kind.
    it "makes no page of a kind whose plugin went off while its template was fetched, or off and on again, and makes it with the plugin on" $ withWiki $ \w -> do
      _ <- runMemDOM . run w.wiki $ do
        t <- orPanic <$> createPageOf calendarKind w.team.id Nothing "Calendar template" "A calendar's text."
        orPanic <$> setPageTemplate t.id True
      ps <- pagesOf w w.team
      let create title knowns = withHeldWaits $ \waits -> withView (run w.wiki) NewPage.component (newPage w noPlugins) {NewPage.pages = ps} $ \view -> do
            drain waits
            typeInto view ".new-page-title" title
            kinds <- findAll view ".new-page-kind-choice input"
            maybe (expectationFailure "no third kind offered") clickNode (atMay kinds 2)
            starts <- findAll view ".new-page-choice"
            traverse (fmap T.strip . textContent) starts >>= (`shouldSatisfy` \ts -> map (T.takeWhile (/= ' ')) ts == ["Blank", "Calendar"])
            inputs <- findAll view ".new-page-choice input"
            maybe (expectationFailure "no space template offered") clickNode (atMay inputs 1)
            click view ".new-page-form button[type=submit]"
            -- The template's fetch, held.
            length <$> pending waits `shouldReturn` 1
            for_ knowns $ \known -> setInput view (newPage w known) {NewPage.pages = ps}
            drain waits
          made title = runMemDOM (run w.wiki (getPage w.team.id (slugs [title])))
      create "Off meanwhile" [offForMe]
      ((\p -> p.kind) <$>) <$> made "off-meanwhile" `shouldReturn` Left NotFound
      -- Off, then on again, before the fetch answers: the form was made a
      -- blank document, and the submission it dropped stays dropped.
      create "Off and on" [offForMe, noPlugins]
      ((\p -> p.kind) <$>) <$> made "off-and-on" `shouldReturn` Left NotFound
      -- The same with the plugin still on: the page is made, a calendar,
      -- from the template.
      create "On still" [noPlugins]
      ((\p -> (p.kind, p.body)) <$>) <$> made "on-still" >>= (`shouldSatisfy` \case Right (k, b) -> k == calendarKind && T.isInfixOf "A calendar's text." b; _ -> False)

  describe "the page view" $ do
    it "shows a calendar's text, then its days newest first, and opens a day" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w w.admin noPlugins w.team ps ["days"]) $ \view -> do
        settle view
        textOf view ".page-text" >>= (`shouldSatisfy` T.isInfixOf "What the team does, day by day.")
        -- Not the template titled with a date, nor the page whose title
        -- is no date.
        listedDays view `shouldReturn` ["Friday, 27 November 2026", "Wednesday, 25 November 2026"]
        -- After the text.
        drawn <- html view
        T.breakOn "calendar-days" drawn `shouldSatisfy` (T.isInfixOf "page-text" . fst)
        -- A calendar is not made a presentation.
        isJust <$> find view ".page-kind" `shouldReturn` False
        click view ".calendar-day a"
        settle view
      readIORef w.went `shouldReturn` [R.Page (slugs ["team"]) (slugs ["days", "2026-11-27"])]

    it "shows the month's element empty, and the days in an open list, as the server renders the page" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w w.admin noPlugins w.team ps ["days"]) $ \view -> do
        settle view
        -- The month's element is empty, for the island to fill; the list
        -- is open. The month, once drawn, folds the list in the browser
        -- ("Test.Browser.Contents"), with a call that does nothing here.
        textOf view ".calendar-month" `shouldReturn` ""
        find view ".calendar-all-days" >>= traverse (N.attribute "open") >>= (`shouldBe` Just (Just ""))
        textOf view ".calendar-all-days summary" `shouldReturn` "All days (2)"
        listedDays view `shouldReturn` ["Friday, 27 November 2026", "Wednesday, 25 November 2026"]

    it "says the month could not be shown when its library cannot be loaded, until it is drawn after all" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w w.admin noPlugins w.team ps ["days"]) $ \view -> do
        settle view
        textOf view ".calendar-month-failed" `shouldReturn` ""
        month view >>= N.dispatch "wiki-island-drawn" (object ["detail" .= ("Failed to fetch dynamically imported module" :: Text)])
        settle view
        textOf view ".calendar-month-failed" `shouldReturn` "The month could not be shown."
        find view ".calendar-all-days" >>= traverse (N.attribute "open") >>= (`shouldBe` Just (Just ""))
        -- Asked again (the days changed), the library loaded this time.
        month view >>= N.dispatch "wiki-island-drawn" (object ["detail" .= ("" :: Text)])
        settle view
        textOf view ".calendar-month-failed" `shouldReturn` ""

    it "makes the list of an empty calendar's first day folded once the month is drawn, and open before" $ withWiki $ \w -> do
      let input ps = pageInput w w.admin noPlugins w.projects ps ["plans"]
      ps <- pagesOf w w.projects
      planId <- maybe (panic "no calendar Plans") (pure . (\p -> p.id)) (head (filter (\p -> p.title == "Plans") ps))
      -- Each view takes its first day after its own first render.
      let addDay title = runMemDOM . run w.wiki $ orPanic <$> createPage w.projects.id (Just planId) title "A day."
      -- The month drawn first: the list comes folded.
      withView (run w.wiki) Page.component (input ps) $ \view -> do
        settle view
        isJust <$> find view ".calendar-all-days" `shouldReturn` False
        month view >>= N.dispatch "wiki-island-drawn" (object ["detail" .= ("" :: Text)])
        settle view
        _ <- addDay "2026-11-27"
        ps' <- pagesOf w w.projects
        setInput view (input ps')
        settle view
        find view ".calendar-all-days" >>= traverse (N.attribute "open") >>= (`shouldBe` Just Nothing)
      -- The month not drawn yet: the list comes open.
      withView (run w.wiki) Page.component (input ps) $ \view -> do
        settle view
        _ <- addDay "2026-11-28"
        ps' <- pagesOf w w.projects
        setInput view (input ps')
        settle view
        find view ".calendar-all-days" >>= traverse (N.attribute "open") >>= (`shouldBe` Just (Just ""))

    it "opens the page of a day whose number was clicked in the month, the first of its date, and nothing for a date without one" $ withWiki $ \w -> do
      -- A second page of the 27th, after the first in the space's order.
      _ <- runMemDOM . run w.wiki $ orPanic <$> createPage w.team.id (Just w.days.id) "2026-11-27" "Again."
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w w.admin noPlugins w.team ps ["days"]) $ \view -> do
        settle view
        -- The 26th has only a template, the 20th nothing.
        for_ ["2026-11-26", "2026-11-20", "not a date"] $ \d -> do
          month view >>= N.dispatch "wiki-calendar-day" (object ["detail" .= (d :: Text)])
          settle view
        readIORef w.went `shouldReturn` []
        month view >>= N.dispatch "wiki-calendar-day" (object ["detail" .= ("2026-11-27" :: Text)])
        settle view
      readIORef w.went `shouldReturn` [R.Page (slugs ["team"]) (slugs ["days", "2026-11-27"])]

    it "links each day to its page's address in a calendar under a page under the home page" $ withWiki $ \w -> do
      (year, day) <- runMemDOM . run w.wiki $ do
        year <- orPanic <$> createPage w.team.id Nothing "Year" ""
        nested <- orPanic <$> createPageOf calendarKind w.team.id (Just year.id) "Days" ""
        day <- orPanic <$> createPage w.team.id (Just nested.id) "2026-11-27" ""
        pure (year, day)
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w w.admin noPlugins w.team ps ["year", "days"]) $ \view -> do
        settle view
        listedDays view `shouldReturn` ["Friday, 27 November 2026"]
        click view ".calendar-day a"
        settle view
      -- The address every other part of the wiki gives the day.
      readIORef w.went `shouldReturn` [pageRouteOf w.spaces w.team ps day.id]
      pageRouteOf w.spaces w.team ps day.id `shouldBe` R.Page (slugs ["team"]) ([year.slug] <> slugs ["days", "2026-11-27"])

    it "shows a calendar as a document while the plugin is off, for the reader or for the wiki" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      for_ [offForMe, offForWiki'] $ \known ->
        withView (run w.wiki) Page.component (pageInput w w.admin known w.team ps ["days"]) $ \view -> do
          settle view
          textOf view ".page-text" >>= (`shouldSatisfy` T.isInfixOf "What the team does, day by day.")
          isJust <$> find view ".calendar-days" `shouldReturn` False
          isJust <$> find view ".page-kind" `shouldReturn` False
      -- The checks of absence can fail: a document has the toggle, and the
      -- calendar its list while the plugin is on.
      withView (run w.wiki) Page.component (pageInput w w.admin offForMe w.team ps ["days", "notes"]) $ \view -> do
        settle view
        isJust <$> find view ".page-kind" `shouldReturn` True

    it "shows no days on a version of a calendar" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      let current = pageInput w w.admin noPlugins w.team ps ["days"]
      withView (run w.wiki) Page.component current $ \view -> do
        settle view
        isJust <$> find view ".calendar-days" `shouldReturn` True
        setInput view current {Page.version = Just w.days.updatedAt}
        settle view
        textOf view ".page-text" >>= (`shouldSatisfy` T.isInfixOf "What the team does, day by day.")
        isJust <$> find view ".version-note" `shouldReturn` True
        isJust <$> find view ".calendar-days" `shouldReturn` False

    it "says how to add a day to an empty calendar to whoever may edit it, and only that it is empty to a reader" $ withWiki $ \w -> do
      ps <- pagesOf w w.projects
      withView (run w.wiki) Page.component (pageInput w w.admin noPlugins w.projects ps ["plans"]) $ \view -> do
        settle view
        listedDays view `shouldReturn` []
        textOf view ".calendar-empty" `shouldReturn` "No days yet. To add one, make a page under this calendar titled with its date, such as 2026-11-27, from the template “Day”."
      rita <- runMemDOM (run w.wiki (switchUser (Just (UserId "user-reader")) >> session))
      withView (run w.wiki) Page.component (pageInput w rita noPlugins w.projects ps ["plans"]) $ \view -> do
        settle view
        textOf view ".calendar-empty" `shouldReturn` "No days yet."

  describe "Subscribe" $ do
    let withOptions o = noPlugins {mine = Map.fromList [(PluginId "calendar", PluginChoice {state = PluginDefault, options = o})]}
        other = object ["theme" .= ("dark" :: Text)]
        entryOf w = object ["page" .= w.days.id, "space" .= w.team.id]
        -- The edits of the options the page view told the shell, in order,
        -- each applied to these options, as the shell applies it to the
        -- server's.
        told view server = (\os -> [(p, edit server) | PluginOptionsEdit p edit <- os]) <$> outputs view
        button view = textOf view ".calendar-subscribe"
        busy view = find view ".calendar-subscribe" >>= maybe (pure Nothing) (fmap (\as -> head [v | ((_, k), v) <- as, k == "aria-busy"]) . N.attributeList)
        -- The page view's input for the calendar "Days", for the
        -- administrator, with the plugins and the context changed.
        given w known f ps = let i = pageInput w w.admin known w.team ps ["days"] in i {Page.context = f i.context}
    it "tells an edit that adds the calendar and keeps every other key, and its name follows the options the shell holds" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      let subscribed = object ["theme" .= ("dark" :: Text), "subscriptions" .= [entryOf w]]
      withView (run w.wiki) Page.component (given w (withOptions (Just other)) identity ps) $ \view -> do
        settle view
        button view `shouldReturn` "Subscribe"
        busy view `shouldReturn` Nothing
        click view ".calendar-subscribe"
        settle view
        told view (Just other) `shouldReturn` [(PluginId "calendar", Right (Just subscribed))]
        -- The click changes no name: the options the input holds do. Until
        -- they change, the button is busy, and takes no second click.
        button view `shouldReturn` "Subscribe"
        busy view `shouldReturn` Just "true"
        click view ".calendar-subscribe"
        settle view
        length <$> told view Nothing `shouldReturn` 1
        -- The shell holds the options the edit gives while its write is
        -- out.
        setInput view (given w (withOptions (Just subscribed)) (\c -> c {optionsWriting = Set.singleton (PluginId "calendar")}) ps)
        settle view
        button view `shouldReturn` "Unsubscribe"
        busy view `shouldReturn` Just "true"
        click view ".calendar-subscribe"
        settle view
        length <$> told view Nothing `shouldReturn` 1
        -- Written: the button takes a click again, an edit that takes the
        -- calendar out and gives the options back as they were.
        setInput view (given w (withOptions (Just subscribed)) identity ps)
        settle view
        busy view `shouldReturn` Nothing
        click view ".calendar-subscribe"
        settle view
        drop 1 <$> told view (Just subscribed) `shouldReturn` [(PluginId "calendar", Right (Just other))]

    it "makes its edit on the options the server keeps, which another device changed since the page was read" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      let elsewhere = object ["page" .= ("page-of-another-device" :: Text), "space" .= w.team.id]
      withView (run w.wiki) Page.component (given w (withOptions Nothing) identity ps) $ \view -> do
        settle view
        click view ".calendar-subscribe"
        settle view
        -- The tab read no options; the server has one subscription made on
        -- another device since: the edit keeps it, and adds this calendar.
        told view (Just (object ["subscriptions" .= [elsewhere]]))
          `shouldReturn` [(PluginId "calendar", Right (Just (object ["subscriptions" .= [elsewhere, entryOf w]])))]

    it "names the button Unsubscribe for a calendar subscribed to, and clears options left empty" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      let only = Just (object ["subscriptions" .= [entryOf w]])
      withView (run w.wiki) Page.component (given w (withOptions only) identity ps) $ \view -> do
        settle view
        button view `shouldReturn` "Unsubscribe"
        click view ".calendar-subscribe"
        settle view
        told view only `shouldReturn` [(PluginId "calendar", Right Nothing)]

    it "shows no button to someone not signed in" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w (anonymousIn Open) noPlugins w.team ps ["days"]) $ \view -> do
        settle view
        listedDays view `shouldReturn` ["Friday, 27 November 2026", "Wednesday, 25 November 2026"]
        isJust <$> find view ".calendar-subscribe" `shouldReturn` False

    -- The operator on the server's admin listener has a session whose user
    -- is no account: the server refuses an account's options to it.
    it "shows no button to the server's operator" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (pageInput w w.admin {standing = Operator} noPlugins w.team ps ["days"]) $ \view -> do
        settle view
        listedDays view `shouldReturn` ["Friday, 27 November 2026", "Wednesday, 25 November 2026"]
        isJust <$> find view ".calendar-subscribe" `shouldReturn` False

    it "takes no click before the reader's settings are read, and says so" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (given w noPlugins (\c -> c {settingsRead = False}) ps) $ \view -> do
        settle view
        busy view `shouldReturn` Just "true"
        click view ".calendar-subscribe"
        settle view
        told view Nothing `shouldReturn` []
        textOf view ".calendar-subscription-problem" `shouldReturn` "Your settings are still being read. If this lasts, reload the page."
        -- Read: the button takes the click.
        setInput view (given w noPlugins identity ps)
        settle view
        busy view `shouldReturn` Nothing
        textOf view ".calendar-subscription-problem" `shouldReturn` ""
        click view ".calendar-subscribe"
        settle view
        length <$> told view Nothing `shouldReturn` 1

    it "says why the last write was refused beside the button, which shows the options the shell holds" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      withView (run w.wiki) Page.component (given w (withOptions (Just other)) (\c -> c {optionsRefused = Map.singleton (PluginId "calendar") (Invalid "A plugin's options are at most 16 kB.")}) ps) $ \view -> do
        settle view
        button view `shouldReturn` "Subscribe"
        textOf view ".calendar-subscription-problem" `shouldReturn` "A plugin's options are at most 16 kB."
        busy view `shouldReturn` Nothing

    it "tells an edit the shell refuses for a fifty-first subscription, with the words the line then shows" $ withWiki $ \w -> do
      ps <- pagesOf w w.team
      let fifty = Just (object ["subscriptions" .= [object ["page" .= ("elsewhere-" <> show i :: Text), "space" .= w.team.id] | i <- [1 :: Int .. 50]]])
      withView (run w.wiki) Page.component (given w (withOptions Nothing) identity ps) $ \view -> do
        settle view
        click view ".calendar-subscribe"
        settle view
        -- Fifty on the server, whatever this tab read.
        told view fifty `shouldReturn` [(PluginId "calendar", Left tooMany)]
        setInput view (given w (withOptions Nothing) (\c -> c {optionsRefused = Map.singleton (PluginId "calendar") (Invalid tooMany)}) ps)
        settle view
        textOf view ".calendar-subscription-problem" `shouldReturn` tooMany
