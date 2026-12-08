{-# LANGUAGE TemplateHaskell #-}

-- | Mounting the application for a browser test: over a fresh copy of the
-- demo, as one of its users or nobody, at a route, with a router of its own
-- that keeps the route in the fragment ('Router.newHashRouter'), so that a
-- test navigating does not move the test page itself to another path.
module Test.Browser.Mount
  ( start
  , startWith
  , startOn
  , startChanged
  , startChangedWith
  , startChangedAgain
  , startWritten
  , startAgain
  , adopt
  , startKept
  , startKeptWith
  , startOpened
  , makePresentation
  , clickButton
  , openSettings
  , showSection
  , signOut
  , startNotes
  , newWiki
  , slugs
  , testRouter
  , forgetStorage
  )
where

import Control.Monad.UUID (MonadUUID)
import Data.IORef (IORef, modifyIORef')
import Data.NT (type (~>) (..))
import Halogen qualified as H
import Halogen.JSBits (JSText, Safety (..), browserJS, fromJSText, toJSText)
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad.Class (MonadBrowserDOM)
import Protolude hiding (find)
import Test.Hspec.Halogen
import Web.Storage.IndexedDB (Database, MonadIndexedDB)
import Wiki.Api.Plugins (noPlugins)
import Wiki.Api.Plugins.External (noExternalPlugins)
import Wiki.App (component, input)
import Wiki.App.Assistant (MonadAssistant)
import Wiki.App.Backend (MonadWiki (..))
import Wiki.App.Backend.Mem (Opened (..), newMemWiki, openMemWiki, runMemWiki, runMemWikiWith, switchUser)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.NotesChannel (browserLink)
import Wiki.App.Route (Route (..), SettingsSection, settingsName)
#if defined(wasm32_HOST_ARCH)
import Halogen.VDom.DOM.Monad (runBrowserDOM)
import Web.Storage.Storage (StorageKind (..))
import Web.Storage.Storage qualified as Storage
import Wiki.App.Route (route)
#endif
import Wiki.App.Shell qualified as Shell
import Wiki.App.View.Common (Context (..), PageWidth (..), ViewOutput)
import Wiki.App.View.SpeakerNotes qualified as SpeakerNotes
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Page (Page (id, updatedAt))
import Wiki.Core.PageKind qualified as Kind
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (id))

-- What a click at an element's centre and corners reaches
-- (test/jsbits/test-layout.js): empty when it is the element itself.
$( browserJS
     ["jsbits/test-layout.js"]
     [("js_on_top", "wiki_test_on_top", Safe, [t|JSText -> IO JSText|])]
 )

-- | Make the demo's "Hello, world" in this wiki a presentation titled
-- "Deck" with this text, behind the application's back.
makePresentation :: IORef MemState -> Text -> PageM s ()
makePresentation wiki text = unsafeIOToPageM . runMemWiki wiki $ do
  blog <- either (panic . show) identity <$> getSpace (slugs ["blog"])
  hello <- either (panic . show) identity <$> getPage blog.id (slugs ["hello-world"])
  made <- either (panic . show) identity <$> setPageKind hello.id Kind.Presentation
  void (either (panic . show) identity <$> savePage made.id made.updatedAt "Deck" text)

-- | The speaker's notes of a page ("Wiki.App.View.SpeakerNotes"), on the
-- browser's channel, mounted beside a shell a test started already over
-- this wiki ('startWith'): a presentation's notes window, in the same page,
-- since a test has one page. Mounted alone rather than as a second shell:
-- two shells in one page share the address, and the presentation's moves
-- would take the second to the slides. Its context is the one the shell
-- would give it, for whoever the wiki says is signed in.
startNotes
  :: forall m
  ->(MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadUUID m)
  => IORef MemState
  -> [Slug]
  -> [Slug]
  -> PageM s (Mounted s (Const Void) ViewOutput m)
startNotes m wiki spacePath path = do
  router <- unsafeIOToPageM testRouter
  (me, spaces, space, pages) <- unsafeIOToPageM . runMemWiki wiki $ do
    me <- session
    spaces <- listSpaces
    space <- either (panic . show) identity <$> getSpace spacePath
    pages <- either (panic . show) identity <$> listPages space.id
    pure (me, spaces, space, pages)
  let ctx = Context {router, session = me, sessionNumber = 0, spaces, icons = mempty, revision = 0, pageWidth = Compact, plugins = noPlugins, external = noExternalPlugins, optionsRefused = mempty, optionsWriting = mempty, pluginsRead = True, settingsRead = True}
  mount m (H.hoist (NT (runMemWiki wiki)) SpeakerNotes.component) SpeakerNotes.Input {context = ctx, space, pages, path, link = browserLink}

-- | A fresh demo, as someone (by user id, or nobody), with nothing in the
-- browser's local storage, and nothing mounted over it yet: for a test
-- that mounts a view beside the shell ('startNotes') before the shell
-- ('startOn').
newWiki :: Maybe Text -> PageM s (IORef MemState)
newWiki who = fst <$> prepare who Home

-- | The shell, mounted over a fresh demo as someone (by user id, or nobody),
-- at a route, with nothing in the browser's local storage.
start
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
start m who at = fst <$> startWith m who at

-- | 'start', and the wiki it runs over, for a test to read what the
-- application wrote, or to write behind its back.
startWith
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m, IORef MemState)
startWith m who at = do
  (wiki, router) <- prepare who at
  ui <- mount m (H.hoist (NT (runMemWiki wiki)) component) (input router)
  pure (ui, wiki)

-- | The shell mounted again over a wiki a test started already
-- ('startWith'), as whoever its state says is signed in, at a route: the
-- same wiki in a new tab, after something was written to it.
startOn
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => IORef MemState
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startOn m wiki at = do
  router <- unsafeIOToPageM testRouter
  unsafeIOToPageM (Router.redirect router at)
  mount m (H.hoist (NT (runMemWiki wiki)) component) (input router)

-- | 'start', over the demo changed first: for a test that needs content
-- of its own (a space with macros, a page with formulas).
startChanged
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => (MemState -> MemState)
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startChanged m change who at = fst <$> startChangedWith m change who at

-- | 'startChanged', and the wiki it runs over, for a test to read what the
-- application wrote, or to write behind its back.
startChangedWith
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => (MemState -> MemState)
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m, IORef MemState)
startChangedWith m change who at = do
  (wiki, router) <- prepare who at
  unsafeIOToPageM (modifyIORef' wiki change)
  ui <- mount m (H.hoist (NT (runMemWiki wiki)) component) (input router)
  pure (ui, wiki)

-- | 'startWith', over the demo written to first through the in-memory
-- backend's own calls: for a test that needs pages of its own, there
-- before the shell first reads the space.
startWritten
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => (IORef MemState -> IO ())
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m, IORef MemState)
startWritten m write who at = do
  (wiki, router) <- prepare who at
  unsafeIOToPageM (write wiki)
  ui <- mount m (H.hoist (NT (runMemWiki wiki)) component) (input router)
  pure (ui, wiki)

-- | 'startChanged', keeping what the browser's local storage holds from
-- before: the same page mounted again over the same change, as after a
-- reload, for a test of what the page remembers.
startChangedAgain
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => (MemState -> MemState)
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startChangedAgain m change who at = do
  wiki <- unsafeIOToPageM (newMemWiki (change ((demoState demoNow) {current = UserId <$> who})))
  router <- unsafeIOToPageM testRouter
  unsafeIOToPageM (Router.redirect router at)
  mount m (H.hoist (NT (runMemWiki wiki)) component) (input router)

-- | 'start', keeping what the browser's local storage holds from before:
-- the shell mounted again, as after a reload, for a test of what the
-- application remembers.
startAgain
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startAgain m who at = do
  wiki <- unsafeIOToPageM (newMemWiki ((demoState demoNow) {current = UserId <$> who}))
  router <- unsafeIOToPageM testRouter
  unsafeIOToPageM (Router.redirect router at)
  mount m (H.hoist (NT (runMemWiki wiki)) component) (input router)

-- | 'start', in a container that holds the shell's HTML for the route
-- already ('htmlContainer'), as a prerendered page does: the shell adopts
-- it ('hydrate').
adopt
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => Element s
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
adopt m page who at = do
  (wiki, router) <- prepare who at
  hydrate m page (H.hoist (NT (runMemWiki wiki)) component) (input router)

-- | A fresh demo, as someone, and a router at the route, with nothing in
-- the browser's local storage.
prepare :: Maybe Text -> Route -> PageM s (IORef MemState, Router Route)
prepare who at = do
  wiki <- unsafeIOToPageM (newMemWiki ((demoState demoNow) {current = UserId <$> who}))
  router <- unsafeIOToPageM testRouter
  unsafeIOToPageM forgetStorage
  unsafeIOToPageM (Router.redirect router at)
  pure (wiki, router)

-- | The shell mounted as the demo's page mounts it: over the wiki kept in
-- a database (read back, or the demo written out into it), writing through
-- to it, as someone (by user id), or as the demo starts, at a route. Two of
-- these on one database are a page and the same page reloaded.
startKept
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m, MonadIndexedDB m)
  => Database
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startKept m db who at = fst <$> startKeptWith m db who at

-- | 'startKept', and the wiki it runs over, for a test to read it.
startKeptWith
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m, MonadIndexedDB m)
  => Database
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m, Opened)
startKeptWith m db who at = do
  opened <- unsafeIOToPageM (runTest (openMemWiki db (demoState demoNow) :: m Opened))
  (,opened) <$> startOpened m opened who at

-- | The shell mounted over a wiki the test opened itself, as 'startKept'
-- mounts it.
startOpened
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => Opened
  -> Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startOpened m opened who at = do
  for_ who $ \login -> unsafeIOToPageM (runMemWiki opened.wiki (switchUser (Just (UserId login))))
  router <- unsafeIOToPageM testRouter
  unsafeIOToPageM forgetStorage
  unsafeIOToPageM (Router.redirect router at)
  mount m (H.hoist (NT (runMemWikiWith opened.store opened.wiki)) component) (input router)

-- | A router that keeps the route in the test page's fragment. Natively
-- there is no browser to make one in, and the suite only reports that it
-- skipped.
testRouter :: IO (Router Route)
#if defined(wasm32_HOST_ARCH)
testRouter = runBrowserDOM (Router.newHashRouter Unknown route)
#else
testRouter = panic "the shell's browser tests run in a browser"
#endif

-- | Forget what the application keeps in the browser's local storage (the
-- editor's choice of a preview side by side), which outlives a test's page,
-- so that each test starts as a new reader would.
forgetStorage :: IO ()
#if defined(wasm32_HOST_ARCH)
forgetStorage = runBrowserDOM (Storage.clear LocalStorage)
#else
forgetStorage = pass
#endif

-- | Click the button among those matching a selector that says this.
clickButton :: Mounted s q o m -> Text -> Text -> PageM s ()
clickButton ui selector label = do
  buttons <- findAll ui selector
  labelled <- filterM (fmap (== label) . textContent) buttons
  case labelled of
    b : _ -> click b
    [] -> expectationFailure ("no " <> selector <> " says " <> label)

-- | Open the signed-in user's settings at a section as a reader does:
-- the menu under their name (the server's, or the demo's of its users),
-- "Settings" there, and the section in the settings' list.
openSettings :: Mounted s q o m -> SettingsSection -> PageM s ()
openSettings ui section = do
  find ui ".account-toggle, .user-switcher-toggle" >>= click
  find ui ".user-menu .settings-entry" >>= click
  showSection ui section

-- | Show another section of the settings shown, from their list: the
-- section shown before is unmounted.
showSection :: Mounted s q o m -> SettingsSection -> PageM s ()
showSection ui section = find ui (".settings-nav-link[data-section=" <> settingsName section <> "]") >>= click

-- | Sign out of the server's wiki, from the menu under the user's name.
-- What else hangs under the name (the offer to unlock the keys with the
-- password, "Wiki.App.View.SignIn") must lie under the menu once it is
-- open: "Sign out" is checked to be what a click on it reaches, at its
-- centre and its corners, before it is clicked.
signOut :: Mounted s q o m -> PageM s ()
signOut ui = do
  find ui ".account-toggle" >>= click
  button <- find ui ".account-menu .sign-out"
  unsafeIOToPageM (fromJSText <$> js_on_top (toJSText (".account-menu .sign-out" :: Text))) `shouldReturn` ""
  click button

slugs :: [Text] -> [Slug]
slugs = map (either (panic . show) identity . mkSlug)
