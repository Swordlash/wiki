-- | The viewer of a presentation in a page ("Wiki.App.View.DeckViewer"),
-- the real component, on the in-memory DOM ("Test.Harness.MemDom"), over
-- the demo's wiki, its asks held ('withHeldWaits'), its input changed as
-- the shell changes it ('setInput'). Its link comes near the window when the
-- test says so: the viewer is given a 'Watcher' of the test's, which keeps
-- the watches it runs and tells them on 'nearNow', in place of the
-- browser's @IntersectionObserver@.
--
-- What it shows is that the shell carries out the machine
-- ("Wiki.App.View.DeckViewer.Machine") with no wait between its effects:
-- #275's two races, which came from waits in the shell, and the rules the
-- machine's generated runs check ("Test.Deck"), on the real component.
module Test.DeckDom (spec) where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Primitive (PrimMonad)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.UUID (MonadUUID (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Class (MonadAttributes, MonadBrowserDOM, MonadDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom hiding (held, tell)
import Test.Hspec hiding (pending)
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), Session, UrlOwner, anonymousIn)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Backend.Mem.State qualified as MemState
import Wiki.App.Backend.Notifications (MonadNotifications (mentionable))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Route (PageLink (..), Route (..), route)
import Wiki.App.View.Body (Place (..))
import Wiki.App.View.Common (Context (..))
import Wiki.App.View.DeckViewer qualified as DeckViewer
import Wiki.Core.Access (Access (Open))
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Page qualified as Core
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.Vault (KeyId (..))

-- | What the test sees of the backend: the owners of addresses made and
-- let go, in order, and the logins of each lookup of people by their
-- logins ('mentionable'), the one ask that sends logins found in a page's
-- text to the server.
data Control = Control
  { made :: IORef [UrlOwner]
  , released :: IORef [UrlOwner]
  , mentioned :: IORef [[Text]]
  }

newtype Decking m a = Decking (ReaderT Control m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadUnliftIO, PrimMonad)

instance MonadTrans Decking where
  lift = Decking . lift

deriving newtype instance (MonadDOM m) => MonadDOM (Decking m)

deriving newtype instance (MonadAttributes m) => MonadAttributes (Decking m)

deriving newtype instance (MonadBrowserDOM m) => MonadBrowserDOM (Decking m)

deriving newtype instance (MonadIslands m) => MonadIslands (Decking m)

instance (MonadUUID m) => MonadUUID (Decking m) where
  generateV4 = lift generateV4

instance (MonadWiki m, MonadIO m) => MonadWiki (Decking m) where
  newUrlOwner = do
    o <- lift newUrlOwner
    Decking (asks (\c -> c.made)) >>= \r -> liftIO (atomicModifyIORef' r (\os -> (os <> [o], ())))
    pure o
  releaseUrls o = do
    Decking (asks (\c -> c.released)) >>= \r -> liftIO (atomicModifyIORef' r (\os -> (os <> [o], ())))
    lift (releaseUrls o)

instance (MonadWiki m, MonadIO m) => MonadLoad (Decking m) where
  atOnce = fmap Just
  attempt = fmap Right

instance (MonadNotifications m, MonadIO m) => MonadNotifications (Decking m) where
  mentionable logins = do
    Decking (asks (\c -> c.mentioned)) >>= \r -> liftIO (atomicModifyIORef' r (\as -> (as <> [logins], ())))
    lift (mentionable logins)

-- | The test's watches of the link: the ones running, by number, with what
-- each tells.
data Watches = Watches
  { running :: IORef (Map Int (IO ()))
  , next :: IORef Int
  }

newWatches :: IO Watches
newWatches = Watches <$> newIORef mempty <*> newIORef 0

-- | The viewer's 'DeckViewer.Watcher' over the test's watches.
watcherOf :: Watches -> DeckViewer.Watcher
watcherOf ws =
  DeckViewer.Watcher
    { start = \_ tell -> do
        i <- atomicModifyIORef' ws.next (\n -> (n + 1, n + 1))
        atomicModifyIORef' ws.running (\m -> (Map.insert i tell m, ()))
        pure (i, pass, pass)
    , stop = \i -> atomicModifyIORef' ws.running (\m -> (Map.delete i m, ()))
    }

-- | The link near the window: every watch running tells once, and stops,
-- as the browser's does.
nearNow :: Watches -> IO ()
nearNow ws = atomicModifyIORef' ws.running (mempty :: Map Int (IO ()),) >>= traverse_ identity . Map.elems

watching :: Watches -> IO Int
watching ws = Map.size <$> readIORef ws.running

-- | How many watches were started, ever.
started :: Watches -> IO Int
started ws = readIORef ws.next

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

-- | A reader's side as the shell gives it: the session, its number, and
-- the shell's revision.
data Reading = Reading {session :: Session, number :: Int, revision :: Int}

data Rig = Rig
  { view :: View (Const Void) DeckViewer.Input Void
  , control :: Control
  , watches :: Watches
  , readAs :: Reading -> IO ()
  -- ^ The viewer given its input for this reader.
  , admin :: Session
  , visitor :: Session
  , encrypt :: IO ()
  -- ^ The docs' space encrypted in the wiki, while the viewer's context
  -- still holds it as plain.
  }

-- | The wiki with a space encrypted.
encryptedIn :: Space -> MemState -> MemState
encryptedIn space st = st {MemState.spaces = Map.adjust (\s -> s {encryption = Just (KeyId "key-1")}) space.id st.spaces}

-- | The viewer of the guide's presentation, embedded in a page of the
-- docs, for the demo's administrator, mounted; the body runs with it.
withDeck :: (Rig -> IO a) -> IO a
withDeck = withDeckOf identity

-- | 'withDeck' with the guide's presentation saved first with its text
-- changed so.
withDeckOf :: (Text -> Text) -> (Rig -> IO a) -> IO a
withDeckOf edit body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  control <- Control <$> newIORef [] <*> newIORef [] <*> newIORef []
  watches <- newWatches
  let run :: Decking (MemWiki MemDOM) a -> MemDOM a
      run (Decking p) = runMemWiki wiki (runReaderT p control)
      orPanic = either (panic . show) identity
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  (me, spaces, docs, ps) <- runMemDOM . run $ do
    me <- session
    spaces <- listSpaces
    docs <- orPanic <$> getSpace (slugs ["docs"])
    deck <- orPanic <$> getPage docs.id (slugs ["markdown-guide", "presentations"])
    when (edit deck.body /= deck.body) $
      void (orPanic <$> savePage deck.id deck.updatedAt deck.title (edit deck.body))
    ps <- orPanic <$> listPages docs.id
    pure (me, spaces, docs, ps)
  let contextOf r = (viewContextAs router r.session spaces r.revision) {sessionNumber = r.number}
      inputOf r =
        DeckViewer.Input
          { context = contextOf r
          , target = DeckViewer.Linked (PageLink (Page (slugs ["docs"]) (slugs ["markdown-guide", "presentations"])) "") Place {context = contextOf r, space = docs, pages = ps, path = slugs ["markdown-guide"], attachments = [], urls = mempty, downloads = mempty, frames = mempty, people = mempty}
          , caption = "The presentations"
          , ids = "deck-"
          , watcher = watcherOf watches
          }
      opening = Reading {session = me, number = 0, revision = 0}
  page <- N.newPage
  view <- mountIn page run DeckViewer.component (inputOf opening)
  outcome <- body Rig {view, control, watches, readAs = setInput view . inputOf, admin = me, visitor = anonymousIn Open, encrypt = atomicModifyIORef' wiki (\st -> (encryptedIn docs st, ()))}
  Router.stop router
  pure outcome

-- | Every wait held let go, until none is.
drain :: HeldWaits -> IO ()
drain waits = pending waits >>= \held -> unless (null held) (traverse_ release held >> drain waits)

-- | The slide shown, out of the deck's, or nothing for the link.
position :: View q i o -> IO (Maybe Text)
position view = find view ".deck-embed-position" >>= traverse N.textContent

made, released :: Rig -> IO [UrlOwner]
made rig = readIORef rig.control.made
released rig = readIORef rig.control.released

spec :: Spec
spec = describe "Wiki.App.View.DeckViewer, mounted on the in-memory DOM" $ do
  -- WP5.151: the viewer finds the embedded deck's space in the reader's
  -- spaces it was given, and its read may be newer: the space was
  -- encrypted since (in the HTTP backend, that read learns the space's
  -- state again and decrypts the page). The people the deck mentions are
  -- looked up as the backend says of the page now, among the space's
  -- readers: the login is not sent.
  it "sends no login of the deck's text when its space was encrypted after the viewer was given it" $
    for_ [(False, [["editor"]]), (True, [])] $ \(encrypting, sent) ->
      withHeldWaits $ \waits -> withDeckOf (<> "\nAsk @editor.\n") $ \rig -> do
        drain waits
        when encrypting rig.encrypt
        nearNow rig.watches
        drain waits
        -- The deck was read and shown: its people were looked up.
        position rig.view >>= (`shouldSatisfy` isJust)
        -- Plain, the login is sent, so the check can fail.
        readIORef rig.control.mentioned `shouldReturn` sent

  it "keeps no watch once closed, however its waits come" $
    -- #275: the watch made on a worker and kept a step later; a close in
    -- between left it watching.
    withHeldWaits $ \waits -> withDeck $ \rig -> do
      held <- pending waits
      traverse_ release held
      dispose rig.view
      drain waits
      watching rig.watches `shouldReturn` 0

  it "starts one watch and one read for changes of reader close together" $
    withHeldWaits $ \waits -> withDeck $ \rig -> do
      drain waits
      watching rig.watches `shouldReturn` 1
      rig.readAs Reading {session = rig.admin, number = 0, revision = 1}
      rig.readAs Reading {session = rig.visitor, number = 1, revision = 1}
      rig.readAs Reading {session = rig.admin, number = 2, revision = 2}
      drain waits
      watching rig.watches `shouldReturn` 1
      nearNow rig.watches
      drain waits
      position rig.view `shouldReturn` Just "1 / 9"
      length <$> made rig `shouldReturn` 1
      watching rig.watches `shouldReturn` 0
      dispose rig.view

  it "starts no watch again and asks for nothing when given an equal input, as each render of the page around it gives" $
    -- The page renders again and again while its islands draw, and gives
    -- the viewer its input each time, equal. A watch started again for it
    -- would be a new browser observer each time, whose first look could
    -- come after the next render, and never.
    withHeldWaits $ \waits -> withDeck $ \rig -> do
      drain waits
      started rig.watches `shouldReturn` 1
      for_ [1 :: Int .. 5] $ \_ -> do
        rig.readAs Reading {session = rig.admin, number = 0, revision = 0}
        drain waits
      started rig.watches `shouldReturn` 1
      watching rig.watches `shouldReturn` 1
      length <$> made rig `shouldReturn` 0
      length <$> released rig `shouldReturn` 0
      nearNow rig.watches
      drain waits
      position rig.view `shouldReturn` Just "1 / 9"
      dispose rig.view

  it "hears the watch kept when the reader changes as it starts" $
    -- #275's fault (the channel made in a wait, a change of reader in it)
    -- left a watch telling with the generation before, never heard. Each
    -- watch now tells its own number, and with that fault put back this
    -- case still passes: it does not stand for the browser's example,
    -- which stays ("Test.Browser.DeckViewer").
    withHeldWaits $ \waits -> withDeck $ \rig -> do
      rig.readAs Reading {session = rig.admin, number = 0, revision = 1}
      drain waits
      nearNow rig.watches
      drain waits
      position rig.view `shouldReturn` Just "1 / 9"
      dispose rig.view

  it "puts the deck's size of text on the element around its slides" $ do
    let sizes edit = withHeldWaits $ \waits -> withDeckOf edit $ \rig -> do
          drain waits
          nearNow rig.watches
          drain waits
          position rig.view `shouldReturn` Just "1 / 9"
          classes <- find rig.view ".deck-embed" >>= fmap join . traverse (N.attribute "class")
          dispose rig.view
          pure (filter ("slides-size-" `T.isPrefixOf`) (maybe [] T.words classes))
        look = "[[!style]]{theme=beamer aspect=16:9}"
    sizes identity `shouldReturn` ["slides-size-11pt"]
    sizes (T.replace look "[[!style]]{theme=beamer aspect=16:9 size=large}") `shouldReturn` ["slides-size-12pt"]
    sizes (T.replace look "[[!style]]{size=small}") `shouldReturn` ["slides-size-9pt"]

  it "reads again for the same user signed out and in, given in one input" $
    withHeldWaits $ \waits -> withDeck $ \rig -> do
      drain waits
      nearNow rig.watches
      drain waits
      position rig.view `shouldReturn` Just "1 / 9"
      [o] <- made rig
      rig.readAs Reading {session = rig.admin, number = 2, revision = 0}
      drain waits
      position rig.view `shouldReturn` Nothing
      released rig `shouldReturn` [o]
      nearNow rig.watches
      drain waits
      position rig.view `shouldReturn` Just "1 / 9"
      length <$> made rig `shouldReturn` 2
      dispose rig.view

  it "shows no answer read for an earlier reading" $
    -- Each read's addresses are let go of once: the shell's map of owners
    -- already makes a second letting go nothing, and the machine's own line
    -- is "Test.Deck"'s.
    withHeldWaits $ \waits -> withDeck $ \rig -> do
      drain waits
      nearNow rig.watches
      -- The read held; the reader changes; then its answer comes.
      _ <- pending waits
      rig.readAs Reading {session = rig.admin, number = 0, revision = 1}
      drain waits
      position rig.view `shouldReturn` Nothing
      watching rig.watches `shouldReturn` 1
      nearNow rig.watches
      drain waits
      position rig.view `shouldReturn` Just "1 / 9"
      dispose rig.view
      drain waits
      ms <- made rig
      rs <- released rig
      length ms `shouldBe` 2
      List.sort rs `shouldBe` List.sort ms
