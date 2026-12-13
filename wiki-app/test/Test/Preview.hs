-- | The editor's preview's parse of its draft ("Wiki.App.View.Preview"):
-- what a move of the cursor to another slide of a long presentation
-- costs, counted in the bytes it allocates rather than timed, so that a
-- slow or a busy machine changes nothing (decision 81 of docs/PLAN.md).
--
-- Each move of the cursor to another slide changes only which card the
-- preview shows. The preview parsed the whole deck again for it, and on a
-- deck of sixty slides of a hundred lines each parse held the page about a
-- second in the browser (c6f0ae82). The browser example that held that by
-- a bound in milliseconds failed on a slow machine; the parse is pure, so
-- its cost is held here instead.
--
-- Then the real component on the in-memory DOM ("Test.Harness.MemDom"):
-- the element around a presentation's cards carries the deck's classes,
-- the size of its text among them, for each text and in both of the
-- editor's ways of showing it (WP5.147).
--
-- And the flipping through the slides where one is shown (WP5.149): the
-- rule of which slide is shown, pure, and the component's buttons, keys
-- and return to the cursor's slide when the editor takes the focus.
module Test.Preview (spec) where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Primitive (PrimMonad)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.UUID (MonadUUID (..))
import Data.ByteString qualified as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Class (MonadAttributes, MonadBrowserDOM, MonadDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import System.Mem (getAllocationCounter, setAllocationCounter)
import Test.Harness.MemDom (Gate, Held (..), View, answer, click, find, findAll, hold, holds, newGate, press, setInput, settle, settleHolding, tell, textOf, viewContext, viewContextAs, waitHeld, withView)
import Test.Hspec
import Wiki.Api.Error (Staleness (..))
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), WikiError (..))
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State qualified as MemState
import Wiki.App.Backend.Notifications (MonadNotifications (knownPeople, mentionable, spaceReaders))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Body (Place (..))
import Wiki.App.View.Body qualified as Body
import Wiki.App.View.Common (Context (..))
import Wiki.App.View.Preview (Parsed (..), Pressed (..), Step (..), afterInput, canStep, hasButtons, parse, reparsed, shownSlide, stepOfKey, stepped)
import Wiki.App.View.Preview qualified as Preview
import Wiki.Core.Id (PageId)
import Wiki.Core.Page (Page (id))
import Wiki.Core.Slides (Deck (..), sizeClass, sizePoints)
import Wiki.Core.Slug (mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.Vault (KeyId (..))
import Wiki.Core.Version (Author)

spec :: Spec
spec = do
  parsing
  browsing
  mounted
  people
  peopleKept

-- | What the test sees and controls of the backend's lookups of people.
data Watch = Watch
  { asked :: IORef [[Text]]
  -- ^ The logins of each lookup by login ('mentionable'), in order: the
  -- one ask that sends the logins of a text to the server.
  , checks :: IORef Int
  -- ^ How many times the backend was asked whether the page is plain
  -- ('plainNow'): once for each lookup of people in a plain space.
  , readers :: IORef Int
  -- ^ How many times the space's readers were asked ('spaceReaders').
  , plainAnswer :: IORef (Maybe WikiError)
  -- ^ The failure 'plainNow' answers with, in place of the wiki's answer.
  , gate :: Maybe (Gate [Text] ())
  -- ^ Where each lookup by login waits, once counted, until the test lets
  -- it go.
  , sessionGate :: Maybe (Gate () ())
  -- ^ Where each read of the session waits, once read, until the test
  -- lets it go: a lookup for nobody signed in asks nothing else.
  , beforeSession :: Maybe (Gate () ())
  -- ^ Where each read of the session waits before it is read, until the
  -- test lets it go: the session read is then the wiki's at that moment.
  , known :: IORef (Map Text (Maybe Author))
  -- ^ What the backend kept of earlier lookups by login ('knownPeople'),
  -- as the HTTP backend's cache does; the in-memory backend keeps none.
  , held :: IORef Bool
  -- ^ Whether the page is held as read encrypted ('heldEncrypted').
  }

-- | The in-memory backend, with its lookups of people watched ('Watch').
newtype Watched m a = Watched (ReaderT Watch m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadUnliftIO, PrimMonad)

instance MonadTrans Watched where
  lift = Watched . lift

deriving newtype instance (MonadDOM m) => MonadDOM (Watched m)

deriving newtype instance (MonadAttributes m) => MonadAttributes (Watched m)

deriving newtype instance (MonadBrowserDOM m) => MonadBrowserDOM (Watched m)

deriving newtype instance (MonadIslands m) => MonadIslands (Watched m)

instance (MonadUUID m) => MonadUUID (Watched m) where
  generateV4 = lift generateV4

instance (MonadWiki m, MonadIO m) => MonadWiki (Watched m) where
  session = do
    w <- Watched ask
    for_ w.beforeSession (\g -> liftIO (hold g ()))
    s <- lift session
    for_ w.sessionGate (\g -> liftIO (hold g ()))
    pure s
  plainNow page = do
    w <- Watched ask
    liftIO (atomicModifyIORef' w.checks (\n -> (n + 1, ())))
    liftIO (readIORef w.plainAnswer) >>= maybe (lift (plainNow page)) (pure . Left)
  heldEncrypted _ = Watched ask >>= \w -> liftIO (readIORef w.held)

instance (MonadWiki m, MonadIO m) => MonadLoad (Watched m) where
  atOnce = fmap Just
  attempt = fmap Right

instance (MonadNotifications m, MonadIO m) => MonadNotifications (Watched m) where
  mentionable logins = do
    w <- Watched ask
    liftIO (atomicModifyIORef' w.asked (\as -> (as <> [logins], ())))
    for_ w.gate (\g -> liftIO (hold g logins))
    lift (mentionable logins)
  spaceReaders space = do
    w <- Watched ask
    liftIO (atomicModifyIORef' w.readers (\n -> (n + 1, ())))
    lift (spaceReaders space)
  knownPeople logins = do
    w <- Watched ask
    kept <- liftIO (readIORef w.known)
    pure (Map.restrictKeys kept (Set.fromList logins))

-- | The people a draft mentions (WP5.151): looked up as the backend says
-- of the draft's page now, not as the space the preview was given says.
-- The preview is given the docs' space as plain; the space may have been
-- encrypted since, and then the logins of the text must not reach the
-- server ('mentionable').
people :: Spec
people = describe "Wiki.App.View.Preview's lookup of the people a draft mentions" $ do
  let inputOf place page = Preview.Input {place, page, title = "Draft", body = "Ask @editor.", titled = False, slides = Nothing, measureFits = False, cursorLine = Just 1}
      -- A draft that mentions nobody: the mount looks nothing up.
      nobodyIn place page = withBody "Nobody." (inputOf place page)
  it "sends the logins for a page plain now, and none for a page whose space was encrypted after the preview was given it" $
    -- Plain: the login is sent, so the check can fail.
    for_ [(False, [["editor"]]), (True, [])] $ \(encrypting, sent) ->
      withWatchedPreview setup {encrypting} (\guide place -> inputOf place (Just guide)) $ \_ _ w view -> do
        settle view
        readIORef w.asked `shouldReturn` sent

  it "sends no login for a text of no page known in a space given as plain, and sends them once the page is known" $
    withWatchedPreview setup (\_ place -> inputOf place Nothing) $ \guide place w view -> do
      settle view
      readIORef w.asked `shouldReturn` []
      setInput view (inputOf place (Just guide))
      settle view
      readIORef w.asked `shouldReturn` [["editor"]]

  -- Codex's first and second rounds on #440: a check of the page that
  -- could not reach the server, or that a conversion of the space
  -- refused, is no answer. The logins are not sent, nor looked up among
  -- the readers, nor marked asked: the next draft asks them again.
  it "asks the logins again with the next draft when the check of the page reached no server or met a conversion" $
    for_ [Unreachable "the network", Stale ConversionRuns "converting"] $ \failure ->
      withWatchedPreview setup (\guide place -> inputOf place (Just guide)) $ \guide place w view -> do
        -- The mount's lookup has answered; the next draft's check fails.
        settle view
        readIORef w.asked `shouldReturn` [["editor"]]
        writeIORef w.plainAnswer (Just failure)
        setInput view (withBody "Ask @admin." (inputOf place (Just guide)))
        settle view
        readIORef w.checks `shouldReturn` 2
        readIORef w.asked `shouldReturn` [["editor"]]
        readIORef w.readers `shouldReturn` 0
        writeIORef w.plainAnswer Nothing
        setInput view (withBody "Ask @admin, please." (inputOf place (Just guide)))
        settle view
        readIORef w.asked `shouldReturn` [["editor"], ["admin"]]

  -- Codex's first round on #440: one lookup out at a time. Three drafts
  -- come while the first lookup is held: none asks anything then. When
  -- the lookup answers, the login added meanwhile is asked, once.
  it "asks one lookup at a time, and what the drafts added meanwhile once it answers" $ do
    gate <- newGate
    withWatchedPreview setup {lookupsHeld = Just gate} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      setInput view (inputOf place (Just guide))
      [first'] <- waitHeld gate (not . null)
      for_ ["Ask @editor!", "Ask @editor and @admin.", "Ask @editor and @admin!"] $ \body ->
        setInput view (withBody body (inputOf place (Just guide)))
      settleHolding view (holds gate)
      readIORef w.checks `shouldReturn` 1
      readIORef w.asked `shouldReturn` [["editor"]]
      answer gate first' ()
      [second'] <- waitHeld gate (not . null)
      second'.asked `shouldBe` ["admin"]
      answer gate second' ()
      settle view
      readIORef w.checks `shouldReturn` 2
      readIORef w.asked `shouldReturn` [["editor"], ["admin"]]

  -- Codex's first round on #440: an answer asked under another input is
  -- dropped. The space becomes encrypted in the input while a lookup made
  -- for it as plain is held: the answer is not kept, and the login is
  -- looked up again among the space's readers.
  it "drops an answer asked under another state of the space, and asks again under the input of now" $ do
    gate <- newGate
    withWatchedPreview setup {lookupsHeld = Just gate} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      setInput view (inputOf place (Just guide))
      [first'] <- waitHeld gate (not . null)
      setInput view (inputOf place {space = place.space {encryption = Just (KeyId "key-1")}} (Just guide))
      answer gate first' ()
      settle view
      readIORef w.asked `shouldReturn` [["editor"]]
      readIORef w.readers `shouldReturn` 1

  -- Codex's fifth round on #440: a lookup is told apart by a number, not by
  -- an equal state. The input goes from plain to encrypted and back while
  -- the plain lookup is held: its answer is dropped, though the state of
  -- now equals the one it was asked under, and the login is asked again.
  it "drops an answer asked before a change of the space and back, and asks again" $ do
    gate <- newGate
    withWatchedPreview setup {lookupsHeld = Just gate} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      setInput view (inputOf place (Just guide))
      [first'] <- waitHeld gate (not . null)
      setInput view (inputOf place {space = place.space {encryption = Just (KeyId "key-1")}} (Just guide))
      setInput view (inputOf place (Just guide))
      answer gate first' ()
      [second'] <- waitHeld gate (not . null)
      answer gate second' ()
      settle view
      readIORef w.asked `shouldReturn` [["editor"], ["editor"]]

  -- Codex's second round on #440: what is known of the people holds for
  -- one reader. A login found by nobody for someone not signed in is
  -- looked up again when a reader signs in, in the step that takes the
  -- new input, with no lookup out ...
  it "looks the names up again when a reader signs in" $
    withWatchedPreview setup {anonymous = True} (\guide place -> inputOf place (Just guide)) $ \guide place w view -> do
      settle view
      readIORef w.asked `shouldReturn` []
      signedIn <- w.signIn 1
      setInput view (inputOf place {context = signedIn} (Just guide))
      settle view
      readIORef w.asked `shouldReturn` [["editor"]]

  -- ... and with the anonymous lookup held when the reader signs in: its
  -- answer is dropped, and the lookup is asked again for the reader.
  it "drops the answer of a lookup held while a reader signs in, and asks again for the reader" $ do
    sessions <- newGate
    withWatchedPreview setup {anonymous = True, sessionsHeld = Just sessions} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      setInput view (inputOf place (Just guide))
      [first'] <- waitHeld sessions (not . null)
      signedIn <- w.signIn 1
      setInput view (inputOf place {context = signedIn} (Just guide))
      answer sessions first' ()
      [second'] <- waitHeld sessions (not . null)
      answer sessions second' ()
      -- The send reads the session once more: the logins go only if the
      -- reader the check found is still signed in.
      [third] <- waitHeld sessions (not . null)
      answer sessions third ()
      settle view
      readIORef w.asked `shouldReturn` [["editor"]]

  -- Codex's third round on #440: a reader who signs out and back in to
  -- the same account is in another session. The lookup asked in the first
  -- session reads the session while the reader is signed out, finds
  -- nobody, and answers once the reader is back: the answer is dropped,
  -- and the names are asked again in the new session.
  it "drops the answer of a lookup held while the reader signs out and back in, and asks again in the new session" $ do
    unread <- newGate
    seen <- newGate
    withWatchedPreview setup {sessionsHeld = Just seen, sessionsHeldBefore = Just unread} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      first' <- w.signIn 1
      setInput view (inputOf place {context = first'} (Just guide))
      [b1] <- waitHeld unread (not . null)
      out <- w.signOut 2
      setInput view (inputOf place {context = out} (Just guide))
      answer unread b1 ()
      [a1] <- waitHeld seen (not . null)
      back <- w.signIn 3
      setInput view (inputOf place {context = back} (Just guide))
      answer seen a1 ()
      [b2] <- waitHeld unread (not . null)
      answer unread b2 ()
      [a2] <- waitHeld seen (not . null)
      answer seen a2 ()
      -- The send reads the session once more ('Body.sendPeople').
      [b3] <- waitHeld unread (not . null)
      answer unread b3 ()
      [a3] <- waitHeld seen (not . null)
      answer seen a3 ()
      settle view
      readIORef w.asked `shouldReturn` [["editor"]]

  -- WP5.153 (Codex's fifth and sixth rounds on #440): a check out when
  -- the reader signs out sends nothing once it answers. The check read
  -- the session with the reader signed in and found the page plain; the
  -- preview has taken the signed-out input meanwhile, so the logins of
  -- the draft never reach the server, and the lookup asked again for
  -- nobody signed in sends nothing either.
  it "sends no login of a check that answers after the reader signed out" $ do
    sessions <- newGate
    withWatchedPreview setup {sessionsHeld = Just sessions} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      signedIn <- w.signIn 1
      setInput view (inputOf place {context = signedIn} (Just guide))
      [checking] <- waitHeld sessions (not . null)
      out <- w.signOut 2
      setInput view (inputOf place {context = out} (Just guide))
      answer sessions checking ()
      [again] <- waitHeld sessions (not . null)
      answer sessions again ()
      settle view
      readIORef w.asked `shouldReturn` []
      readIORef w.checks `shouldReturn` 1

  -- Codex's first round on #441: the send reads the session before it
  -- goes, and that read may wait (the HTTP backend's cache of the session
  -- emptied). A draft taken meanwhile under another scope (here the same
  -- reader in another session) stops the send in the step that would
  -- start it: the logins go once, under the scope of now, not twice.
  it "sends nothing for a scope the preview left while the send read the session" $ do
    sessions <- newGate
    withWatchedPreview setup {sessionsHeld = Just sessions} (\guide place -> nobodyIn place (Just guide)) $ \guide place w view -> do
      first' <- w.signIn 1
      setInput view (inputOf place {context = first'} (Just guide))
      [checking] <- waitHeld sessions (not . null)
      answer sessions checking ()
      [sending] <- waitHeld sessions (not . null)
      second' <- w.signIn 2
      setInput view (inputOf place {context = second'} (Just guide))
      answer sessions sending ()
      [checkingAgain] <- waitHeld sessions (not . null)
      answer sessions checkingAgain ()
      [sendingAgain] <- waitHeld sessions (not . null)
      answer sessions sendingAgain ()
      settle view
      readIORef w.asked `shouldReturn` [["editor"]]
      readIORef w.checks `shouldReturn` 2

  -- 'Body.askPeople' for each answer of the check of the page, in the
  -- docs' space given as plain: a plain page sends the logins; a refusal
  -- (the page held encrypted here, the space encrypted, the page not
  -- found or not to be seen) asks the space's readers and sends nothing;
  -- a server not reached, or a conversion of the space running, is a
  -- failure that asks nothing more.
  it "sends the logins only for a plain page, asks the readers for a refusal, and fails for a server not reached or a conversion"
    $ for_
      [ (Nothing, True, [["editor"]], 0)
      , (Just (Conflict "held encrypted"), True, [], 1)
      , (Just (Stale SpaceIsEncrypted "encrypted"), True, [], 1)
      , (Just (Stale ConversionRuns "converting"), False, [], 0)
      , (Just NotFound, True, [], 1)
      , (Just Forbidden, True, [], 1)
      , (Just (Unreachable "the network"), False, [], 0)
      ]
    $ \(failure, answers, sent, readersAsked) ->
      withWatchedPreview setup (\_ place -> inputOf place Nothing) $ \guide place w _ -> do
        writeIORef w.plainAnswer failure
        answered <- w.lookUp (Just guide) place.space ["editor"]
        (failure, null answered.unanswered) `shouldBe` (failure, answers)
        readIORef w.asked `shouldReturn` sent
        readIORef w.readers `shouldReturn` readersAsked

-- | The people a draft mentions that the backend kept from earlier
-- lookups (Codex's fourth round on #440): taken without a request, before
-- the check of the page, which stands in front of a lookup that sends
-- logins and nothing else.
peopleKept :: Spec
peopleKept = describe "Wiki.App.View.Preview's lookup of people the backend kept" $ do
  let inputOf place page = Preview.Input {place, page, title = "Draft", body = "Ask @editor.", titled = False, slides = Nothing, measureFits = False, cursorLine = Just 1}
  -- A page read before, offline: the check of the page cannot reach the
  -- server, but the names kept resolve, and nothing is asked.
  it "shows the names kept in its first render, asking nothing, though the check of the page reaches no server" $ do
    users <- newMemWiki (demoState demoNow) >>= \wiki -> runMemDOM (runMemWiki wiki (mentionable ["editor"]))
    withWatchedPreview setup {keptPeople = Just <$> users, plainFails = Just (Unreachable "offline")} (\guide place -> inputOf place (Just guide)) $ \_ _ w view -> do
      length <$> findAll view "a.mention" `shouldReturn` 1
      settle view
      readIORef w.checks `shouldReturn` 0
      readIORef w.asked `shouldReturn` []
      readIORef w.readers `shouldReturn` 0

  -- Some names kept, some not, and the check of the page is no answer (no
  -- server reached, or a conversion of the space running): the kept ones
  -- resolve, the rest stay to be asked, and nothing is sent.
  it "resolves the names kept and leaves the rest to be asked when the check of the page reaches no server or meets a conversion" $
    for_ [Unreachable "offline", Stale ConversionRuns "converting"] $ \failure ->
      withWatchedPreview setup (\_ place -> inputOf place Nothing) $ \guide place w _ -> do
        users <- w.directory ["editor"]
        writeIORef w.knownNow (Just <$> users)
        writeIORef w.plainAnswer (Just failure)
        answered <- w.lookUp (Just guide) place.space ["editor", "admin"]
        (failure, Map.keys answered.found, answered.unanswered) `shouldBe` (failure, ["editor"], ["admin"])
        readIORef w.checks `shouldReturn` 1
        readIORef w.asked `shouldReturn` []
        readIORef w.readers `shouldReturn` 0

  -- Codex's sixth round on #440: some names kept, and the check of the
  -- page refused (the page not plain): every login, the kept one too, is
  -- looked up among the readers. The kept user is no reader of the space
  -- (the in-memory backend's readers of a plain space are nobody), so it
  -- is not found, and nothing is sent.
  it "looks every login up among the readers, the names kept too, when the check of the page refuses" $
    for_ [Conflict "held encrypted", Stale SpaceIsEncrypted "encrypted", NotFound, Forbidden] $ \failure ->
      withWatchedPreview setup (\_ place -> inputOf place Nothing) $ \guide place w _ -> do
        users <- w.directory ["editor"]
        writeIORef w.knownNow (Just <$> users)
        writeIORef w.plainAnswer (Just failure)
        answered <- w.lookUp (Just guide) place.space ["editor", "admin"]
        (failure, answered.found, answered.unanswered) `shouldBe` (failure, mempty, [])
        readIORef w.checks `shouldReturn` 1
        readIORef w.readers `shouldReturn` 1
        readIORef w.asked `shouldReturn` []

  -- A page this tab read encrypted is looked up among its space's
  -- readers, before any name kept: a name kept from a plain page is not
  -- taken for it, and nothing is sent.
  it "looks a page read encrypted up among the readers, not among the names kept" $
    withWatchedPreview setup (\_ place -> inputOf place Nothing) $ \guide place w _ -> do
      users <- w.directory ["editor"]
      writeIORef w.knownNow (Just <$> users)
      writeIORef w.heldNow True
      answered <- w.lookUp (Just guide) place.space ["editor"]
      (answered.found, answered.unanswered) `shouldBe` (mempty, [])
      readIORef w.readers `shouldReturn` 1
      readIORef w.checks `shouldReturn` 0
      readIORef w.asked `shouldReturn` []

-- | A draft's input with another text.
withBody :: Text -> Preview.Input -> Preview.Input
withBody body input = input {Preview.body}

-- | How a test of the preview's lookups sets the backend up.
data Setup = Setup
  { encrypting :: Bool
  -- ^ Whether the docs' space is encrypted in the wiki after the place
  -- is made.
  , lookupsHeld :: Maybe (Gate [Text] ())
  -- ^ Where each lookup by login waits ('Watch').
  , sessionsHeld :: Maybe (Gate () ())
  -- ^ Where each read of the session waits once read ('Watch').
  , sessionsHeldBefore :: Maybe (Gate () ())
  -- ^ Where each read of the session waits before it is read ('Watch').
  , anonymous :: Bool
  -- ^ Whether nobody is signed in when the preview is mounted.
  , keptPeople :: Map Text (Maybe Author)
  -- ^ What the backend kept of earlier lookups by login ('Watch').
  , plainFails :: Maybe WikiError
  -- ^ The failure the check of the page answers with from the start.
  }

-- | The administrator signed in, the space plain, nothing held.
setup :: Setup
setup = Setup {encrypting = False, lookupsHeld = Nothing, sessionsHeld = Nothing, sessionsHeldBefore = Nothing, anonymous = False, keptPeople = mempty, plainFails = Nothing}

-- | What a test of the preview's lookups holds: the backend's lookups
-- ('Watch'), a lookup of people over the same backend outside the view,
-- and ways to sign in and out.
data Watching = Watching
  { asked :: IORef [[Text]]
  , checks :: IORef Int
  , readers :: IORef Int
  , plainAnswer :: IORef (Maybe WikiError)
  , lookUp :: Maybe PageId -> Space -> [Text] -> IO Body.Looked
  -- ^ 'Body.askPeople' over the same backend, outside the view.
  , directory :: [Text] -> IO (Map Text Author)
  -- ^ The wiki's users with these logins, asked of the in-memory backend
  -- itself, outside what is watched.
  , knownNow :: IORef (Map Text (Maybe Author))
  , heldNow :: IORef Bool
  , signIn :: Int -> IO Context
  -- ^ Sign the administrator in, in the wiki, and give the context the
  -- shell then gives its views, with this session's number.
  , signOut :: Int -> IO Context
  -- ^ Sign out, in the wiki, and give the context the shell then gives
  -- its views, with this session's number.
  }

-- | The preview mounted on the in-memory DOM, in a place in the demo's
-- docs space, over the in-memory backend with its lookups of people
-- watched ('Watch'), set up as asked ('Setup'), with the input made for
-- the space's Markdown guide, the page the draft is of. The place's
-- context is that of the reader signed in: nobody when the wiki is
-- anonymous, and also, as 'viewContext' gives it, when the administrator
-- is signed in in the wiki. The body runs with the guide, the place, the
-- lookups and the view.
withWatchedPreview :: Setup -> (PageId -> Place -> Preview.Input) -> (PageId -> Place -> Watching -> View Preview.Query Preview.Input Preview.Output -> IO a) -> IO a
withWatchedPreview how inputFor body = do
  wiki <- newMemWiki (demoState demoNow)
  asked <- newIORef []
  checks <- newIORef 0
  readers <- newIORef 0
  plainAnswer <- newIORef how.plainFails
  known <- newIORef how.keptPeople
  held <- newIORef False
  let watch = Watch {asked, checks, readers, plainAnswer, gate = how.lookupsHeld, sessionGate = how.sessionsHeld, beforeSession = how.sessionsHeldBefore, known, held}
      run :: Watched (MemWiki MemDOM) a -> MemDOM a
      run (Watched p) = runMemWiki wiki (runReaderT p watch)
      orPanic = either (panic . show) identity
      slugs = mapMaybe (rightToMaybe . mkSlug)
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  -- Read outside 'Watched', so that no read here waits in a gate.
  (docs, ps, guide, me, spaces) <- runMemDOM . runMemWiki wiki $ do
    docs <- orPanic <$> getSpace (slugs ["docs"])
    ps <- orPanic <$> listPages docs.id
    guide <- orPanic <$> getPage docs.id (slugs ["markdown-guide"])
    me <- session
    spaces <- listSpaces
    pure (docs, ps, guide.id, me, spaces)
  signedIn <- (\st -> st.current) <$> readIORef wiki
  when how.anonymous $
    atomicModifyIORef' wiki (\st -> (st {MemState.current = Nothing}, ()))
  when how.encrypting $
    atomicModifyIORef' wiki (\st -> (st {MemState.spaces = Map.adjust (\s -> s {encryption = Just (KeyId "key-1")}) docs.id st.spaces}, ()))
  let place = Place {context = viewContext router 0, space = docs, pages = ps, path = slugs ["markdown-guide"], attachments = [], urls = mempty, downloads = mempty, frames = mempty, people = mempty}
      signIn number = do
        atomicModifyIORef' wiki (\st -> (st {MemState.current = signedIn}, ()))
        pure (viewContextAs router me spaces 0) {sessionNumber = number}
      signOut number = do
        atomicModifyIORef' wiki (\st -> (st {MemState.current = Nothing}, ()))
        pure (viewContext router 0) {sessionNumber = number}
      watching = Watching {asked, checks, readers, plainAnswer, lookUp = \page space logins -> runMemDOM (run (Body.askPeople page space logins)), directory = runMemDOM . runMemWiki wiki . mentionable, knownNow = known, heldNow = held, signIn, signOut}
  outcome <- withView run Preview.component (inputFor guide place) (body guide place watching)
  Router.stop router
  pure outcome

mounted :: Spec
mounted = describe "Wiki.App.View.Preview, mounted on the in-memory DOM" $ do
  it "puts the deck's size of text on the element around its cards, for each text, slide by slide and whole" $ do
    let -- The editor's pane: it measures its cards.
        inputOf place shown line body = Preview.Input {place, page = Nothing, title = "Deck", body, titled = False, slides = Just shown, measureFits = True, cursorLine = Just line}
        deckIn size = "[[!style]]{theme=dark" <> size <> "}\n\n## One\n\nText.\n\n## Two\n"
        -- The classes of the element around the cards.
        classes view = fmap T.words . join <$> (find view ".slides-preview" >>= traverse (N.attribute "class"))
    withPreview (\place -> inputOf place Preview.WholeDeck 1 (deckIn " size=small")) $ \place view -> do
      settle view
      cs <- classes view
      cs `shouldSatisfy` maybe False (\c -> all (`elem` c) ["slides-theme-dark", "slides-wide", "slides-size-9pt"])
      -- The cursor on the second slide's heading (line 7), or on the first
      -- line, in the first slide.
      for_ [(Preview.CursorSlide, 7, " size=large", "slides-size-12pt"), (Preview.WholeDeck, 7, " size=Large", "slides-size-12pt"), (Preview.CursorSlide, 1, "", "slides-size-11pt"), (Preview.CursorSlide, 1, " size=huge", "slides-size-11pt"), (Preview.WholeDeck, 1, " size=small", "slides-size-9pt")] $ \(shown, line, size, wanted) -> do
        setInput view (inputOf place shown line (deckIn size))
        settle view
        cs' <- classes view
        (size, fmap (filter ("slides-size-" `T.isPrefixOf`)) cs') `shouldBe` (size, Just [wanted])

  it "puts a slide's size of text on its slide, and a box's on the box, and nothing of either on a document" $ do
    let inputOf place shown body = Preview.Input {place, page = Nothing, title = "Deck", body, titled = False, slides = shown, measureFits = True, cursorLine = Just 1}
        deck = "[[!style]]{size=small}\n\n## One {size=large}\n\n[[!div]]{size=normal}\nBoxed.\n[[/div]]\n\n## Two\n\n[[!div]]{size=huge}\nText.\n[[/div]]\n\n## Three {size=14pt}\n\n[[!div]]{size=8pt}\nSmall print.\n[[/div]]\n"
        -- The classes of each element the selector finds.
        classesOf view selector = findAll view selector >>= traverse (fmap (maybe [] T.words) . N.attribute "class")
        sized = filter ("slides-size-" `T.isPrefixOf`)
    withPreview (\place -> inputOf place (Just Preview.WholeDeck) deck) $ \place view -> do
      settle view
      -- The first slide's own size; the second has the deck's, from the
      -- element around the cards.
      map sized <$> classesOf view ".slide" `shouldReturn` [["slides-size-12pt"], [], ["slides-size-14pt"]]
      map sized <$> classesOf view ".slides-preview" `shouldReturn` [["slides-size-9pt"]]
      -- The box of a size it knows has the size's class; the box of one it
      -- does not know, none.
      map sized <$> classesOf view ".slide-body > div" `shouldReturn` [["slides-size-11pt"], [], ["slides-size-8pt"]]
      -- The same text as a document: neither the heading nor the box has a
      -- size, and nothing else does.
      setInput view (inputOf place Nothing deck)
      settle view
      findAll view ".slide" >>= (`shouldBe` 0) . length
      for_ [minBound .. maxBound] $ \s ->
        findAll view ("." <> sizeClass s) >>= (`shouldBe` (s, 0)) . (s,) . length
      map sized <$> classesOf view "h2" `shouldReturn` [[], [], []]

  it "has a rule in the stylesheet for each size of text, its factor that many elevenths, and for a box of it" $ do
    css <- decodeUtf8 <$> BS.readFile "../web/style.css"
    let boxes = fromMaybe "" (find' (".slide-body div:is(" `T.isPrefixOf`) (T.lines css))
        find' p = listToMaybe . filter p
    for_ [minBound .. maxBound] $ \s -> do
      let rule = "." <> sizeClass s <> " {\n  --slide-text-factor: calc(" <> show (sizePoints s) <> " / 11);\n}"
      (s, rule `T.isInfixOf` css) `shouldBe` (s, True)
      (s, ("." <> sizeClass s <> ",") `T.isInfixOf` boxes || ("." <> sizeClass s <> ")") `T.isInfixOf` boxes) `shouldBe` (s, True)

  it "draws the slide of the cursor's line alone, and names that slide and what is shown for the follow of the cursor, in the whole deck too" $ do
    let -- The window of its own: it measures nothing.
        inputOf place shown line body = Preview.Input {place, page = Nothing, title = "Deck", body, titled = False, slides = Just shown, measureFits = False, cursorLine = Just line}
        -- The title's slide (lines 1 to 3), "One" (5 to 7), "Two" (9 to
        -- 11), "Three" (13 to the end).
        deck = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second.", "", "## Three", "", "Third."]
        -- A heading typed on line 7: the line is in a new third slide.
        split = T.replace "First." "## Split" deck
        shownCards view = do
          cards <- findAll view ".slides-preview > .slide-frame"
          shown <- filterM (fmap (maybe True (not . T.isInfixOf "slide-offstage")) . N.attribute "class") cards
          catMaybes <$> traverse (N.attribute "data-slide") shown
        kept view = find view ".slides-preview" >>= maybe (pure (Nothing, Nothing)) (\e -> (,) <$> N.attribute "data-cursor-slide" e <*> N.attribute "data-cursor-shows" e)
    withPreview (\place -> inputOf place Preview.CursorSlide 10 deck) $ \place view -> do
      let at shown line body = setInput view (inputOf place shown line body) >> settle view
      settle view
      shownCards view `shouldReturn` ["3"]
      kept view `shouldReturn` (Just "3", Just "slide")
      at Preview.CursorSlide 1 deck
      shownCards view `shouldReturn` ["1"]
      -- Past the end: the last slide.
      at Preview.CursorSlide 40 deck
      shownCards view `shouldReturn` ["4"]
      kept view `shouldReturn` (Just "4", Just "slide")
      -- The whole deck: every card, the cursor's named.
      at Preview.WholeDeck 6 deck
      shownCards view `shouldReturn` ["1", "2", "3", "4"]
      kept view `shouldReturn` (Just "2", Just "deck")
      -- The same line in a new text: the slide is found in that text.
      at Preview.CursorSlide 7 split
      shownCards view `shouldReturn` ["3"]
      kept view `shouldReturn` (Just "3", Just "slide")

  it "flips through the slides shown alone with its buttons and arrows, and shows the cursor's slide again when told the editor took the focus" $ do
    let inputOf place shown line body = Preview.Input {place, page = Nothing, title = "Deck", body, titled = False, slides = Just shown, measureFits = True, cursorLine = Just line}
        -- The title's slide (lines 1 to 3), "One" (5 to 7), "Two" (9 to
        -- 11), "Three" (13 to the end).
        deck = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second.", "", "## Three", "", "Third."]
        -- The deck without its last slide.
        shorter = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second."]
        shownCards view = do
          cards <- findAll view ".slides-preview > .slide-frame"
          shown <- filterM (fmap (maybe True (not . T.isInfixOf "slide-offstage")) . N.attribute "class") cards
          catMaybes <$> traverse (N.attribute "data-slide") shown
        kept view = find view ".slides-preview" >>= fmap join . traverse (N.attribute "data-cursor-slide")
        disabled view selector = find view selector >>= fmap isJust . maybe (pure Nothing) (N.attribute "disabled")
        back = ".slides-preview-controls .deck-embed-back"
        forward = ".slides-preview-controls .deck-embed-forward"
    -- The cursor in "One", the second slide.
    withPreview (\place -> inputOf place Preview.CursorSlide 6 deck) $ \place view -> do
      let at shown line body = setInput view (inputOf place shown line body) >> settle view
      settle view
      shownCards view `shouldReturn` ["2"]
      textOf view ".slides-preview-controls .deck-embed-position" `shouldReturn` "2 / 4"
      (,) <$> disabled view back <*> disabled view forward `shouldReturn` (False, False)
      -- The box around the cards and the buttons takes the focus, for the
      -- arrows. The buttons are beside the cards' element, not among the
      -- cards, and the slide's number is told as a status.
      (find view ".slides-preview-box" >>= fmap join . traverse (N.attribute "tabindex")) `shouldReturn` Just "0"
      findAll view ".slides-preview > .slides-preview-controls" >>= (`shouldBe` 0) . length
      findAll view ".slides-preview-box > .slides-preview-controls" >>= (`shouldBe` 1) . length
      (find view ".slides-preview-controls .deck-embed-position" >>= fmap join . traverse (N.attribute "role")) `shouldReturn` Just "status"
      -- Two steps on: the last slide, kept in sight, its "after" disabled.
      click view forward >> settle view
      click view forward >> settle view
      shownCards view `shouldReturn` ["4"]
      kept view `shouldReturn` Just "4"
      textOf view ".slides-preview-controls .deck-embed-position" `shouldReturn` "4 / 4"
      (,) <$> disabled view back <*> disabled view forward `shouldReturn` (False, True)
      -- A click on a disabled button does nothing.
      click view forward >> settle view
      shownCards view `shouldReturn` ["4"]
      -- The left arrow, pressed in the preview: back one.
      press view ".slides-preview-box" "ArrowLeft" >> settle view
      shownCards view `shouldReturn` ["3"]
      -- Another key: nothing.
      press view ".slides-preview-box" "ArrowDown" >> settle view
      shownCards view `shouldReturn` ["3"]
      -- An arrow on a button under the slide steps; one on anything
      -- inside a slide is that element's.
      press view forward "ArrowLeft" >> settle view
      shownCards view `shouldReturn` ["2"]
      press view ".slides-preview .slide-frame[data-slide='2'] .slide-body p" "ArrowRight" >> settle view
      shownCards view `shouldReturn` ["2"]
      press view forward "ArrowRight" >> settle view
      shownCards view `shouldReturn` ["3"]
      -- The cursor moved within its slide: the slide browsed to stays.
      at Preview.CursorSlide 7 deck
      shownCards view `shouldReturn` ["3"]
      -- The editor took the focus: the cursor's slide again.
      tell view Preview.FollowCursor >> settle view
      shownCards view `shouldReturn` ["2"]
      kept view `shouldReturn` Just "2"
      -- Browsing again, then the cursor goes to another slide: that slide.
      press view ".slides-preview-box" "ArrowRight" >> settle view
      shownCards view `shouldReturn` ["3"]
      at Preview.CursorSlide 1 deck
      shownCards view `shouldReturn` ["1"]
      (,) <$> disabled view back <*> disabled view forward `shouldReturn` (True, False)
      -- Browsing to the last slide, then a text without it, the cursor in
      -- the same slide: the deck's last slide now.
      click view forward >> settle view
      click view forward >> settle view
      click view forward >> settle view
      shownCards view `shouldReturn` ["4"]
      -- The same buttons, the same nodes, though the deck lost a card: a
      -- button with the focus keeps it.
      buttons <- (,) <$> find view back <*> find view forward
      at Preview.CursorSlide 1 shorter
      shownCards view `shouldReturn` ["3"]
      buttonsNow <- (,) <$> find view back <*> find view forward
      (isJust (fst buttons), isJust (snd buttons), buttonsNow == buttons) `shouldBe` (True, True, True)
      textOf view ".slides-preview-controls .deck-embed-position" `shouldReturn` "3 / 3"
      -- The whole deck: every card, no buttons, and the cursor's slide
      -- kept in sight; back to one slide, the cursor's.
      at Preview.WholeDeck 1 shorter
      shownCards view `shouldReturn` ["1", "2", "3"]
      findAll view ".slides-preview-controls" >>= (`shouldBe` 0) . length
      (find view ".slides-preview-box" >>= fmap join . traverse (N.attribute "tabindex")) `shouldReturn` Nothing
      kept view `shouldReturn` Just "1"
      press view ".slides-preview-box" "ArrowRight" >> settle view
      kept view `shouldReturn` Just "1"
      at Preview.CursorSlide 1 shorter
      shownCards view `shouldReturn` ["1"]

  -- Round 4 of #436's review: the box was told by its class, which a
  -- slide's content can carry too.
  it "steps for an arrow on the preview's own box, not on an element of the slide that carries the box's class" $ do
    let deck = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "[[!div]]{.slides-preview-box}", "Inside.", "[[/div]]", "", "## Two", "", "Second."]
        input place = Preview.Input {place, page = Nothing, title = "Deck", body = deck, titled = False, slides = Just Preview.CursorSlide, measureFits = True, cursorLine = Just 8}
        shownCards view = do
          cards <- findAll view ".slides-preview > .slide-frame"
          shown <- filterM (fmap (maybe True (not . T.isInfixOf "slide-offstage")) . N.attribute "class") cards
          catMaybes <$> traverse (N.attribute "data-slide") shown
        inSlide = ".slides-preview .slide-frame[data-slide='2'] .slides-preview-box"
    withPreview input $ \_ view -> do
      settle view
      shownCards view `shouldReturn` ["2"]
      isJust <$> find view inSlide `shouldReturn` True
      press view inSlide "ArrowRight" >> settle view
      shownCards view `shouldReturn` ["2"]
      -- The preview's own box, the first of the class in the page.
      press view ".slides-preview-box" "ArrowRight" >> settle view
      shownCards view `shouldReturn` ["3"]

-- | The preview mounted on the in-memory DOM, with the input made for a
-- place in the demo's docs space; the body runs with that place and the
-- view.
withPreview :: (Place -> Preview.Input) -> (Place -> View Preview.Query Preview.Input Preview.Output -> IO a) -> IO a
withPreview inputFor body = do
  wiki <- newMemWiki (demoState demoNow)
  let run :: MemWiki MemDOM a -> MemDOM a
      run = runMemWiki wiki
      orPanic = either (panic . show) identity
      slugs = mapMaybe (rightToMaybe . mkSlug)
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  (docs, ps) <- runMemDOM . run $ do
    docs <- orPanic <$> getSpace (slugs ["docs"])
    ps <- orPanic <$> listPages docs.id
    pure (docs, ps)
  let place = Place {context = viewContext router 0, space = docs, pages = ps, path = slugs ["deck"], attachments = [], urls = mempty, downloads = mempty, frames = mempty, people = mempty}
  outcome <- withView run Preview.component (inputFor place) (body place)
  Router.stop router
  pure outcome

-- | The rule of the slide shown alone, and of the slide browsed to.
browsing :: Spec
browsing = describe "Wiki.App.View.Preview's flipping through the slides" $ do
  it "shows the slide browsed to, within the deck, or else the cursor's" $ do
    shownSlide 4 2 Nothing `shouldBe` 2
    shownSlide 4 2 (Just 3) `shouldBe` 3
    shownSlide 4 2 (Just 9) `shouldBe` 4
    shownSlide 4 2 (Just 0) `shouldBe` 1

  it "steps one slide before or after the slide shown, and not past the deck's first or last" $ do
    stepped After 4 2 Nothing `shouldBe` Just 3
    stepped Before 4 2 Nothing `shouldBe` Just 1
    stepped After 4 2 (Just 3) `shouldBe` Just 4
    stepped After 4 2 (Just 4) `shouldBe` Just 4
    stepped Before 4 1 Nothing `shouldBe` Nothing
    stepped After 4 4 Nothing `shouldBe` Nothing
    stepped Before 1 1 Nothing `shouldBe` Nothing
    -- From the slide shown, the deck's last when the deck is shorter.
    stepped Before 3 1 (Just 4) `shouldBe` Just 2

  it "disables the button before at the first slide and the one after at the last, both in a deck of one slide" $ do
    [(canStep Before 4 n, canStep After 4 n) | n <- [1 .. 4]] `shouldBe` [(False, True), (True, True), (True, True), (True, False)]
    (canStep Before 1 1, canStep After 1 1) `shouldBe` (False, False)

  it "has buttons with one slide shown, and none with the whole deck or a deck without slides" $ do
    [hasButtons s n | s <- [Preview.CursorSlide, Preview.WholeDeck], n <- [0, 1, 4]] `shouldBe` [False, True, True, False, False, False]

  it "steps with the left and right arrows alone, pressed on the preview's box or its buttons, not on anything inside a slide nor with a modifier held" $ do
    let key k = Pressed {key = k, modified = False, onPreview = True}
    map (stepOfKey . key) ["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "a"] `shouldBe` [Just Before, Just After, Nothing, Nothing, Nothing, Nothing]
    stepOfKey (key "ArrowRight") {modified = True} `shouldBe` Nothing
    stepOfKey (key "ArrowLeft") {onPreview = False} `shouldBe` Nothing
    stepOfKey (key "ArrowRight") {onPreview = False} `shouldBe` Nothing

  it "keeps the slide browsed to through a new text, the deck's last if it has fewer slides now" $ do
    let alone = Just Preview.CursorSlide
    afterInput alone alone 4 2 2 (Just 3) `shouldBe` Just 3
    afterInput alone alone 2 2 2 (Just 3) `shouldBe` Just 2
    afterInput alone alone 4 2 2 Nothing `shouldBe` Nothing

  it "follows the cursor again when the cursor's slide changes, or the way of showing does, and never in the whole deck" $ do
    let alone = Just Preview.CursorSlide
        whole = Just Preview.WholeDeck
    afterInput alone alone 4 2 3 (Just 4) `shouldBe` Nothing
    afterInput alone whole 4 2 2 (Just 4) `shouldBe` Nothing
    afterInput whole alone 4 2 2 (Just 4) `shouldBe` Nothing
    afterInput alone Nothing 4 2 2 (Just 4) `shouldBe` Nothing
    afterInput whole whole 4 2 2 (Just 4) `shouldBe` Nothing

parsing :: Spec
parsing = describe "Wiki.App.View.Preview's parse of its draft" $ do
  it "keeps its parse of a long deck when only another slide is shown, and parses a new text once" $ do
    let kept = parse longDeck
        typed = longDeck <> "\nOne more line."
    -- The deck parsed, and both texts made, before anything is counted.
    _ <- evaluate (forced kept + T.length typed)
    again <- allocated (forced (reparsed longDeck kept))
    fresh <- allocated (forced (reparsed typed kept))
    -- The same text: the parse kept, which costs next to nothing (a
    -- comparison of the two texts). A new text: one parse, which is what a
    -- move to another slide cost before, and costs over 100 MB natively.
    again `shouldSatisfy` (< 1_000_000)
    fresh `shouldSatisfy` (> 100 * again)
    (forced (reparsed typed kept) > 0) `shouldBe` True

  it "finds the slides' lines, which the cursor's slide is looked up in, in the parse the deck is cut from: no second parse" $ do
    let kept = parse longDeck
    _ <- evaluate (forced kept)
    -- The lines read after the deck: what is left of the work, the parse
    -- done. A parse of its own would cost as much as the parse forced
    -- above, over 100 MB natively.
    whole <- allocated (forced (parse (longDeck <> "\n")))
    lines' <- allocated (length kept.spans)
    length kept.spans `shouldBe` 61
    lines' `shouldSatisfy` (< whole `div` 4)

-- | The bytes allocated in forcing a value: what its work costs, counted
-- rather than timed.
allocated :: Int -> IO Int64
allocated value = do
  setAllocationCounter 0
  _ <- evaluate value
  negate <$> getAllocationCounter

-- | A number that is known only once the deck is cut into slides and the
-- logins it mentions are found: the whole parse, forced.
forced :: Parsed -> Int
forced p = length p.deck.slides + Set.size p.mentioned + T.length p.text

-- | A presentation of sixty slides of a hundred lines, about 300,000
-- characters: paragraphs, a list, a code block and a formula on each, as
-- the browser example's ("Test.Browser.SlideEditor").
longDeck :: Text
longDeck = T.intercalate "\n" (["# Long", ""] <> concatMap slide [1 .. 60 :: Int])
  where
    slide n =
      (<> [""]) . take 99 $
        ["## Slide " <> show n, ""]
          <> para n 0 12
          <> para n 12 12
          <> map ("- " <>) (sentences n 24 10)
          <> ["", "```haskell"]
          <> ["step" <> show i <> " x = x * " <> show n <> " + " <> show i | i <- [0 .. 9 :: Int]]
          <> ["```", ""]
          <> ["$$\\int_0^{" <> show n <> "} x^2 \\, dx = \\frac{" <> show n <> "^3}{3}$$", ""]
          <> concat [para n k 12 | k <- [34, 46 .. 94]]
    para n start count = sentences n start count <> [""]
    sentences n start count = ["Line " <> show k <> " of slide " <> show n <> ": the quick brown fox jumps over the lazy dog." | k <- [start .. start + count - 1 :: Int]]
