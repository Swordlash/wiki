-- | The speaker's notes in a window of their own (WP5.150 of
-- docs/PLAN.md). First the rules, without a view
-- ("Wiki.App.View.SpeakerNotes.Machine"): how a deck is stepped through,
-- the messages on the channel between a presentation and its notes window
-- and how strictly they are read, what a presentation posts after a move
-- and does with what it hears, and the notes window's machine.
--
-- Then the real components on the in-memory DOM ("Test.Harness.MemDom"),
-- over the demo's wiki, at the blog's post "Hello, world" made a
-- presentation with notes. Each is given a 'NotesLink' of the test's in
-- place of the browser's channel: the test keeps what the view posts, and
-- speaks to it as the other window would. "Present" ("Wiki.App.View.Slides")
-- has the button that opens the window and the box relabelled, says where
-- it is, answers a window that asks and moves when one asks it to. The
-- notes window ("Wiki.App.View.SpeakerNotes") shows the number, the title
-- and the notes of the slide the presentation says, the empty text when it
-- has none, and the closed notice, and asks the presentation to move with
-- its buttons and keys.
module Test.SpeakerNotesDom (spec) where

import Control.Exception qualified as Exception
import Control.Monad.IO.Unlift (MonadUnliftIO, withRunInIO)
import Control.Monad.Primitive (PrimMonad)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.UUID (MonadUUID (..))
import Data.Aeson (object, (.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Class (MonadAttributes, MonadBrowserDOM, MonadDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (First, Last, find)
import Test.Harness.MemDom hiding (within)
import Test.Hspec
import Test.QuickCheck (Gen, chooseInt, elements, forAll, listOf, listOf1, oneof, (.&&.), (===))
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), WikiError (..), noUrlOwner)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Backend.Mem.State qualified as MemState
import Wiki.App.Backend.Notifications (MonadNotifications (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.NotesChannel (NotesLink (..))
import Wiki.App.NotesChannel qualified as Channel
import Wiki.App.Route (Route (..), route)
import Wiki.App.Route qualified as R
import Wiki.App.View.Common (Context (..), ViewOutput)
import Wiki.App.View.Slides qualified as Slides
import Wiki.App.View.SpeakerNotes qualified as SpeakerNotes
import Wiki.App.View.SpeakerNotes.Machine
import Wiki.Core.Id (SpaceId (..), UserId (..))
import Wiki.Core.Markdown (parseMarkdown)
import Wiki.Core.Markdown.Ast (Block (Footnotes), Footnote (..))
import Wiki.Core.Page (Page (..), PageSummary)
import Wiki.Core.PageKind (PageKind (..))
import Wiki.Core.Slides (Deck (..), Slide (..), deckOf)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.Vault (KeyId (..))

spec :: Spec
spec = rules >> presenting >> notesWindow

-- | What the test sees of the people looked up by their logins, the one
-- ask that sends the logins of a page's text to the server: the logins of
-- each ask, in order, and whether the asks throw 'Unreachable', as the
-- HTTP backend's do when the wiki cannot be reached. And whether the
-- reads of a page fail as the server not reached ('cutReads').
data Lookups = Lookups
  { asked :: IORef [[Text]]
  , cut :: IORef Bool
  , cutReads :: IORef Bool
  }

newLookups :: IO Lookups
newLookups = Lookups <$> newIORef [] <*> newIORef False <*> newIORef False

-- | The in-memory backend, with its look-ups by login watched
-- ('Lookups'), and nothing answered at once ('atOnce'): every read is the
-- view's own, after it starts.
newtype Watched m a = Watched (ReaderT Lookups m a)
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
  getPage space path = do
    lookups <- Watched ask
    liftIO (readIORef lookups.cutReads) >>= \case
      True -> pure (Left (Unreachable "the network"))
      False -> lift (getPage space path)

instance (MonadWiki m, MonadUnliftIO m) => MonadLoad (Watched m) where
  atOnce _ = pure Nothing
  attempt program = withRunInIO (\run -> Exception.try (run program))

instance (MonadNotifications m, MonadIO m) => MonadNotifications (Watched m) where
  mentionable logins = do
    lookups <- Watched ask
    liftIO (atomicModifyIORef' lookups.asked (\as -> (as <> [logins], ())))
    whenM (liftIO (readIORef lookups.cut)) (liftIO (Exception.throwIO (Unreachable "the network")))
    lift (mentionable logins)

runWatched :: Lookups -> Watched m a -> m a
runWatched lookups (Watched program) = runReaderT program lookups

-- | A deck whose notes mention the demo's editor.
mentioning :: [Text]
mentioning = ["# Deck", "", "[[!notes]]", "Ask @editor.", "[[/notes]]"]

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

-- | A deck shape: one to six slides of one to four steps.
genShape :: Gen Shape
genShape = listOf1 (chooseInt (1, 4)) >>= \s -> pure (take 6 s)

-- | A place, in range or not.
genPlace :: Gen (Int, Int)
genPlace = (,) <$> chooseInt (-2, 8) <*> chooseInt (-2, 6)

rules :: Spec
rules = describe "Wiki.App.View.SpeakerNotes.Machine" $ do
  it "steps through a deck as the keys of Present do: each step, then the next slide's first; back to the step before, or the slide before, whole" $ do
    let shape = [1, 3, 1]
    take 6 (iterate (forward shape) (1, 1)) `shouldBe` [(1, 1), (2, 1), (2, 2), (2, 3), (3, 1), (3, 1)]
    take 6 (iterate (backward shape) (3, 1)) `shouldBe` [(3, 1), (2, 3), (2, 2), (2, 1), (1, 1), (1, 1)]
    goes First shape (2, 2) `shouldBe` (1, 1)
    goes Last shape (1, 1) `shouldBe` (3, 1)
    goes Last [2, 4] (1, 1) `shouldBe` (2, 4)
    -- A deck not loaded yet steps as one slide of one step.
    [goes g [] (1, 1) | g <- [minBound .. maxBound]] `shouldBe` replicate 4 (1, 1)

  it "keeps every move within the deck, and goes back to where it was after a move forward that moved" $
    forAll ((,) <$> genShape <*> genPlace) $ \(shape, place) ->
      let at = within shape place
          inRange (n, k) = n >= 1 && n <= length shape && k >= 1 && k <= stepsAt shape n
          next = forward shape at
       in all inRange [at, next, backward shape at, goes First shape at, goes Last shape at]
            && (next == at || backward shape next == at)

  it "writes each message as a small JSON object with its version, and reads back exactly what it wrote" $ do
    encodeMessage (At 3 2) `shouldSatisfy` (\t -> all (`T.isInfixOf` t) ["\"v\":1", "\"t\":\"at\"", "\"slide\":3", "\"step\":2"])
    let messages = [Hello, Closed, At 1 1, At 12 3] <> map Command [minBound .. maxBound]
    map (decodeMessage . encodeMessage) messages `shouldBe` map Just messages

  it "ignores anything that is not exactly a message of its version: another version, another shape, numbers from 0, text that is not JSON" $ do
    for_
      [ "{\"v\":2,\"t\":\"hello\"}"
      , "{\"t\":\"hello\"}"
      , "{\"v\":\"1\",\"t\":\"hello\"}"
      , "{\"v\":1,\"t\":\"sing\"}"
      , "{\"v\":1}"
      , "{\"v\":1,\"t\":\"at\",\"slide\":0,\"step\":1}"
      , "{\"v\":1,\"t\":\"at\",\"slide\":2}"
      , "{\"v\":1,\"t\":\"at\",\"slide\":2.5,\"step\":1}"
      , "{\"v\":1,\"t\":\"at\",\"slide\":\"2\",\"step\":1}"
      , "{\"v\":1,\"t\":\"go\",\"to\":\"sideways\"}"
      , "{\"v\":1,\"t\":\"go\"}"
      , "[1,2]"
      , "\"hello\""
      , "<b>hello</b>"
      , ""
      ]
      $ \raw -> (raw, decodeMessage raw) `shouldBe` (raw, Nothing)
    -- A field it does not know, which a later version may add, is ignored.
    decodeMessage "{\"v\":1,\"t\":\"at\",\"slide\":2,\"step\":1,\"title\":\"<b>x</b>\"}" `shouldBe` Just (At 2 1)

  it "has a presentation say where it is after a move, and not again where it stays" $ do
    announce Nothing (1, 1) `shouldBe` Just (At 1 1)
    announce (Just (1, 1)) (1, 1) `shouldBe` Nothing
    announce (Just (1, 1)) (2, 1) `shouldBe` Just (At 2 1)
    -- What a presentation hears: a window's question and its moves; the
    -- word of another presentation of the page is not for it.
    map presentationHears [Hello, Command Next, At 2 1, Closed] `shouldBe` [Just WhereAreYou, Just (Move Next), Nothing, Nothing]

  it "names one channel and one window for each page of each wiki" $ do
    notesKey "/" (SpaceId "s1") (slugs ["a", "b"]) `shouldBe` "wiki-speaker-notes:/:s1/a/b"
    notesKey "/" (SpaceId "s1") (slugs ["a", "b"]) `shouldNotBe` notesKey "/" (SpaceId "s2") (slugs ["a", "b"])
    notesKey "/" (SpaceId "s1") [] `shouldNotBe` notesKey "/" (SpaceId "s1") (slugs ["a"])
    -- Two wikis on one origin, under two base paths.
    notesKey "/one/" (SpaceId "s1") (slugs ["a"]) `shouldNotBe` notesKey "/two/" (SpaceId "s1") (slugs ["a"])

  it "has the notes window ask where the presentation is, follow it, say when it has closed and ask again" $ do
    let start = initial (Just "page") :: Model Text
        (m0, e0) = step Joined start
    (m0, e0) `shouldBe` (start, [Post Hello])
    -- Nothing to follow yet: a move asked goes nowhere.
    step (Pressed Next) m0 `shouldBe` (m0, [])
    let (m1, e1) = step (Heard (At 3 2)) m0
    ((m1.at, m1.presenter), e1) `shouldBe` ((Just (3, 2), Following), [])
    -- Another step of the slide keeps the place in the notes; another
    -- slide scrolls them to their top.
    snd (step (Heard (At 3 1)) m1) `shouldBe` []
    snd (step (Heard (At 4 1)) m1) `shouldBe` [ToTop]
    -- The window asks; it moves only when the presentation says so.
    step (Pressed Next) m1 `shouldBe` (m1, [Post (Command Next)])
    step (Pressed First) m1 `shouldBe` (m1, [Post (Command First)])
    -- Another window's words are not for it.
    step (Heard Hello) m1 `shouldBe` (m1, [])
    step (Heard (Command Previous)) m1 `shouldBe` (m1, [])
    -- Closed: the last place is kept, and the window asks whether another
    -- presentation of the page is still there.
    let (m2, e2) = step (Heard Closed) m1
    ((m2.at, m2.presenter), e2) `shouldBe` ((Just (3, 2), Gone), [Post Hello])
    step (Pressed Next) m2 `shouldBe` (m2, [])
    -- Present opened again: followed again.
    let m3 = fst (step (Heard (At 1 1)) m2)
    (m3.at, m3.presenter) `shouldBe` (Just (1, 1), Following)
    -- Sent to another page: the presentation and the page are forgotten,
    -- the page's addresses let go, and the new page is read.
    let (m4, e4) = step Elsewhere m3
    ((m4.at, m4.presenter, m4.page), e4) `shouldBe` ((Nothing, Waiting, Nothing), [Release, Fetch 1])

  it "follows the last presentation heard, and posts only what a move asked for, whatever comes in between" $
    forAll (listOf genEvent) $ \events ->
      let run' (m, sent) e = let (m', es) = step e m in (m', sent <> es)
          (final, posted) = foldl' run' (initial (Just ()), []) events
          lastAt = lastMay [(n, k) | Heard (At n k) <- events]
       in (final.at === lastAt)
            .&&. (all (`elem` (ToTop : Post Hello : map (Post . Command) [minBound .. maxBound])) posted === True)

  it "reads a page again while showing the last read, and shows a read only if no later one was wanted" $ do
    let m0 = initial (Just "first") :: Model Text
        (m1, e1) = step Reread m0
    e1 `shouldBe` [Fetch 1]
    m1.page `shouldBe` Just "first"
    -- Wanted again while the first read is out: no second read yet.
    let (m2, e2) = step Reread m1
    e2 `shouldBe` []
    -- The first read answers: it is dropped, older than what is wanted,
    -- and the read wanted goes out.
    let (m3, e3) = step (Answered 1 "slow") m2
    e3 `shouldBe` [Drop 1, Fetch 2]
    m3.page `shouldBe` Just "first"
    let (m4, e4) = step (Answered 2 "second") m3
    e4 `shouldBe` [Adopt 2]
    m4.page `shouldBe` Just "second"
    -- A failed page tried again shows nothing until the read answers.
    let (m5, e5) = step Retried m4
    (m5.page, e5) `shouldBe` (Nothing, [Fetch 3])

  it "does not show page A's first read after a move from A to B and back to A" $ do
    let m0 = initial Nothing :: Model Text
        (m1, e1) = step Reread m0
    e1 `shouldBe` [Fetch 1]
    -- To B, back to A, while A's first read is out: no read until it
    -- answers.
    let (m2, e2) = step Elsewhere m1
        (m3, e3) = step Elsewhere m2
    -- Each change of page lets go of the page shown and of the read out,
    -- which still answers under its number.
    (e2, e3) `shouldBe` ([Release], [Release])
    -- A's first read answers with an equal page: still another reading,
    -- so it is dropped, and A is read again.
    let (m4, e4) = step (Answered 1 "A, as first read") m3
    e4 `shouldBe` [Drop 1, Fetch 2]
    m4.page `shouldBe` Nothing
    let (m5, e5) = step (Answered 2 "A") m4
    (m5.page, e5) `shouldBe` (Just "A", [Adopt 2])

  it "lets go of the page shown when the window shows another page, in the step that changes it" $ do
    let m0 = initial (Just "A") :: Model Text
        (m1, e1) = step Elsewhere m0
    (m1.page, e1) `shouldBe` (Nothing, [Release, Fetch 1])
    let (m2, e2) = step (Answered 1 "B") m1
    (m2.page, e2) `shouldBe` (Just "B", [Adopt 1])

  it "copies into a slide's notes the definitions of the footnotes they refer to, each keeping its number" $ do
    let text =
          T.unlines
            [ "## One"
            , ""
            , "Body.[^b]"
            , ""
            , "[[!notes]]"
            , "Notes.[^a] And.[^c]"
            , "[[/notes]]"
            , ""
            , "[^a]: First."
            , "[^b]: Second."
            , "[^c]: Third."
            ]
        numbers = \case
          Footnotes fs -> Just [k | Footnote k _ _ <- fs]
          _ -> Nothing
    case parseMarkdown text of
      Left e -> expectationFailure ("not parsed: " <> show e)
      Right blocks ->
        map (mapMaybe numbers . (\sl -> sl.notes)) (withNotesFootnotes (deckOf blocks)).slides `shouldBe` [[[1], [3]]]

  it "finds a definition the deck put in a box of a later step, where the body refers to it after a pause" $ do
    let text =
          T.unlines
            [ "## One"
            , ""
            , "First."
            , ""
            , "[[!pause]]"
            , ""
            , "Later.[^a]"
            , ""
            , "[[!notes]]"
            , "Notes.[^a]"
            , "[[/notes]]"
            , ""
            , "[^a]: Shown with the second step."
            ]
        numbers = \case
          Footnotes fs -> Just [k | Footnote k _ _ <- fs]
          _ -> Nothing
    case parseMarkdown text of
      Left e -> expectationFailure ("not parsed: " <> show e)
      Right blocks -> do
        let deck' = deckOf blocks
        -- The definitions are not among the body's own blocks, but inside
        -- the box of the step they are shown from.
        map (mapMaybe numbers . (\sl -> sl.body)) deck'.slides `shouldBe` [[]]
        map (mapMaybe numbers . (\sl -> sl.notes)) (withNotesFootnotes deck').slides `shouldBe` [[[1]]]

  it "copies into a slide's notes the definitions of the footnotes its title refers to" $ do
    let text =
          T.unlines
            [ "## One[^a]"
            , ""
            , "Body."
            , ""
            , "## Two"
            , ""
            , "Body."
            , ""
            , "[^a]: In the title."
            ]
        numbers = \case
          Footnotes fs -> Just [k | Footnote k _ _ <- fs]
          _ -> Nothing
    case parseMarkdown text of
      Left e -> expectationFailure ("not parsed: " <> show e)
      Right blocks ->
        map (mapMaybe numbers . (\sl -> sl.notes)) (withNotesFootnotes (deckOf blocks)).slides `shouldBe` [[[1]], []]

  it "copies the definitions that the copied definitions refer to, and theirs, once each" $ do
    let text =
          T.unlines
            [ "## One"
            , ""
            , "Body."
            , ""
            , "[[!notes]]"
            , "Notes.[^a]"
            , "[[/notes]]"
            , ""
            , "## Two"
            , ""
            , "Body."
            , ""
            , "[^a]: First, after the second.[^b]"
            , "[^b]: Second, after the first.[^a]"
            ]
        numbers = \case
          Footnotes fs -> Just [k | Footnote k _ _ <- fs]
          _ -> Nothing
    case parseMarkdown text of
      Left e -> expectationFailure ("not parsed: " <> show e)
      Right blocks ->
        map (mapMaybe numbers . (\sl -> sl.notes)) (withNotesFootnotes (deckOf blocks)).slides `shouldBe` [[[1, 2]], []]

  it "has one read out at a time, settles each read once, and shows the read of the last reading wanted, in any order of wants and answers" $
    forAll (listOf genRead) $ \acts ->
      let outcome = simulate acts
       in (outcome.broken === [])
            .&&. (sort outcome.settled === sort outcome.fetched)
            .&&. (outcome.final.page === (if outcome.wants == 0 then Nothing else Just outcome.wants))
            .&&. (outcome.final.out === Nothing)
  where
    genEvent :: Gen (Event ())
    genEvent =
      oneof
        [ pure Joined
        , Heard <$> elements [Hello, Closed, Command Next]
        , Heard <$> (At <$> chooseInt (1, 9) <*> chooseInt (1, 4))
        , Pressed <$> elements [minBound .. maxBound]
        ]
    genRead :: Gen ReadAct
    genRead = elements [Want Elsewhere, Want Reread, Want Retried, Answer]

-- | What happens to the notes window's reads in 'simulate': a new reading
-- wanted, or the server answering the read out, if one is.
data ReadAct = Want (Event Int) | Answer
  deriving stock (Show)

-- | What 'simulate' saw: the reads asked, the reads settled (adopted or
-- dropped), what broke the rules (a read asked while one was out, a read
-- settled that was not the one answered), the readings wanted, and the
-- model once every read out has answered.
data Simulated = Simulated
  { fetched :: [Int]
  , settled :: [Int]
  , broken :: [Text]
  , wants :: Int
  , final :: Model Int
  }

-- | Run the notes window's machine through some wants and answers, with a
-- server that answers a read with the number of readings wanted when the
-- read was asked: the page as it is then. Every read out answers at the
-- end.
simulate :: [ReadAct] -> Simulated
simulate acts = finish (foldl' act begin acts)
  where
    begin = (Simulated {fetched = [], settled = [], broken = [], wants = 0, final = initial Nothing}, Nothing, Map.empty)
    act (sim, out, asked) = \case
      Want e -> effects (sim {wants = sim.wants + 1}) out asked (step e sim.final)
      Answer -> case out of
        Nothing -> (sim, out, asked)
        Just n -> answerRead sim n asked
    answerRead sim n asked =
      let page = Map.findWithDefault (-1) n asked
          (sim', out', asked') = effects sim Nothing asked (step (Answered n page) sim.final)
          settledHere = drop (length sim.settled) sim'.settled
       in (sim' {broken = sim'.broken <> ["settled " <> show settledHere <> " for read " <> show n | settledHere /= [n]]}, out', asked')
    effects sim out asked (model, es) = foldl' effect (sim {final = model}, out, asked) es
    effect (sim, out, asked) = \case
      Fetch n -> (sim {fetched = sim.fetched <> [n], broken = sim.broken <> ["read " <> show n <> " asked while " <> show out <> " was out" | isJust out]}, Just n, Map.insert n sim.wants asked)
      Adopt n -> (sim {settled = sim.settled <> [n]}, out, asked)
      Drop n -> (sim {settled = sim.settled <> [n]}, out, asked)
      Post _ -> (sim, out, asked)
      ToTop -> (sim, out, asked)
      Release -> (sim, out, asked)
    finish (sim, out, asked) = case out of
      Nothing -> sim
      Just n -> finish (answerRead sim n asked)

-- | The other window, as the view under test hears it: the handler the
-- view joined the channel with, while it is joined, what it posted, the
-- oldest first, and the windows it opened.
data Wire = Wire
  { handler :: IORef (Maybe (Text -> IO ()))
  , posted :: IORef [Text]
  , joins :: IORef [(Text, Text)]
  , opened :: IORef [(Text, Text)]
  , blocking :: IORef Bool
  -- ^ Whether the browser blocks the windows the view opens.
  , detached :: IORef Int
  -- ^ How many times the view forgot the window that opened it.
  , away :: IORef [Text]
  -- ^ The addresses the view opened in a new tab, in order.
  }

newWire :: IO Wire
newWire = Wire <$> newIORef Nothing <*> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef False <*> newIORef 0 <*> newIORef []

linkOf :: Wire -> NotesLink
linkOf wire =
  NotesLink
    { join = \name farewell heard -> do
        atomicModifyIORef' wire.joins (\js -> (js <> [(name, farewell)], ()))
        atomicModifyIORef' wire.handler (const (Just heard, ()))
        pure
          Channel.Joined
            { Channel.post = \t -> atomicModifyIORef' wire.posted (\ps -> (ps <> [t], ()))
            , Channel.leave = atomicModifyIORef' wire.handler (const (Nothing, ()))
            }
    , openWindow = \address name -> do
        atomicModifyIORef' wire.opened (\os -> (os <> [(address, name)], ()))
        not <$> readIORef wire.blocking
    , detach = atomicModifyIORef' wire.detached (\n -> (n + 1, ()))
    , openAway = \address -> atomicModifyIORef' wire.away (\as -> (as <> [address], ()))
    }

-- | What the view posted, read as messages, and forgotten.
takePosted :: Wire -> IO [Maybe Message]
takePosted wire = map decodeMessage <$> atomicModifyIORef' wire.posted ([],)

-- | Speak to the view as the other window would.
say :: Wire -> Text -> IO ()
say wire raw =
  readIORef wire.handler >>= \case
    Nothing -> expectationFailure "the view is not on the channel"
    Just heard -> heard raw

-- | A deck with notes: a title slide with notes, a slide of two steps
-- with notes, which refer to a footnote, and a slide with none.
deck :: [Text]
deck =
  [ "# Deck"
  , ""
  , "[[!notes]]"
  , "Welcome everyone. Read [the guide](https://example.com/guide) and [the post](/s/blog/p/hello-world/)."
  , "[[/notes]]"
  , ""
  , "## One"
  , ""
  , "First."
  , ""
  , "[[!pause]]"
  , ""
  , "More."
  , ""
  , "[[!notes]]"
  , "Say *one* thing.[^date]"
  , "[[/notes]]"
  , ""
  , "## Two, [and more](https://example.com/two)"
  , ""
  , "Second."
  , ""
  , "[^date]: Note the date."
  ]

-- | What the views are given: the blog's post "Hello, world", saved as
-- 'deck', for the demo's administrator; the space marked encrypted when
-- asked.
data Over = Over
  { wiki :: IORef MemState
  , context :: Context
  , space :: Space
  , pages :: [PageSummary]
  , router :: Router.Router Route
  }

withDeck :: Bool -> (Over -> IO a) -> IO a
withDeck = withDeckOf deck

-- | 'withDeck' with the page's text given.
withDeckOf :: [Text] -> Bool -> (Over -> IO a) -> IO a
withDeckOf text encrypted body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  let run :: MemWiki MemDOM a -> MemDOM a
      run = runMemWiki wiki
      orPanic = either (panic . show) identity
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  (me, spaces, blog, ps) <- runMemDOM . run $ do
    me <- session
    spaces <- listSpaces
    blog <- orPanic <$> getSpace (slugs ["blog"])
    post <- orPanic <$> getPage blog.id (slugs ["hello-world"])
    made <- orPanic <$> setPageKind post.id Presentation
    void (orPanic <$> savePage made.id made.updatedAt "Deck" (T.unlines text))
    ps <- orPanic <$> listPages blog.id
    pure (me, spaces, blog, ps)
  let space = if encrypted then blog {encryption = Just (KeyId "key-1")} else blog
  outcome <- body Over {wiki, context = viewContextAs router me spaces 0, space, pages = ps, router}
  Router.stop router
  pure outcome

-- | "Present" at a slide, its wire, and the view, once it is quiet.
withPresenting :: Int -> (Wire -> View (Const Void) Slides.Input ViewOutput -> IO a) -> IO a
withPresenting at body = withPresentingOver (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) at 1) (const body)

-- | 'withPresenting' at a route, with what the view was given: the
-- router, whose address shows the route, as the shell's does when it
-- shows the slides.
withPresentingOver :: Route -> (Over -> Wire -> View (Const Void) Slides.Input ViewOutput -> IO a) -> IO a
withPresentingOver shown body = withDeck False $ \over -> do
  wire <- newWire
  Router.redirect over.router shown
  let at = case shown of
        PageSlides _ _ n _ -> n
        _ -> 1
      input = Slides.Input {context = over.context, space = over.space, pages = over.pages, path = slugs ["hello-world"], slide = at, step = 1, link = linkOf wire, route = shown}
  withView (runMemWiki over.wiki) Slides.component input $ \view -> do
    settle view
    body over wire view

presenting :: Spec
presenting = describe "Wiki.App.View.Slides, with its notes window, on the in-memory DOM" $ do
  it "has a button that opens the notes window, and the notes box under the slide named for what it does" $
    withPresenting 1 $ \wire view -> do
      textOf view ".slides-controls .slides-notes-toggle" `shouldReturn` "Notes under the slide"
      element view ".slides-controls .slides-notes-toggle" >>= N.attribute "title" >>= (`shouldSatisfy` maybe False (T.isInfixOf "under the slide"))
      textOf view ".slides-controls .slides-notes-window" `shouldReturn` "Notes window"
      element view ".slides-controls .slides-notes-window" >>= N.attribute "title" >>= (`shouldSatisfy` maybe False (T.isInfixOf "another screen"))
      click view ".slides-notes-window"
      settle view
      readIORef wire.opened >>= \case
        [(address, name)] -> do
          address `shouldSatisfy` T.isSuffixOf "/s/blog/p/hello-world/slides/?notes"
          -- The window's key is the channel's name: the page's, under the
          -- wiki's own address.
          name `shouldSatisfy` T.isPrefixOf "wiki-speaker-notes:/:"
          map fst <$> readIORef wire.joins `shouldReturn` [name]
        other -> expectationFailure ("opened " <> show other)
      -- The box still opens the notes under the slide.
      click view ".slides-notes-toggle"
      settle view
      element view ".slides-view" >>= N.attribute "class" >>= (`shouldSatisfy` maybe False (T.isInfixOf "notes-open"))

  it "joins the page's channel, says where it is, answers a window that asks, and moves as a window asks, by its own keys' rule" $
    withPresenting 1 $ \wire view -> do
      readIORef wire.joins >>= \case
        [(name, farewell)] -> do
          name `shouldSatisfy` T.isPrefixOf "wiki-speaker-notes:/:"
          decodeMessage farewell `shouldBe` Just Closed
        other -> expectationFailure ("joined " <> show other)
      takePosted wire `shouldReturn` [Just (At 1 1)]
      -- A window opens, and asks.
      say wire (encodeMessage Hello)
      settle view
      takePosted wire `shouldReturn` [Just (At 1 1)]
      -- It asks for the next step: the next slide, the first of its two
      -- steps; then its second; then the third slide.
      for_ [(2, 1), (2, 2), (3, 1)] $ \(n, k) -> do
        say wire (encodeMessage (Command Next))
        settle view
        textOf view ".slides-position" `shouldReturn` (show n <> " / 3")
        takePosted wire `shouldReturn` [Just (At n k)]
      -- At the end: no move, and nothing said again.
      say wire (encodeMessage (Command Next))
      settle view
      takePosted wire `shouldReturn` []
      say wire (encodeMessage (Command Previous))
      settle view
      takePosted wire `shouldReturn` [Just (At 2 2)]
      say wire (encodeMessage (Command First))
      settle view
      takePosted wire `shouldReturn` [Just (At 1 1)]
      say wire (encodeMessage (Command Last))
      settle view
      takePosted wire `shouldReturn` [Just (At 3 1)]
      -- Another presentation's word, and what is not a message, move
      -- nothing.
      for_ [encodeMessage (At 1 1), encodeMessage Closed, "{\"v\":2,\"t\":\"go\",\"to\":\"first\"}", "first"] $ \raw -> do
        say wire raw
        settle view
      textOf view ".slides-position" `shouldReturn` "3 / 3"
      takePosted wire `shouldReturn` []

  it "offers the notes as a link when the browser blocks the window" $
    withPresenting 1 $ \wire view -> do
      atomicModifyIORef' wire.blocking (const (True, ()))
      present view ".slides-notes-blocked" `shouldReturn` False
      click view ".slides-notes-window"
      settle view
      textOf view ".slides-notes-blocked" >>= (`shouldSatisfy` T.isInfixOf "blocked the notes window")
      offered <- element view ".slides-notes-blocked a"
      N.attribute "href" offered >>= (`shouldSatisfy` maybe False (T.isSuffixOf "/s/blog/p/hello-world/slides/?notes"))
      N.attribute "target" offered `shouldReturn` Just "_blank"
      -- A window opens on the next click: the notice goes.
      atomicModifyIORef' wire.blocking (const (False, ()))
      click view ".slides-notes-window"
      settle view
      present view ".slides-notes-blocked" `shouldReturn` False

  it "does not move, nor write the address, for a move asked after the reader left the slides" $
    withPresentingOver (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1) $ \over wire view -> do
      void (takePosted wire)
      -- The reader followed "Back to page": the address shows the page,
      -- and the shell has not yet told this view.
      let page = R.Page (slugs ["blog"]) (slugs ["hello-world"])
      Router.redirect over.router page
      say wire (encodeMessage (Command Next))
      settle view
      Router.current over.router `shouldReturn` page
      textOf view ".slides-position" `shouldReturn` "1 / 3"
      takePosted wire `shouldReturn` []
      -- Back on the slides, a move is made again.
      Router.redirect over.router (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1)
      say wire (encodeMessage (Command Next))
      settle view
      textOf view ".slides-position" `shouldReturn` "2 / 3"
      Router.current over.router `shouldReturn` PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 2 1

  it "moves at an old address of the page, with the home page's slug first, and writes the page's address as it is now" $
    withPresentingOver (PageSlides (slugs ["blog"]) (slugs ["welcome", "hello-world"]) 1 1) $ \over wire view -> do
      void (takePosted wire)
      -- By its own key.
      pressNode view.container "ArrowRight"
      settle view
      textOf view ".slides-position" `shouldReturn` "2 / 3"
      Router.current over.router `shouldReturn` PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 2 1
      takePosted wire `shouldReturn` [Just (At 2 1)]
      -- As the notes window asks, before the shell has passed the new
      -- route on.
      say wire (encodeMessage (Command Next))
      settle view
      Router.current over.router `shouldReturn` PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 2 2
      takePosted wire `shouldReturn` [Just (At 2 2)]

  it "forgets that the browser blocked the notes window when it shows another page" $
    withPresentingOver (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1) $ \over wire view -> do
      let shown = PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1
          inputAt path = Slides.Input {context = over.context, space = over.space, pages = over.pages, path, slide = 1, step = 1, link = linkOf wire, route = shown}
      atomicModifyIORef' wire.blocking (const (True, ()))
      click view ".slides-notes-window"
      settle view
      present view ".slides-notes-blocked" `shouldReturn` True
      -- Another page, then this one again: the notice, which linked to
      -- the notes of the page left, is gone.
      setInput view (inputAt (slugs ["elsewhere"]))
      settle view
      setInput view (inputAt (slugs ["hello-world"]))
      settle view
      textOf view ".slides-position" `shouldReturn` "1 / 3"
      present view ".slides-notes-blocked" `shouldReturn` False

  it "says that the presentation closed when the page, read again, is no longer one, and where it is once it is one again" $
    withPresentingOver (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1) $ \over wire view -> do
      let shown = PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1
          inputAt revision = Slides.Input {context = (over.context :: Context) {revision}, space = over.space, pages = over.pages, path = slugs ["hello-world"], slide = 1, step = 1, link = linkOf wire, route = shown}
          kind k = runMemDOM . runMemWiki over.wiki $ do
            post <- either (panic . show) identity <$> getPage over.space.id (slugs ["hello-world"])
            void (either (panic . show) identity <$> setPageKind post.id k)
      takePosted wire `shouldReturn` [Just (At 1 1)]
      kind Document
      setInput view (inputAt 1)
      settle view
      takePosted wire `shouldReturn` [Just Closed]
      kind Presentation
      setInput view (inputAt 2)
      settle view
      takePosted wire `shouldReturn` [Just (At 1 1)]

  it "looks up the people a page mentions among its space's readers when the space was encrypted after the view was given it" $
    withDeckOf mentioning False $ \over -> do
      lookups <- newLookups
      let read' = runMemDOM (runMemWiki over.wiki (runWatched lookups (Slides.fetch noUrlOwner over.space (slugs ["hello-world"]))))
          peopleOf = \case
            Slides.Ready _ _ _ people -> Map.keys people
            _ -> ["not read"]
      -- Plain, as the view was given it: the login is looked up, and found.
      peopleOf <$> read' `shouldReturn` ["editor"]
      readIORef lookups.asked `shouldReturn` [["editor"]]
      -- Encrypted since, while the view still holds the plain space: no
      -- login goes out, and the readers' list has no one.
      atomicModifyIORef' over.wiki (\st -> (st {MemState.spaces = Map.adjust (\x -> x {encryption = Just (KeyId "key-1")}) over.space.id st.spaces}, ()))
      peopleOf <$> read' `shouldReturn` []
      readIORef lookups.asked `shouldReturn` [["editor"]]

  it "says that it closed when it closes, and leaves the channel" $ do
    wire <- withPresenting 2 $ \wire _ -> do
      takePosted wire `shouldReturn` [Just (At 2 1)]
      pure wire
    takePosted wire `shouldReturn` [Just Closed]
    isNothing <$> readIORef wire.handler `shouldReturn` True

-- | The notes window, its wire, and the view, once it is quiet; the space
-- marked encrypted when asked.
withNotes :: Bool -> (Wire -> View (Const Void) SpeakerNotes.Input ViewOutput -> IO a) -> IO a
withNotes = withNotesOf deck

-- | 'withNotes' over a page of this text.
withNotesOf :: [Text] -> Bool -> (Wire -> View (Const Void) SpeakerNotes.Input ViewOutput -> IO a) -> IO a
withNotesOf text encrypted body = withDeckOf text encrypted $ \over -> do
  wire <- newWire
  let input = SpeakerNotes.Input {context = over.context, space = over.space, pages = over.pages, path = slugs ["hello-world"], link = linkOf wire}
  withView (runMemWiki over.wiki) SpeakerNotes.component input $ \view -> do
    settle view
    body wire view

-- | Whether the view has an element the selector finds.
present :: View q i o -> Text -> IO Bool
present view selector = isJust <$> find view selector

notesWindow :: Spec
notesWindow = describe "Wiki.App.View.SpeakerNotes, on the in-memory DOM" $ do
  it "asks where the presentation is, and waits for it, with no slide shown" $
    withNotes False $ \wire view -> do
      takePosted wire `shouldReturn` [Just Hello]
      -- It forgot the window that opened it, which it speaks to on the
      -- channel alone.
      readIORef wire.detached `shouldReturn` 1
      textOf view ".speaker-notes-page" `shouldReturn` "Deck"
      textOf view ".speaker-notes-status" >>= (`shouldSatisfy` T.isInfixOf "Waiting for the presentation")
      present view ".speaker-notes-slide" `shouldReturn` False
      -- Its buttons ask for nothing while there is nothing to follow, and
      -- say so.
      element view ".speaker-notes-next" >>= N.attribute "aria-disabled" >>= (`shouldBe` Just "true")
      click view ".speaker-notes-next"
      settle view
      takePosted wire `shouldReturn` []

  it "shows the number, the title and the notes of the slide the presentation says, and the empty text for a slide with none" $
    withNotes False $ \wire view -> do
      say wire (encodeMessage (At 2 2))
      settle view
      present view ".speaker-notes-status" `shouldReturn` False
      textOf view ".speaker-notes-number" `shouldReturn` "Slide 2 / 3"
      textOf view ".speaker-notes-title" `shouldReturn` "One"
      -- The title is the slide's own heading, in a box that is not one.
      present view "div.speaker-notes-slide > .speaker-notes-title > h2" `shouldReturn` True
      textOf view ".speaker-notes-step" `shouldReturn` "Step 2 / 2"
      -- Rendered as the page renders them.
      textOf view ".speaker-notes-text em" `shouldReturn` "one"
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Say one thing.")
      -- The footnote the notes refer to, whose definition the deck puts in
      -- the slide's body, which the window does not show.
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Note the date.")
      say wire (encodeMessage (At 3 1))
      settle view
      textOf view ".speaker-notes-number" `shouldReturn` "Slide 3 / 3"
      textOf view ".speaker-notes-empty" `shouldReturn` "No notes for this slide"
      present view ".speaker-notes-text" `shouldReturn` False
      textOf view ".speaker-notes-step" `shouldReturn` ""
      -- A place past the deck's end (a deck the presentation read before
      -- an edit) is brought within this window's deck.
      say wire (encodeMessage (At 9 4))
      settle view
      textOf view ".speaker-notes-number" `shouldReturn` "Slide 3 / 3"

  it "asks the presentation to move with its buttons and its keys, and does not move by itself" $
    withNotes False $ \wire view -> do
      say wire (encodeMessage (At 1 1))
      settle view
      void (takePosted wire)
      -- Both buttons, while a presentation is followed: whether a move
      -- moves anything is the presentation's to say, whose deck may
      -- differ from this window's.
      element view ".speaker-notes-previous" >>= N.attribute "aria-disabled" >>= (`shouldBe` Just "false")
      element view ".speaker-notes-next" >>= N.attribute "aria-disabled" >>= (`shouldBe` Just "false")
      click view ".speaker-notes-previous"
      settle view
      takePosted wire `shouldReturn` [Just (Command Previous)]
      click view ".speaker-notes-next"
      settle view
      takePosted wire `shouldReturn` [Just (Command Next)]
      textOf view ".speaker-notes-number" `shouldReturn` "Slide 1 / 3"
      for_ [("ArrowRight", Next), (" ", Next), ("PageDown", Next), ("ArrowLeft", Previous), ("PageUp", Previous), ("Home", First), ("End", Last)] $ \(key, go) -> do
        press view ".speaker-notes" key
        settle view
        takePosted wire >>= \p -> (key, p) `shouldBe` (key, [Just (Command go)])
      -- The keys of "Present" that do not move it do nothing here, nor
      -- does Space on a button, which presses it, nor a key with Ctrl.
      for_ ["n", "o", "f", "Escape", "x"] $ \key -> do
        press view ".speaker-notes" key
        settle view
      press view ".speaker-notes-next" " "
      pressWith [Ctrl] view ".speaker-notes" "ArrowRight"
      settle view
      takePosted wire `shouldReturn` []
      -- Heard at the window: a key pressed outside the notes' element
      -- (the focus on the page's body, once the element that had it is
      -- gone) moves the presentation too.
      pressNode view.container "ArrowRight"
      settle view
      takePosted wire `shouldReturn` [Just (Command Next)]

  it "takes the moving keys from the browser only while it follows a presentation, so that they scroll the notes otherwise" $
    withNotes False $ \wire view -> do
      let taken key = do
            notes <- element view ".speaker-notes"
            outcome <- N.dispatchOutcome "keydown" (object ["key" .= (key :: Text)]) notes
            settle view
            pure outcome.defaultPrevented
          keys = ["ArrowRight", "ArrowLeft", "ArrowDown", " ", "PageDown", "PageUp", "Home", "End"]
      void (takePosted wire)
      -- Waiting for a presentation.
      for_ keys $ \key -> (key,) <$> taken key `shouldReturn` (key, False)
      takePosted wire `shouldReturn` []
      say wire (encodeMessage (At 1 1))
      settle view
      for_ keys $ \key -> (key,) <$> taken key `shouldReturn` (key, True)
      void (takePosted wire)
      say wire (encodeMessage Closed)
      settle view
      void (takePosted wire)
      for_ keys $ \key -> (key,) <$> taken key `shouldReturn` (key, False)
      takePosted wire `shouldReturn` []

  it "opens the links of the notes to pages and to other sites in a new tab, and follows a link to a footnote in place" $
    withNotes False $ \wire view -> do
      say wire (encodeMessage (At 1 1))
      settle view
      links <- findAll view ".speaker-notes-text a"
      hrefs <- traverse (N.attribute "href") links
      hrefs `shouldBe` [Just "https://example.com/guide", Just "/s/blog/p/hello-world/"]
      traverse_ clickNode links
      settle view
      readIORef wire.away `shouldReturn` ["https://example.com/guide", "/s/blog/p/hello-world/"]
      -- The notes of the next slide refer to a footnote, whose
      -- definition they show: its link stays in the window.
      say wire (encodeMessage (At 2 1))
      settle view
      element view ".speaker-notes-text sup a" >>= clickNode
      settle view
      readIORef wire.away `shouldReturn` ["https://example.com/guide", "/s/blog/p/hello-world/"]

  it "shows the footnote a slide's title refers to, on a slide with no notes" $
    withNotesOf ["## One[^a]", "", "Body.", "", "## Two", "", "Body.", "", "[^a]: In the title."] False $ \wire view -> do
      say wire (encodeMessage (At 1 1))
      settle view
      textOf view ".speaker-notes-title" >>= (`shouldSatisfy` T.isPrefixOf "One")
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "In the title.")
      -- The slide after, with neither notes nor a footnote.
      say wire (encodeMessage (At 2 1))
      settle view
      present view ".speaker-notes-text" `shouldReturn` False
      textOf view ".speaker-notes-empty" `shouldReturn` "No notes for this slide"

  -- The read of the page fails (until #440 this example failed the read
  -- through the lookup of the people the deck mentions, whose failure
  -- failed the whole read; a failed lookup no longer does).
  it "shows a read that could not reach the wiki as failed, and reads again when asked" $
    withDeckOf mentioning False $ \over -> do
      lookups <- newLookups
      writeIORef lookups.cutReads True
      wire <- newWire
      let input = SpeakerNotes.Input {context = over.context, space = over.space, pages = over.pages, path = slugs ["hello-world"], link = linkOf wire}
      withView (\program -> runMemWiki over.wiki (runWatched lookups program)) SpeakerNotes.component input $ \view -> do
        settle view
        present view ".error-unreachable" `shouldReturn` True
        writeIORef lookups.cutReads False
        click view ".error-unreachable .retry"
        settle view
        present view ".error-unreachable" `shouldReturn` False
        textOf view ".speaker-notes-page" `shouldReturn` "Deck"
        readIORef lookups.asked `shouldReturn` [["editor"]]

  -- Codex's fifth round on #440: a deck read is shown though the people it
  -- mentions could not be looked up: the mention is shown as written.
  it "shows a deck read though the people it mentions could not be looked up" $
    withDeckOf mentioning False $ \over -> do
      lookups <- newLookups
      writeIORef lookups.cut True
      wire <- newWire
      let input = SpeakerNotes.Input {context = over.context, space = over.space, pages = over.pages, path = slugs ["hello-world"], link = linkOf wire}
      withView (\program -> runMemWiki over.wiki (runWatched lookups program)) SpeakerNotes.component input $ \view -> do
        settle view
        present view ".error-unreachable" `shouldReturn` False
        textOf view ".speaker-notes-page" `shouldReturn` "Deck"
        present view "a.mention" `shouldReturn` False
        readIORef lookups.asked `shouldReturn` [["editor"]]

  it "opens a link in the slide's title in a new tab, as one in the notes" $
    withNotes False $ \wire view -> do
      say wire (encodeMessage (At 3 1))
      settle view
      element view ".speaker-notes-title a" >>= clickNode
      settle view
      readIORef wire.away `shouldReturn` ["https://example.com/two"]

  it "says when the presentation has closed, keeps the notes it showed last, and follows again when Present opens again" $
    withNotes False $ \wire view -> do
      say wire (encodeMessage (At 2 1))
      settle view
      void (takePosted wire)
      say wire (encodeMessage Closed)
      settle view
      textOf view ".speaker-notes-status" >>= (`shouldSatisfy` T.isPrefixOf "The presentation was closed")
      textOf view ".speaker-notes-number" `shouldReturn` "Slide 2 / 3"
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Say one thing.")
      -- It asks whether another presentation of the page is still there.
      takePosted wire `shouldReturn` [Just Hello]
      click view ".speaker-notes-next"
      settle view
      takePosted wire `shouldReturn` []
      say wire (encodeMessage (At 1 1))
      settle view
      present view ".speaker-notes-status" `shouldReturn` False
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Welcome everyone.")

  -- The window read the page itself, as any tab of the page does: in an
  -- encrypted space too it keeps the notes when the presentation closes.
  -- The editor's window ("Wiki.App.View.LivePreview") lets its text go
  -- there, since the text came from the editor. Read with the real
  -- encryption in a browser: "Test.Browser.Encrypted".
  it "in an encrypted space, shows the notes it read itself, and keeps them when the presentation closes" $
    withNotes True $ \wire view -> do
      say wire (encodeMessage (At 1 1))
      settle view
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Welcome everyone.")
      say wire (encodeMessage Closed)
      settle view
      textOf view ".speaker-notes-status" >>= (`shouldSatisfy` T.isPrefixOf "The presentation was closed")
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Welcome everyone.")
