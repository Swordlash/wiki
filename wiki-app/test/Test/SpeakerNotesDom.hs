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

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (First, Last, find)
import Test.Harness.MemDom hiding (within)
import Test.Hspec
import Test.QuickCheck (Gen, chooseInt, elements, forAll, listOf, listOf1, oneof, (.&&.), (===))
import Wiki.App.Backend (MonadWiki (..))
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.NotesChannel (NotesLink (..))
import Wiki.App.NotesChannel qualified as Channel
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Common (Context, ViewOutput)
import Wiki.App.View.Slides qualified as Slides
import Wiki.App.View.SpeakerNotes qualified as SpeakerNotes
import Wiki.App.View.SpeakerNotes.Machine
import Wiki.Core.Id (SpaceId (..), UserId (..))
import Wiki.Core.Page (Page (..), PageSummary)
import Wiki.Core.PageKind (PageKind (..))
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.Vault (KeyId (..))

spec :: Spec
spec = rules >> presenting >> notesWindow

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

  it "names one channel and one window for each page" $ do
    notesKey (SpaceId "s1") (slugs ["a", "b"]) `shouldBe` "wiki-speaker-notes/s1/a/b"
    notesKey (SpaceId "s1") (slugs ["a", "b"]) `shouldNotBe` notesKey (SpaceId "s2") (slugs ["a", "b"])
    notesKey (SpaceId "s1") [] `shouldNotBe` notesKey (SpaceId "s1") (slugs ["a"])

  it "has the notes window ask where the presentation is, follow it, say when it has closed and ask again" $ do
    let (m0, e0) = step Joined initial
    (m0, e0) `shouldBe` (initial, [Post Hello])
    -- Nothing to follow yet: a move asked goes nowhere.
    step (Pressed Next) m0 `shouldBe` (m0, [])
    let (m1, e1) = step (Heard (At 3 2)) m0
    (m1, e1) `shouldBe` (Model {at = Just (3, 2), presenter = Following}, [])
    -- The window asks; it moves only when the presentation says so.
    step (Pressed Next) m1 `shouldBe` (m1, [Post (Command Next)])
    step (Pressed First) m1 `shouldBe` (m1, [Post (Command First)])
    -- Another window's words are not for it.
    step (Heard Hello) m1 `shouldBe` (m1, [])
    step (Heard (Command Previous)) m1 `shouldBe` (m1, [])
    -- Closed: the last place is kept, and the window asks whether another
    -- presentation of the page is still there.
    let (m2, e2) = step (Heard Closed) m1
    (m2, e2) `shouldBe` (Model {at = Just (3, 2), presenter = Gone}, [Post Hello])
    step (Pressed Next) m2 `shouldBe` (m2, [])
    -- Present opened again: followed again.
    fst (step (Heard (At 1 1)) m2) `shouldBe` Model {at = Just (1, 1), presenter = Following}

  it "follows the last presentation heard, and posts only what a move asked for, whatever comes in between" $
    forAll (listOf genEvent) $ \events ->
      let run' (m, sent) e = let (m', es) = step e m in (m', sent <> es)
          (final, posted) = foldl' run' (initial, []) events
          lastAt = lastMay [(n, k) | Heard (At n k) <- events]
       in (final.at === lastAt)
            .&&. (all (\(Post m) -> m `elem` (Hello : map Command [minBound .. maxBound])) posted === True)
  where
    genEvent :: Gen Event
    genEvent =
      oneof
        [ pure Joined
        , Heard <$> elements [Hello, Closed, Command Next]
        , Heard <$> (At <$> chooseInt (1, 9) <*> chooseInt (1, 4))
        , Pressed <$> elements [minBound .. maxBound]
        ]

-- | The other window, as the view under test hears it: the handler the
-- view joined the channel with, while it is joined, what it posted, the
-- oldest first, and the windows it opened.
data Wire = Wire
  { handler :: IORef (Maybe (Text -> IO ()))
  , posted :: IORef [Text]
  , joins :: IORef [(Text, Text)]
  , opened :: IORef [(Text, Text)]
  }

newWire :: IO Wire
newWire = Wire <$> newIORef Nothing <*> newIORef [] <*> newIORef [] <*> newIORef []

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
    , openWindow = \address name -> atomicModifyIORef' wire.opened (\os -> (os <> [(address, name)], ()))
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
-- with notes, and a slide with none.
deck :: [Text]
deck =
  [ "# Deck"
  , ""
  , "[[!notes]]"
  , "Welcome everyone."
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
  , "Say *one* thing."
  , "[[/notes]]"
  , ""
  , "## Two"
  , ""
  , "Second."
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
withDeck encrypted body = do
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
    void (orPanic <$> savePage made.id made.updatedAt "Deck" (T.unlines deck))
    ps <- orPanic <$> listPages blog.id
    pure (me, spaces, blog, ps)
  let space = if encrypted then blog {encryption = Just (KeyId "key-1")} else blog
  outcome <- body Over {wiki, context = viewContextAs router me spaces 0, space, pages = ps, router}
  Router.stop router
  pure outcome

-- | "Present" at a slide, its wire, and the view, once it is quiet.
withPresenting :: Int -> (Wire -> View (Const Void) Slides.Input ViewOutput -> IO a) -> IO a
withPresenting at body = withDeck False $ \over -> do
  wire <- newWire
  let input = Slides.Input {context = over.context, space = over.space, pages = over.pages, path = slugs ["hello-world"], slide = at, step = 1, link = linkOf wire}
  withView (runMemWiki over.wiki) Slides.component input $ \view -> do
    settle view
    body wire view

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
          name `shouldSatisfy` T.isPrefixOf "wiki-speaker-notes/"
        other -> expectationFailure ("opened " <> show other)
      -- The box still opens the notes under the slide.
      click view ".slides-notes-toggle"
      settle view
      element view ".slides-view" >>= N.attribute "class" >>= (`shouldSatisfy` maybe False (T.isInfixOf "notes-open"))

  it "joins the page's channel, says where it is, answers a window that asks, and moves as a window asks, by its own keys' rule" $
    withPresenting 1 $ \wire view -> do
      readIORef wire.joins >>= \case
        [(name, farewell)] -> do
          name `shouldSatisfy` T.isPrefixOf "wiki-speaker-notes/"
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

  it "says that it closed when it closes, and leaves the channel" $ do
    wire <- withPresenting 2 $ \wire _ -> do
      takePosted wire `shouldReturn` [Just (At 2 1)]
      pure wire
    takePosted wire `shouldReturn` [Just Closed]
    isNothing <$> readIORef wire.handler `shouldReturn` True

-- | The notes window, its wire, and the view, once it is quiet; the space
-- marked encrypted when asked.
withNotes :: Bool -> (Wire -> View (Const Void) SpeakerNotes.Input ViewOutput -> IO a) -> IO a
withNotes encrypted body = withDeck encrypted $ \over -> do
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
      textOf view ".speaker-notes-step" `shouldReturn` "Step 2 / 2"
      -- Rendered as the page renders them.
      textOf view ".speaker-notes-text em" `shouldReturn` "one"
      textOf view ".speaker-notes-text" >>= (`shouldSatisfy` T.isInfixOf "Say one thing.")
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
      element view ".speaker-notes-previous" >>= N.attribute "aria-disabled" >>= (`shouldBe` Just "true")
      element view ".speaker-notes-next" >>= N.attribute "aria-disabled" >>= (`shouldBe` Just "false")
      click view ".speaker-notes-next"
      settle view
      takePosted wire `shouldReturn` [Just (Command Next)]
      textOf view ".speaker-notes-number" `shouldReturn` "Slide 1 / 3"
      for_ [("ArrowRight", Next), (" ", Next), ("PageDown", Next), ("ArrowLeft", Previous), ("PageUp", Previous), ("Home", First), ("End", Last)] $ \(key, go) -> do
        press view ".speaker-notes" key
        settle view
        takePosted wire >>= \p -> (key, p) `shouldBe` (key, [Just (Command go)])
      -- The keys of "Present" that do not move it do nothing here.
      for_ ["n", "o", "f", "Escape", "x"] $ \key -> do
        press view ".speaker-notes" key
        settle view
      takePosted wire `shouldReturn` []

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
