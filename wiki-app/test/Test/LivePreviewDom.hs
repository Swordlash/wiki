-- | The preview in a window of its own ("Wiki.App.View.LivePreview"), the
-- real component, on the in-memory DOM ("Test.Harness.MemDom"), over the
-- demo's wiki, at the blog's post "Hello, world". The editor of the page
-- is the test: the window is given a 'Listener' of the test's, which keeps
-- the handler the window listens with, and the test speaks through it as
-- the editor's CodeMirror speaks on the browser's channel.
--
-- What it shows is that the window lays the text out as the page view
-- does ("Wiki.App.View.Reading"): at the width chosen, with the page's
-- switch, which tells the shell what the page's tells it; and with the
-- "Contents" panel for the text shown, worked out again for each text the
-- editor sends, which goes with the text when the editor of a page of an
-- encrypted space goes. A presentation is drawn as the editor's preview
-- draws it, as slides, with no panel: as saved, the whole deck; once the
-- editor speaks, what the editor's preview shows. The messages that tell
-- it are read here too, without a view.
module Test.LivePreviewDom (spec) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Halogen.Router qualified as Router
import Halogen.Trace qualified as Trace
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import Test.Harness.MemDom
import Test.Hspec
import Wiki.App.Backend (MonadWiki (..))
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Common (Context (..), PageWidth (..), ViewOutput (..))
import Wiki.App.View.LivePreview qualified as LivePreview
import Wiki.App.View.Preview qualified as Preview
import Wiki.Core.Id (PageId (..), UserId (..))
import Wiki.Core.Page (Page (..))
import Wiki.Core.PageKind (PageKind (..))
import Wiki.Core.Slides qualified as Slides
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..))
import Wiki.Core.Vault (KeyId (..))

-- | The editor of the page, as the window hears it: the handler the window
-- listens with, while it listens.
newtype Editor = Editor (IORef (Maybe (Text -> IO ())))

-- | The window's 'LivePreview.Listener' over the test's editor.
listenerOf :: Editor -> LivePreview.Listener
listenerOf (Editor handler) =
  LivePreview.Listener
    { listen = \_ heard -> do
        atomicModifyIORef' handler (const (Just heard, ()))
        pure (atomicModifyIORef' handler (const (Nothing, ())))
    }

-- | A message of the editor, as JSON, to the window listening.
speak :: Editor -> Value -> IO ()
speak (Editor handler) message =
  readIORef handler >>= \case
    Nothing -> expectationFailure "the window does not listen for the editor"
    Just heard -> heard (decodeUtf8 (toS (encode message)))

-- | The editor sends a text, under a title.
typed :: Editor -> [Text] -> IO ()
typed editor ls = speak editor (object ["text" .= T.unlines ls, "title" .= ("Hello, world" :: Text)])

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

data Rig = Rig
  { view :: View (Const Void) LivePreview.Input ViewOutput
  , editor :: Editor
  , heard :: IO [ViewOutput]
  -- ^ What the window told the shell, the oldest first.
  , widthIs :: PageWidth -> IO ()
  -- ^ The window given the width the shell keeps.
  , hello :: PageId
  -- ^ The post the window was opened for.
  }

-- | The window at the blog's post "Hello, world", for the demo's
-- administrator, at the compact width; the space marked encrypted when
-- asked, and the post saved first with the text given, if any. The body
-- runs with it, once it is quiet.
withWindow :: Bool -> Maybe [Text] -> (Rig -> IO a) -> IO a
withWindow encrypted = withWindowOf encrypted Document

-- | 'withWindow', the post made a page of this kind before it is saved.
withWindowOf :: Bool -> PageKind -> Maybe [Text] -> (Rig -> IO a) -> IO a
withWindowOf encrypted kind saved body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  let run :: MemWiki MemDOM a -> MemDOM a
      run = runMemWiki wiki
      orPanic = either (panic . show) identity
  router <- runMemDOM (run (Router.newRouter "/" Unknown route))
  (me, spaces, blog, ps, hello) <- runMemDOM . run $ do
    me <- session
    spaces <- listSpaces
    blog <- orPanic <$> getSpace (slugs ["blog"])
    ps <- orPanic <$> listPages blog.id
    hello <- (\p -> p.id) . orPanic <$> getPage blog.id (slugs ["hello-world"])
    for_ saved $ \ls -> do
      post <- orPanic <$> getPage blog.id (slugs ["hello-world"])
      made <- if kind == Document then pure post else orPanic <$> setPageKind post.id kind
      void (orPanic <$> savePage made.id made.updatedAt made.title (T.unlines ls))
    pure (me, spaces, blog, ps, hello)
  editor <- Editor <$> newIORef Nothing
  let space = if encrypted then blog {encryption = Just (KeyId "key-1")} else blog
      inputAt width = LivePreview.Input {context = (viewContextAs router me spaces 0) {pageWidth = width}, space, pages = ps, path = slugs ["hello-world"], listener = listenerOf editor}
  outcome <- withView run LivePreview.component (inputAt Compact) $ \view -> do
    settle view
    body Rig {view, editor, heard = outputs view, widthIs = \w -> setInput view (inputAt w) >> settle view, hello}
  Router.stop router
  pure outcome

-- | Whether the view has an element the selector finds.
present :: View q i o -> Text -> IO Bool
present view selector = isJust <$> find view selector

-- | The texts of the entries of the "Contents" panel, in order.
panelEntries :: View q i o -> IO [Text]
panelEntries view = findAll view ".page-side > details.page-contents nav .toc-list a" >>= traverse N.textContent

-- | A presentation: a title slide and three slides, enough headings for a
-- "Contents" panel if it were shown as a document.
deck :: [Text]
deck = ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second.", "", "## Three", "", "Third."]

-- | 'deck' with a heading typed on its seventh line, "First.": a slide
-- opens there, the third.
split :: [Text]
split = ["# Deck", "", "By me.", "", "## One", "", "## Split", "", "## Two", "", "Second.", "", "## Three", "", "Third."]

-- | The numbers of the slides whose cards are shown (not laid out off the
-- pane), in order.
cardsShown :: View q i o -> IO [Text]
cardsShown view = do
  cards <- findAll view ".slides-preview .slide-frame"
  shown <- filterM (fmap (maybe True (not . T.isInfixOf "slide-offstage")) . N.attribute "class") cards
  catMaybes <$> traverse (N.attribute "data-slide") shown

-- | Whether every entry of the lists of headings given links to an element
-- of the text, by its id.
linksResolve :: View q i o -> Text -> IO Bool
linksResolve view selector = do
  hrefs <- findAll view selector >>= traverse (N.attribute "href")
  ids <- findAll view ".page-body [id]" >>= traverse (N.attribute "id")
  pure (not (null hrefs) && all (\h -> maybe False (\x -> Just x `elem` ids) (T.stripPrefix "#" =<< h)) hrefs)

spec :: Spec
spec = messages >> mounted

-- | The editor's messages as the window reads them, and what the window
-- shows of a presentation, without a view.
messages :: Spec
messages = describe "Wiki.App.View.LivePreview's messages" $ do
  it "reads how the editor's preview shows a deck: every slide, or the cursor's" $ do
    slidesIn (object ["text" .= ("x" :: Text), "slides" .= ("deck" :: Text)]) `shouldBe` Right (Just LivePreview.AllSlides)
    slidesIn (object ["text" .= ("x" :: Text), "slides" .= ("slide" :: Text)]) `shouldBe` Right (Just LivePreview.CursorSlide)
    -- What the editor puts on its host is what the window reads back, and
    -- the preview's slide is found from the line sent with the text.
    for_ [(Nothing, Nothing), (Just Preview.WholeDeck, Just LivePreview.AllSlides), (Just Preview.CursorSlide, Just LivePreview.CursorSlide)] $ \(s, read') ->
      (\h -> h.slides) <$> LivePreview.heardOf ("{\"text\":\"x\"" <> (if T.null (LivePreview.liveSlides s) then "" else ",\"slides\":" <> LivePreview.liveSlides s) <> "}")
        `shouldBe` Right read'

  it "reads a message without the field, as an editor loaded before it sends, as before: a document" $ do
    LivePreview.heardOf "{\"key\":\"k\",\"text\":\"# A\",\"title\":\"A\",\"line\":2}"
      `shouldBe` Right LivePreview.Heard {text = Just "# A", title = Just "A", line = Just 2, caret = Nothing, slides = Nothing, uploaded = False, focused = False, closed = False, page = Nothing}
    slidesIn (object ["line" .= (4 :: Int)]) `shouldBe` Right Nothing
    slidesIn (object ["text" .= ("x" :: Text), "slides" .= Null]) `shouldBe` Right Nothing

  it "reads the caret's line apart from the line followed, and none from an editor that sends none" $ do
    caretIn (object ["text" .= ("x" :: Text), "line" .= (12 :: Int), "caret" .= (3 :: Int)]) `shouldBe` Right (Just 12, Just 3)
    caretIn (object ["line" .= (12 :: Int), "caret" .= (3 :: Int)]) `shouldBe` Right (Just 12, Just 3)
    caretIn (object ["line" .= (12 :: Int)]) `shouldBe` Right (Just 12, Nothing)

  it "takes a message that changes nothing drawn for nothing: a scroll of a document, a scroll of slides with the caret on the same line" $ do
    let deckShown = taken (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (7 :: Int), "caret" .= (7 :: Int), "slides" .= ("slide" :: Text)]) (LivePreview.draftOf LivePreview.Loading)
        documentShown = taken (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (7 :: Int), "caret" .= (7 :: Int)]) (LivePreview.draftOf LivePreview.Loading)
        heardOn d message = LivePreview.heardIn False (heard message) d
    LivePreview.shownSlidesIn False deckShown `shouldBe` Just Preview.CursorSlide
    -- The text scrolled, the caret on the same line: nothing.
    isJust (heardOn deckShown (object ["line" .= (14 :: Int), "caret" .= (7 :: Int)])) `shouldBe` False
    -- The same text again, the caret on the same line: nothing.
    isJust (heardOn deckShown (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (7 :: Int), "caret" .= (7 :: Int), "slides" .= ("slide" :: Text)])) `shouldBe` False
    -- The caret on another line, in the slide or not: the window does not
    -- parse the text to tell, and gives its preview the line, which finds
    -- the slide ("renders the caret's slide alone…" below).
    ((\d -> d.caretLine) <$> heardOn deckShown (object ["line" .= (6 :: Int), "caret" .= (5 :: Int)])) `shouldBe` Just (Just 5)
    ((\d -> d.caretLine) <$> heardOn deckShown (object ["line" .= (10 :: Int), "caret" .= (10 :: Int)])) `shouldBe` Just (Just 10)
    -- A document's lines, the text the same: nothing.
    isJust (heardOn documentShown (object ["line" .= (14 :: Int), "caret" .= (14 :: Int)])) `shouldBe` False
    -- Another text: the text.
    isJust (heardOn documentShown (object ["text" .= T.unlines split, "title" .= ("Deck" :: Text), "line" .= (7 :: Int), "caret" .= (7 :: Int)])) `shouldBe` True

  it "lets go of the text, and of everything made from it or sent with it, when an encrypted space's editor goes" $ do
    let -- One slide of a deck shown, then the same text as a document: the
        -- slides and the "Contents" entries both worked out.
        full =
          taken (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (9 :: Int), "caret" .= (7 :: Int)])
            . taken (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (9 :: Int), "caret" .= (7 :: Int), "slides" .= ("slide" :: Text)])
            $ LivePreview.draftOf LivePreview.Loading
        textHeld (d :: LivePreview.Draft) = (case d.shown of LivePreview.Shows {} -> True; _ -> False, isJust d.said, isJust d.caretLine, isJust d.entries)
        closed = LivePreview.closedIn full
    -- Each field holds the text, or what was made from it, before.
    textHeld full `shouldBe` (True, True, True, True)
    case closed.shown of
      LivePreview.Closed -> pass
      _ -> expectationFailure "the text is still shown"
    textHeld closed `shouldBe` (False, False, False, False)

  -- The editor's text took the focus (WP5.149): a message with that alone.
  -- A window that does not know the field reads a message with no text and
  -- no line, which changes nothing drawn; nor does it change the draft in
  -- this window, which tells its preview instead.
  it "reads the editor's word that its text took the focus, a message that changes nothing of the draft" $ do
    let deckShown = taken (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (7 :: Int), "caret" .= (7 :: Int), "slides" .= ("slide" :: Text)]) (LivePreview.draftOf LivePreview.Loading)
        focusMessage = object ["key" .= ("k" :: Text), "focus" .= True]
    (\h -> h.focused) <$> LivePreview.heardOf (decodeUtf8 (toS (encode focusMessage))) `shouldBe` Right True
    (\h -> h.focused) <$> LivePreview.heardOf "{\"key\":\"k\",\"line\":2}" `shouldBe` Right False
    isJust (LivePreview.heardIn False (heard focusMessage) deckShown) `shouldBe` False

  it "refuses a message whose field is neither \"deck\" nor \"slide\"" $ do
    isLeft (slidesIn (object ["text" .= ("x" :: Text), "slides" .= ("all" :: Text)])) `shouldBe` True
    isLeft (slidesIn (object ["text" .= ("x" :: Text), "slides" .= (2 :: Int)])) `shouldBe` True

  it "shows the editor's word once it has spoken, and until then the saved kind's" $ do
    LivePreview.shownMode True Nothing `shouldBe` Just LivePreview.AllSlides
    LivePreview.shownMode False Nothing `shouldBe` Nothing
    -- The writer may be changing the kind: the editor's word wins.
    LivePreview.shownMode False (Just (Just LivePreview.CursorSlide)) `shouldBe` Just LivePreview.CursorSlide
    LivePreview.shownMode True (Just Nothing) `shouldBe` Nothing
    LivePreview.shownMode True (Just (Just LivePreview.AllSlides)) `shouldBe` Just LivePreview.AllSlides

  it "shows the slide of the line in the text it was sent with, which the preview finds in its own parse" $ do
    LivePreview.slidesWith Nothing `shouldBe` Nothing
    LivePreview.slidesWith (Just LivePreview.AllSlides) `shouldBe` Just Preview.WholeDeck
    LivePreview.slidesWith (Just LivePreview.CursorSlide) `shouldBe` Just Preview.CursorSlide
    -- The title's slide, "One" from its heading to its text, and "Three"
    -- to the end and past it, numbered from 1.
    [Preview.slideOfLine (Preview.parse (T.unlines deck)) n | n <- [1, 5, 7, 13, 40]] `shouldBe` [1, 2, 2, 4, 4]
    -- A heading typed on the line opens a slide there: the same line is on
    -- the new slide, found in the new text.
    Preview.slideOfLine (Preview.parse (T.unlines split)) 7 `shouldBe` 3
    -- The slides' lines from the preview's one parse are the editor's,
    -- carriage returns and all.
    for_ [T.unlines deck, T.unlines split, T.intercalate "\r\n" deck, ""] $ \text ->
      (Preview.parse text).spans `shouldBe` Slides.slideSpans text
  where
    slidesIn message = (\h -> h.slides) <$> LivePreview.heardOf (decodeUtf8 (toS (encode message)))
    caretIn message = (\h -> (h.line, h.caret)) <$> LivePreview.heardOf (decodeUtf8 (toS (encode message)))
    heard message = either (panic . toS) identity (LivePreview.heardOf (decodeUtf8 (toS (encode message))))
    -- The draft after a message, the page saved as a document: as it was
    -- when the message changes nothing drawn.
    taken message d = fromMaybe d (LivePreview.heardIn False (heard message) d)

mounted :: Spec
mounted = describe "Wiki.App.View.LivePreview, mounted on the in-memory DOM" $ do
  -- Codex's fourth round on #440: the window listens by path, and the
  -- page read there may not be the editor's (moved, and another page put
  -- at its path). The people the editor's text mentions are looked up as
  -- of the page the editor sends with its text: none sent, nothing is
  -- looked up in a space given as plain; the post sent, its people
  -- resolve; another page sent, they are looked up as of that page (one
  -- the wiki does not have: among the readers, who resolve nobody).
  it "looks the people of the editor's text up as of the page the editor sends with it" $
    withWindow False Nothing $ \rig -> do
      let mentioning page = speak rig.editor (object (["text" .= ("Ask @editor." :: Text), "title" .= ("Hello, world" :: Text)] <> ["page" .= p | Just p <- [page]]))
      mentioning Nothing
      settle rig.view
      length <$> findAll rig.view ".page-body a.mention" `shouldReturn` 0
      mentioning (Just rig.hello)
      settle rig.view
      length <$> findAll rig.view ".page-body a.mention" `shouldReturn` 1
      mentioning (Just (PageId "no-such-page"))
      settle rig.view
      length <$> findAll rig.view ".page-body a.mention" `shouldReturn` 0

  it "lays the text out at the width chosen, with the page's switch, and tells the shell of a choice" $
    withWindow False Nothing $ \rig -> do
      present rig.view ".live-preview.page-view.page-width-compact" `shouldReturn` True
      present rig.view ".page-view.page-width-full" `shouldReturn` False
      textOf rig.view ".live-preview-bar .page-width-switch [aria-checked=true]" >>= (`shouldSatisfy` (T.isInfixOf "Compact"))
      -- The text sits in the page's column; the post as saved starts with
      -- its own title, so there is no row of the title.
      textOf rig.view ".page-view > .page-main > .page-text.live-preview-body .page-body h1" `shouldReturn` "Hello, world"
      present rig.view ".page-title-row" `shouldReturn` False
      click rig.view ".page-width-option-full"
      settle rig.view
      rig.heard >>= \os -> [w | ChoseWidth w <- os] `shouldBe` [FullWidth]
      -- The shell keeps the choice and gives it back.
      rig.widthIs FullWidth
      present rig.view ".live-preview.page-view.page-width-full" `shouldReturn` True
      textOf rig.view ".live-preview-bar .page-width-switch [aria-checked=true]" >>= (`shouldSatisfy` (T.isInfixOf "Full width"))
      -- A text with no title of its own: the title the editor sends, in
      -- the page's row above the text, once.
      typed rig.editor ["Some text."]
      settle rig.view
      textOf rig.view ".page-view > .page-title-row > .page-title" `shouldReturn` "Hello, world"
      length <$> findAll rig.view ".page-title" `shouldReturn` 1

  it "shows the Contents panel for the text the editor sends, unless it has too few headings or places its own" $
    withWindow False Nothing $ \rig -> do
      typed rig.editor ["## Setup", "", "One.", "", "## Use", "", "### Setup", "", "Two.", "", "## Setup", "", "Three."]
      settle rig.view
      textOf rig.view ".live-preview-state" `shouldReturn` "Following the editor."
      panelEntries rig.view `shouldReturn` ["Setup", "Use", "Setup", "Setup"]
      present rig.view ".page-view > .page-main.with-side.with-contents" `shouldReturn` True
      -- The panel's links, worked out from the text, lead to the headings
      -- the preview rendered, the same heading text twice included.
      linksResolve rig.view ".page-contents .toc-list a" `shouldReturn` True
      -- Too few headings: no panel.
      typed rig.editor ["## Setup", "", "One.", "", "## Use"]
      settle rig.view
      panelEntries rig.view `shouldReturn` []
      present rig.view ".page-main.with-side" `shouldReturn` False
      -- The text places the list itself: in the text, and no panel.
      typed rig.editor ["[[!toc]]", "", "## Setup", "", "## Use", "", "## Again"]
      settle rig.view
      panelEntries rig.view `shouldReturn` []
      findAll rig.view ".page-body nav.toc .toc-list a" >>= traverse N.textContent >>= (`shouldBe` ["Setup", "Use", "Again"])
      linksResolve rig.view ".page-body nav.toc .toc-list a" `shouldReturn` True
      -- Enough headings again: the panel follows.
      typed rig.editor ["## A", "", "## B", "", "## C"]
      settle rig.view
      panelEntries rig.view `shouldReturn` ["A", "B", "C"]

  it "takes the panel away with the text when the editor of a page of an encrypted space goes" $
    withWindow True Nothing $ \rig -> do
      typed rig.editor ["## A", "", "## B", "", "## C"]
      settle rig.view
      panelEntries rig.view `shouldReturn` ["A", "B", "C"]
      present rig.view ".page-title" `shouldReturn` True
      speak rig.editor (object ["closed" .= True])
      settle rig.view
      panelEntries rig.view `shouldReturn` []
      present rig.view ".page-title" `shouldReturn` False
      textOf rig.view ".live-preview-body" `shouldReturn` ""
      textOf rig.view ".live-preview-state" >>= (`shouldSatisfy` (T.isInfixOf "nothing of the page is kept here"))

  it "shows the Contents panel of the page as saved, before the editor speaks" $
    withWindow False (Just ["## One", "", "Text.", "", "## Two", "", "## Three"]) $ \rig -> do
      textOf rig.view ".live-preview-state" >>= (`shouldSatisfy` (T.isInfixOf "The page as saved"))
      panelEntries rig.view `shouldReturn` ["One", "Two", "Three"]
      linksResolve rig.view ".page-contents .toc-list a" `shouldReturn` True

  it "shows a presentation as saved as its whole deck, with no Contents panel" $
    withWindowOf False Presentation (Just deck) $ \rig -> do
      textOf rig.view ".live-preview-state" >>= (`shouldSatisfy` (T.isInfixOf "The page as saved"))
      present rig.view ".live-preview-body .slides-preview" `shouldReturn` True
      cardsShown rig.view `shouldReturn` ["1", "2", "3", "4"]
      present rig.view ".page-contents" `shouldReturn` False
      present rig.view ".page-main.with-side" `shouldReturn` False

  it "shows the slide of the editor's caret, in the text sent with it, and a document when an editor sends no field" $
    withWindowOf False Presentation (Just deck) $ \rig -> do
      -- The preview's cards are sized by the stylesheet alone: the window
      -- measures none.
      present rig.view ".slides-preview.slides-fluid" `shouldReturn` True
      speak rig.editor (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (10 :: Int), "caret" .= (10 :: Int), "slides" .= ("slide" :: Text)])
      settle rig.view
      textOf rig.view ".live-preview-state" `shouldReturn` "Following the editor."
      cardsShown rig.view `shouldReturn` ["3"]
      -- The caret moved to another slide, the text the same: the lines
      -- alone, and the caret's line's slide.
      speak rig.editor (object ["line" .= (14 :: Int), "caret" .= (14 :: Int)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["4"]
      speak rig.editor (object ["line" .= (2 :: Int), "caret" .= (2 :: Int)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["1"]
      -- The editor's text scrolled, its top line on the fourth slide, the
      -- caret still on the first: the slide is the caret's.
      speak rig.editor (object ["line" .= (14 :: Int), "caret" .= (2 :: Int)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["1"]
      -- An editor loaded before the caret's line was sent: its line.
      speak rig.editor (object ["line" .= (14 :: Int)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["4"]
      -- A heading typed on the caret's line opens a slide there: the
      -- slide shown is the new one, found in the text that has it.
      speak rig.editor (object ["text" .= T.unlines split, "title" .= ("Deck" :: Text), "line" .= (7 :: Int), "caret" .= (7 :: Int), "slides" .= ("slide" :: Text)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["3"]
      -- The whole deck shown in the editor. The window shows every card,
      -- and keeps the caret's in view (the next example).
      speak rig.editor (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (14 :: Int), "slides" .= ("deck" :: Text)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["1", "2", "3", "4"]
      present rig.view ".page-contents" `shouldReturn` False
      present rig.view ".slides-preview.slides-size-11pt" `shouldReturn` True
      -- The deck's size of text, on the element around the cards, as in
      -- the editor's own preview.
      speak rig.editor (object ["text" .= T.unlines ("[[!style]]{size=large}" : "" : deck), "title" .= ("Deck" :: Text), "line" .= (14 :: Int), "slides" .= ("deck" :: Text)])
      settle rig.view
      present rig.view ".slides-preview.slides-fluid.slides-size-12pt" `shouldReturn` True
      -- An editor's tab loaded before the field existed sends none: the
      -- same text is shown as a document, as it was then, with its
      -- "Contents" panel worked out now.
      typed rig.editor deck
      settle rig.view
      present rig.view ".slides-preview" `shouldReturn` False
      panelEntries rig.view `shouldReturn` ["Deck", "One", "Two", "Three"]

  it "renders the preview only when what it draws changes: a text, the way it is shown, the caret's slide; not for a caret moved within its slide" $ do
    events <- newIORef []
    bracket (Trace.subscribe (\e -> atomicModifyIORef' events (\es -> (e : es, ())))) identity $ \_ ->
      withWindowOf False Presentation (Just deck) $ \rig -> do
        root <- headMay <$> N.childNodes rig.view.container
        let -- How many times the window, and its preview (its child),
            -- changed their state: each change is a render. Each is told
            -- by its state's type, among the components on the window's
            -- element and those inside them.
            changes = do
              es <- readIORef events
              mine <- filterM (\i -> (\n -> isJust root && (N.toNative <$> n) == root) <$> Trace.rootNode i) (ordNub [e.tag.id | e <- es])
              let inside t = t.id `elem` mine || maybe False (`elem` mine) t.parent
                  count label = length [() | e <- es, inside e.tag, e.tag.label == label, Trace.StateChanged {} <- [e.what]]
              pure (count "Wiki.App.View.LivePreview.State", count "Wiki.App.View.Preview.State")
            -- The slide the preview keeps in view, and what it shows: its
            -- cards' element names them, and jsbits/slide-fit.js, which
            -- the browser runs, scrolls to that slide's card when either
            -- changes.
            kept = element rig.view ".slides-preview" >>= \e -> (,) <$> N.attribute "data-cursor-slide" e <*> N.attribute "data-cursor-shows" e
            said message = speak rig.editor message >> settle rig.view
            -- What a message rendered: how many more times the window and
            -- the preview changed their state.
            rendered message = do
              (w, p) <- changes
              said message
              (w', p') <- changes
              pure (w' - w, p' - p)
        -- A text, one slide shown where the whole deck was: both rendered,
        -- the caret's slide alone, kept in view.
        rendered (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (10 :: Int), "caret" .= (10 :: Int), "slides" .= ("slide" :: Text)]) >>= (`shouldSatisfy` (\(w, p) -> w >= 1 && p >= 1))
        cardsShown rig.view `shouldReturn` ["3"]
        kept `shouldReturn` (Just "3", Just "slide")
        -- The caret on another line of that slide: the window renders,
        -- since it does not parse the text to tell the slide, and gives the
        -- preview the line; the preview finds the same slide and renders
        -- nothing.
        rendered (object ["line" .= (11 :: Int), "caret" .= (11 :: Int)]) `shouldReturn` (1, 0)
        kept `shouldReturn` (Just "3", Just "slide")
        -- The text scrolled, the caret on the same line: nothing.
        rendered (object ["line" .= (2 :: Int), "caret" .= (11 :: Int)]) `shouldReturn` (0, 0)
        -- The caret on another slide: both render, and that card is shown
        -- and kept in view.
        rendered (object ["line" .= (14 :: Int), "caret" .= (14 :: Int)]) `shouldReturn` (1, 1)
        cardsShown rig.view `shouldReturn` ["4"]
        kept `shouldReturn` (Just "4", Just "slide")
        -- The whole deck, the caret on the same line: both render, and the
        -- way of showing is named with the slide.
        rendered (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (14 :: Int), "caret" .= (14 :: Int), "slides" .= ("deck" :: Text)]) `shouldReturn` (1, 1)
        cardsShown rig.view `shouldReturn` ["1", "2", "3", "4"]
        kept `shouldReturn` (Just "4", Just "deck")
        -- Within the slide, then to another slide, in the whole deck.
        rendered (object ["line" .= (15 :: Int), "caret" .= (15 :: Int)]) `shouldReturn` (1, 0)
        rendered (object ["line" .= (10 :: Int), "caret" .= (10 :: Int)]) `shouldReturn` (1, 1)
        kept `shouldReturn` (Just "3", Just "deck")
        -- A text changed, the caret in the same slide: both render, and
        -- the slide kept in view is the same, so nothing scrolls (a
        -- slide's title renamed here).
        let renamed = map (\l -> if l == "## Two" then "## Two, renamed" else l) deck
        rendered (object ["text" .= T.unlines renamed, "title" .= ("Deck" :: Text), "line" .= (10 :: Int), "caret" .= (10 :: Int), "slides" .= ("deck" :: Text)]) `shouldReturn` (1, 1)
        kept `shouldReturn` (Just "3", Just "deck")
        -- A document, then its lines alone: nothing rendered.
        said (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (14 :: Int), "caret" .= (14 :: Int)])
        present rig.view ".slides-preview" `shouldReturn` False
        rendered (object ["line" .= (3 :: Int), "caret" .= (3 :: Int)]) `shouldReturn` (0, 0)

  it "flips through the slides with the preview's buttons, and shows the caret's slide again when the editor's text takes the focus or the caret goes to another slide" $
    withWindowOf False Presentation (Just deck) $ \rig -> do
      let said message = speak rig.editor message >> settle rig.view
          kept = element rig.view ".slides-preview" >>= N.attribute "data-cursor-slide"
          forward = ".slides-preview-controls .deck-embed-forward"
      -- The whole deck, as saved: no buttons.
      present rig.view ".slides-preview-controls" `shouldReturn` False
      -- The editor shows one slide, the caret's, in "One".
      said (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (6 :: Int), "caret" .= (6 :: Int), "slides" .= ("slide" :: Text)])
      cardsShown rig.view `shouldReturn` ["2"]
      textOf rig.view ".slides-preview-controls .deck-embed-position" `shouldReturn` "2 / 4"
      click rig.view forward >> settle rig.view
      cardsShown rig.view `shouldReturn` ["3"]
      kept `shouldReturn` Just "3"
      -- The caret moved within its slide: the slide browsed to stays.
      said (object ["line" .= (7 :: Int), "caret" .= (7 :: Int)])
      cardsShown rig.view `shouldReturn` ["3"]
      -- The editor's text took the focus: the caret's slide.
      said (object ["focus" .= True])
      cardsShown rig.view `shouldReturn` ["2"]
      kept `shouldReturn` Just "2"
      -- Browsing again; the caret goes to another slide: that slide.
      click rig.view forward >> settle rig.view
      click rig.view forward >> settle rig.view
      cardsShown rig.view `shouldReturn` ["4"]
      said (object ["line" .= (2 :: Int), "caret" .= (2 :: Int)])
      cardsShown rig.view `shouldReturn` ["1"]
      -- The whole deck: no buttons.
      said (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (2 :: Int), "caret" .= (2 :: Int), "slides" .= ("deck" :: Text)])
      present rig.view ".slides-preview-controls" `shouldReturn` False

  -- A slide after the first, so that the slide kept is told from the
  -- deck's first, which a preview given no caret shows. (Seen failing so,
  -- with no caret for the editor gone: "1".)
  it "keeps the slide shown when the editor goes" $
    withWindowOf False Presentation (Just deck) $ \rig -> do
      speak rig.editor (object ["text" .= T.unlines deck, "title" .= ("Deck" :: Text), "line" .= (14 :: Int), "caret" .= (14 :: Int), "slides" .= ("slide" :: Text)])
      settle rig.view
      cardsShown rig.view `shouldReturn` ["4"]
      speak rig.editor (object ["closed" .= True])
      settle rig.view
      textOf rig.view ".live-preview-state" >>= (`shouldSatisfy` (T.isInfixOf "The editor was closed"))
      cardsShown rig.view `shouldReturn` ["4"]
