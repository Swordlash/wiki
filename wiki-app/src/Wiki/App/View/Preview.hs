{-# LANGUAGE QuasiQuotes #-}

-- | The editor's preview: a draft rendered as the page view will show it
-- once it is saved ("Wiki.App.View.Body"), each block after a marker of
-- its source line, by which the preview is scrolled to the block being
-- written ('Body.articleLines'). The preview in a window of its own
-- ("Wiki.App.View.LivePreview") is this component too.
--
-- It is a separate component so that typing does not re-render it. The
-- editor re-renders on every keystroke, and passes its child the same
-- input each time until the debounce lets the new draft through. Halogen
-- re-renders a child only when its state changes, and this child's state
-- changes only when what it shows does. So a keystroke costs the
-- textarea's render, not a parse and render of the whole page, and the
-- islands, in slots keyed by their source ('Wiki.Core.Markdown.IslandKey'),
-- are drawn again only when their own source changes.
--
-- Its islands tell of their libraries' failures (a formula, a diagram or a
-- picture that cannot be drawn), each with its key, and the preview passes
-- them on ('IslandDrawn'): the editor marks them in its text (WP5.65 of
-- docs/PLAN.md). The preview in a window of its own ignores them.
--
-- The people the draft mentions are looked up as it is typed, for the
-- logins not looked up yet ("Wiki.App.View.Body"), on a fiber of the
-- preview's own, so that a mention becomes a link once it is known. The
-- lookup names the page the text is of ('page'): the space the preview is
-- given may have been encrypted since, and then the logins of the text
-- must not reach the server.
--
-- = Browsing the slides
--
-- Where a presentation's preview shows one slide, the writer can flip
-- through the deck without moving the editor's cursor (WP5.149 of
-- docs/PLAN.md): buttons to the slide before and after, with the slide's
-- number out of the deck's between them, under the card, and the left and
-- right arrows while the focus is in the preview. The slide browsed to is
-- the preview's own state ('browsing'), so that the editor's pane and the
-- window of its own share it. Its rule is pure ('shownSlide', 'stepped',
-- 'afterInput'), since four things change it: a button or an arrow, the
-- cursor's slide, the way the deck is shown, and the editor taking the
-- focus back, which the parent tells with 'FollowCursor'. A new text keeps
-- the slide browsed to, the deck's last if it has fewer slides now. The
-- buttons and the number are in an element of their own, beside the
-- cards' element in a box around both: the buttons keep their place in
-- the DOM, and a button with the focus keeps it, whatever the number of
-- cards, and a change of them measures no card again
-- (@jsbits/slide-fit.js@). The arrows step only when pressed on the box
-- or on one of the buttons: a key pressed on anything focused inside a
-- slide (a link, a field, a player, a listing that scrolls) is that
-- element's ('stepOfKey').
module Wiki.App.View.Preview
  ( Input (..)
  , Slides (..)
  , Output (..)
  , Query (..)
  , component

    -- * Browsing the slides
  , Step (..)
  , shownSlide
  , canStep
  , stepped
  , afterInput
  , hasButtons
  , Pressed (..)
  , stepOfKey

    -- * The draft parsed
  , Parsed (..)
  , parse
  , reparsed
  , slideOfLine
  )
where

import Control.Monad.UUID (MonadUUID)
import Data.Aeson (decodeStrict)
import Data.Foreign (foreignToInt, readProp)
import Data.Set qualified as Set
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Halogen.JSBits (inBrowser)
import Halogen.Subscription qualified as HS
import Halogen.TH (hh)
import Protolude hiding (State)
import Web.Event.Event (EventType (..))
import Web.Event.Event qualified as Web
import Web.UIEvent.KeyboardEvent (KeyboardEvent (..))
import Wiki.App.Backend (MonadLoad (..), Session (user))
import Wiki.App.Backend.Notifications (MonadNotifications)
import Wiki.App.Browser (ArticleLink, followArticleLink)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Islands qualified as Islands
import Wiki.App.SlideFit (FitWatch, SlideFollow, focusInside, followSlides, keepFocus, measureAgain, stopFits, stopFollowing, watchFits)
import Wiki.App.View.Body (IslandSlots, Place (..))
import Wiki.App.View.Body qualified as Body
import Wiki.App.View.Common (Context (..))
import Wiki.App.View.Slides (deckClasses, position, slideCard)
import Wiki.Core.Id (PageId, SpaceId, UserId)
import Wiki.Core.Markdown.Ast (mentions, parseWithLinesMarkersAndDeck)
import Wiki.Core.Markdown.Render (IslandKey)
import Wiki.Core.Slides (Deck (..), Fit (..), Slide (..), SlideSpan, deckOf, fitOf, showingStep, slideAtLine, slideSpansParsed)
import Wiki.Core.Space (Space (encryption, id))
import Wiki.Core.User (User (id))
import Wiki.Core.Vault (KeyId)

-- | The preview's input: the draft's title and Markdown, the place it is
-- read in, and, for a presentation, which of its slides are shown.
data Input = Input
  { place :: Place
  , page :: Maybe PageId
  -- ^ The page whose text this is, once it is known: the editor's page, or
  -- the page the window of its own read. The people the text mentions are
  -- sent to the server only after the backend says that this page is
  -- plain now ("Wiki.App.View.Body"'s 'Body.askPeople'). 'Nothing' in a
  -- window of its own whose read of the page has not answered: in a space
  -- the place's record says is plain, the people are then looked up once
  -- the page is known, and not before.
  , title :: Text
  , body :: Text
  , titled :: Bool
  -- ^ Whether a document's title is shown above its text. The editor's
  -- preview shows it; the window of its own puts it where the page view
  -- does, above the column of the text ("Wiki.App.View.Reading").
  , slides :: Maybe Slides
  -- ^ 'Nothing' for a document, shown as its page. The window of its own
  -- is given what the editor's preview shows.
  , measureFits :: Bool
  -- ^ Whether a presentation's cards are measured, and each marked with
  -- whether its slide fits ('SlidesMeasured'). The editor's preview
  -- measures them, laid out 1024 pixels wide and scaled to the pane. The
  -- window of its own does not: its cards are as wide as its column, sized
  -- by the stylesheet alone (@slides-fluid@), as a viewer's in a page is,
  -- and nothing measures them.
  , cursorLine :: Maybe Int
  -- ^ The line the cursor is on in 'body', from 1, as the editor counts
  -- lines; 'Nothing' for a text no editor is writing (a page as saved,
  -- shown in a window of its own before its editor speaks), whose deck
  -- has no cursor's slide to keep in sight. The preview finds the slide of that line itself, in the parse
  -- it draws the deck from ('Parsed'): the slide is then of the text
  -- drawn, and nothing else parses the text for it. 'CursorSlide' shows
  -- that slide, and the preview keeps it in sight: when the slide's number
  -- changes, or what is shown changes between the whole deck and one
  -- slide, what the cards scroll in goes to that slide's card
  -- (@jsbits/slide-fit.js@). A move within the slide changes nothing
  -- drawn, and the preview is not rendered again for it.
  }

-- | Which slides of a presentation the preview shows (WP5.97 of
-- docs/PLAN.md), each as a card of the slide's shape and look, with its
-- notes under it and every step shown.
data Slides
  = -- | One slide: the one of the cursor's line ('cursorLine').
    CursorSlide
  | -- | Every slide, one under the other.
    WholeDeck
  deriving stock (Eq, Show)

-- | What the preview's parent asks of it.
data Query a
  = -- | The editor took the focus back: the preview shows the cursor's
    -- slide again, if another slide was browsed to.
    FollowCursor a

data State = State
  { input :: Input
  , parsed :: Parsed
  -- ^ The draft's Markdown, parsed once for each text.
  , known :: Body.People
  -- ^ The people the draft mentions, as far as they have been looked up
  -- under the input's 'Under'. It starts again from nothing in the step
  -- that takes an input under another 'Under'.
  , underTicket :: Int
  -- ^ The number of the input's 'Under': it moves on in the step that
  -- takes an input under another 'Under', the step that empties @known@.
  -- A lookup's answer is kept only under the number it was asked under,
  -- so an answer asked before a change and back is not kept.
  , lookingUp :: Maybe LookingUp
  -- ^ The lookup of people out now, if one is: one at a time.
  , root :: H.RefLabel
  -- ^ A presentation's cards, which are measured.
  , box :: H.RefLabel
  -- ^ The box around a presentation's cards and the buttons under the
  -- slide shown alone, which takes the focus for the arrows.
  , watch :: Maybe FitWatch
  -- ^ The measuring of a presentation's cards, once started.
  , follow :: Maybe SlideFollow
  -- ^ The keeping in sight of the cursor's slide among a presentation's
  -- cards, once started, measured or not.
  , cursorSlide :: Int
  -- ^ The number, from 1, of the slide of the cursor's line in the deck
  -- parsed ('slideOfLine'): the slide shown alone unless another is
  -- browsed to, and the one kept in sight. Worked out when the input
  -- changes, not at each render.
  , browsing :: Maybe Int
  -- ^ The number, from 1, of the slide browsed to with the buttons or the
  -- arrows, shown alone in place of the cursor's slide and kept in sight
  -- as it would be; 'Nothing' while the preview follows the cursor. Never
  -- past the deck's last slide ('afterInput').
  , measured :: Maybe (Text, [Fit])
  -- ^ Whether each slide fits, by its place in the deck, and the text it
  -- was measured for.
  }

-- | 'LookingUp' is the preview's one lookup of people out now
-- ('Body.askPeople'): the number of the 'Under' it was asked under
-- ('State''s @underTicket@), and whether the draft changed while it was
-- out. A draft changed meanwhile asks nothing at once: the logins still
-- lacking are asked when the lookup answers, so the server is never asked
-- twice for the same logins at once. An answer asked under another number
-- is dropped, even when the 'Under' of now is equal to the one it was
-- asked under: the logins it covers are asked again under the input of
-- now.
data LookingUp = LookingUp
  { ticket :: Int
  , again :: Bool
  }

-- | 'Under' is what a lookup of people depends on besides its logins: the
-- page, the space record's id and encryption, the reader ('Nothing' for
-- nobody signed in), and the session's number ('sessionNumber'). It is
-- compared only to see a change between two inputs; a lookup is told
-- apart by the number of the change ('State''s @underTicket@). What the
-- preview knows of the people ('State''s @known@) holds only under one
-- 'Under': a login found by nobody for an anonymous reader, or among the
-- readers of an encrypted space, may be found for another reader or once
-- the space is plain. The session's number moves on at every sign-in and
-- sign-out, so a reader who signs out and back in to the same account is
-- in another session, and an answer asked while signed out is dropped.
type Under = (Maybe PageId, SpaceId, Maybe KeyId, Maybe UserId, Int)

-- | The 'Under' of an input.
underOf :: Input -> Under
underOf input = (input.page, input.place.space.id, input.place.space.encryption, (\u -> u.id) <$> input.place.context.session.user, input.place.context.sessionNumber)

-- | Whether the people of an input's text wait for its page: with no page
-- known in a space the record says is plain, nothing is asked, and
-- nothing is marked asked. The logins are looked up once the page is
-- known ('page').
waitsForPage :: Input -> Bool
waitsForPage input = isNothing input.page && isNothing input.place.space.encryption

-- | 'Parsed' is the preview's draft parsed once: the text, the deck its
-- slides are cut from, the lines each slide takes in the text, and the
-- logins it mentions. A render reads the deck from here, the slide of the
-- cursor's line is found in the lines, and the look-up of people reads the
-- logins. The parse runs again only when the text changes. Showing another
-- slide, a measure taken or a person found renders the preview again; none
-- of them parses the text again. On a deck of sixty slides of a hundred
-- lines one parse holds the page for about a second in the browser, and
-- there were two for each move of the cursor to another slide (WP5.105 of
-- docs/PLAN.md).
data Parsed = Parsed
  { text :: Text
  , deck :: Deck
  , spans :: ~[SlideSpan]
  -- ^ The slides' lines ('Wiki.Core.Slides.slideSpans'), from the same
  -- parse as the deck. Worked out only when read: a document never needs
  -- them.
  , mentioned :: Set Text
  }

-- | The draft's Markdown parsed: a text that cannot be parsed has no slides
-- and mentions nobody. One parse gives both the blocks the deck is cut
-- from and the blocks with their lines that the slides' lines are read
-- from, as for the editor's check of its text.
parse :: Text -> Parsed
parse body =
  let doc = parseWithLinesMarkersAndDeck body
      blocks = either (const []) (\(located, _, _, _) -> map snd located) doc
   in Parsed
        { text = body
        , deck = deckOf blocks
        , spans = either (const []) (\(_, _, flat, _) -> slideSpansParsed body flat) doc
        , mentioned = mentions blocks
        }

-- | The number, from 1, of the slide a line is in, among the slides of a
-- parsed text: the first for a line before every slide, and never past the
-- deck's last slide, so that a card of that number is drawn.
slideOfLine :: Parsed -> Int -> Int
slideOfLine p line = max 1 (min (length p.deck.slides) (1 + fromMaybe 0 (slideAtLine p.spans line)))

-- | The cursor's slide for an input, with its text parsed: 1 for a
-- document, whose slides are not looked for, and for a text without a
-- cursor.
cursorSlideIn :: Parsed -> Input -> Int
cursorSlideIn p input = case (input.slides, input.cursorLine) of
  (Just _, Just line) -> slideOfLine p line
  _ -> 1

-- | 'Step' is a move of the slide shown alone, by a button or an arrow:
-- to the slide before, or to the slide after.
data Step = Before | After
  deriving stock (Eq, Show, Enum, Bounded)

-- | The number of the slide shown alone, in a deck of @count@ slides: the
-- slide browsed to, within the deck, or else the cursor's.
shownSlide :: Int -> Int -> Maybe Int -> Int
shownSlide count cursor = maybe cursor (withinDeck count)

-- | A slide's number brought within a deck of @count@ slides: never past
-- its last, never before its first.
withinDeck :: Int -> Int -> Int
withinDeck count = max 1 . min count

-- | Whether a step can be taken from the slide shown, in a deck of
-- @count@ slides: not before the first slide, nor after the last. A
-- button that cannot is disabled.
canStep :: Step -> Int -> Int -> Bool
canStep step count shown = case step of
  Before -> shown > 1
  After -> shown < count

-- | The slide browsed to after a step from the slide shown, in a deck of
-- @count@ slides with the cursor's slide given: the next or the previous
-- slide, or the slide browsed to as it was when the step cannot be taken.
stepped :: Step -> Int -> Int -> Maybe Int -> Maybe Int
stepped step count cursor browsing
  | canStep step count shown = Just (shown + case step of Before -> -1; After -> 1)
  | otherwise = browsing
  where
    shown = shownSlide count cursor browsing

-- | Whether the preview has the buttons to the slide before and after,
-- and takes the arrows: with one slide shown, of a deck that has one. The
-- whole deck has none: every slide is there to scroll to.
hasButtons :: Slides -> Int -> Bool
hasButtons shown count = shown == CursorSlide && count >= 1

-- | A key pressed in the preview, as 'stepOfKey' reads it: its name,
-- whether Ctrl, Cmd, Alt or Shift was held, and whether it was pressed on
-- the preview's box or on one of the buttons under the slide, rather than
-- on something focused inside a slide.
data Pressed = Pressed
  { key :: Text
  , modified :: Bool
  , onPreview :: Bool
  }

-- | Which step a key pressed in the preview is: the left arrow the slide
-- before, the right arrow the slide after. A key held with Ctrl, Cmd, Alt
-- or Shift is the browser's. A key pressed on anything focused inside a
-- slide is that element's, whatever it is: a link, a field, an audio or
-- video player, a listing that scrolls sideways. Most of these take the
-- arrows themselves.
stepOfKey :: Pressed -> Maybe Step
stepOfKey pressed
  | pressed.modified || not pressed.onPreview = Nothing
  | otherwise = case pressed.key of
      "ArrowLeft" -> Just Before
      "ArrowRight" -> Just After
      _ -> Nothing

-- | The slide browsed to after a new input, from how the slides were and
-- are shown, the deck's count of slides now, and the cursor's slide before
-- and now. The preview follows the cursor again when the cursor goes to
-- another slide, and when the way of showing changes (the whole deck has
-- no slide browsed to). A new text with the cursor in the same slide keeps
-- the slide browsed to, the deck's last if the text has fewer slides now.
afterInput :: Maybe Slides -> Maybe Slides -> Int -> Int -> Int -> Maybe Int -> Maybe Int
afterInput was now count cursorWas cursorNow browsing
  | now /= Just CursorSlide || was /= now || cursorWas /= cursorNow = Nothing
  | otherwise = withinDeck count <$> browsing

-- | The draft parsed for the text the preview is given now: the parse kept
-- when the text is the one it was made for, as when only another slide is
-- shown, and a new parse otherwise. Its cost is tested natively, counted
-- in bytes allocated ("Test.Preview").
reparsed :: Text -> Parsed -> Parsed
reparsed body kept = if body == kept.text then kept else parse body

-- | What the preview tells its parent: an island's output, with the
-- island's key in the draft; and whether each slide of a presentation
-- fits, measured for a text, by its place in the deck.
data Output = IslandDrawn IslandKey Islands.Output | SlidesMeasured Text [Fit]

data Action
  = Initialize
  | Finalize
  | Receive Input
  | FollowLink ArticleLink
  | FromIsland IslandKey Islands.Output
  | Measured Text
  | Browse Step

component :: forall m. (MonadLoad m, MonadNotifications m, MonadIslands m, MonadUUID m, MonadIO m) => H.Component Query Input Output m
component =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> do
          root <- H.newRefLabel "slides-preview"
          box <- H.newRefLabel "slides-preview-box"
          let parsed = parse input.body
              logins = Set.toList parsed.mentioned
          -- The first lookup is answered at once where the backend can
          -- ('atOnce'): over HTTP, from the people the page carries from
          -- the server's prerender, which looked up the same logins. What
          -- it could not answer, or a lookup that would wait, is asked in
          -- 'Initialize'.
          found <-
            if null logins || waitsForPage input
              then pure Nothing
              else atOnce (Body.askPeople input.page input.place.space logins)
          let known = maybe Body.noPeople (\l -> Body.learned logins l Body.noPeople) found
          pure State {input, parsed, known, underTicket = 0, lookingUp = Nothing, root, box, watch = Nothing, follow = Nothing, cursorSlide = cursorSlideIn parsed input, browsing = Nothing, measured = Nothing}
      , render
      , eval =
          H.mkEval
            H.defaultEval
              { H.handleAction = handleAction
              , H.handleQuery = handleQuery
              , H.receive = Just . Receive
              , H.initialize = Just Initialize
              , H.finalize = Just Finalize
              }
      }
  where
    render :: State -> H.ComponentHTML Action IslandSlots m
    render st@State {input = Input {place, title, body, titled, slides, measureFits}, known} = case slides of
      Nothing ->
        [hh|
          <div class="preview">{% if titled %}{{ Body.heading title body }}{% end %}{{ Body.articleLines FollowLink FromIsland (Body.withPeople known.found place) body }}</div>
        |]
      -- Every slide is rendered, as one document cut into slides, as the
      -- slides view renders them, so that what a slide takes from those
      -- before it (a macro, a footnote's number, an island's key) is the
      -- same; the cards not asked for are laid out off the pane, where
      -- they are measured too.
      Just shown ->
        let d = st.parsed.deck
            count = length d.slides
            alone = shown == CursorSlide
            -- The slide shown alone: the one browsed to, or the cursor's.
            current = shownSlide count st.cursorSlide st.browsing
            picked n = not alone || n == current
            -- The slide kept in sight: the one shown alone, or the
            -- cursor's in the whole deck. The follow scrolls to its card
            -- when its number changes, so that a step, and the return to
            -- the cursor's slide, scroll as a move of the cursor does.
            followed = if alone then current else st.cursorSlide
            -- What is shown, for the follow of the cursor's slide: a
            -- change between the two scrolls to its card too.
            showing = if alone then "slide" else "deck" :: Text
            withPlace = Body.withPeople known.found place
            rendered = Body.slidesReporting FromIsland withPlace Deck {options = d.options, slides = [showingStep s.steps s | s <- d.slides]}
            fits = case st.measured of
              Just (text, found) | text == body -> found
              _ -> []
            fitAt n = fromMaybe Unmeasured (atMay fits (n - 1))
            -- The buttons under the slide shown alone, in the markup and
            -- classes of the deck viewer in a page
            -- ("Wiki.App.View.DeckViewer"). They come after the cards'
            -- element, not after the cards, so that a deck that gains or
            -- loses a slide does not move them. The box around both takes
            -- the focus (tabindex) while they are there: a click on a
            -- button in a browser that does not focus buttons focuses it,
            -- and the arrows work from there.
            controls = hasButtons shown count
            can s = canStep s count current
         in [hh|
              <div ref={{ st.box }} class="slides-preview-box" {{ concat [[HP.attr (HH.AttrName "tabindex") "0", HP.attr (HH.AttrName "role") "region", HP.attr (HH.AttrName "aria-label") "Preview of the slide"] | controls] }} {{ HE.stoppingPropagation (HE.preventingDefault (HE.handler' (EventType "keydown") (keyStep controls onItself))) }}>
                <div ref={{ st.root }} class="preview slides-preview {{ deckClasses d }}{% if not measureFits %} slides-fluid{% end %}" data-cursor-slide={{ if isJust st.input.cursorLine || isJust st.browsing then show followed else "" :: Text }} data-cursor-shows={{ showing }} {{ Body.followingLinks FollowLink withPlace }}>
                  {% for ((n, s), html) in zip (zip [1 ..] d.slides) rendered %}
                    {{ slideCard title count n (picked n) (fitAt n) s html }}
                  {% end %}
                </div>
                {% if controls %}
                  <div class="deck-embed-controls slides-preview-controls" role="group" aria-label="The slide the preview shows">
                    <button type="button" class="deck-embed-back" title="The slide before" aria-label="The slide before" disabled={{ not (can Before) }} onClick={{ const (Browse Before) }} {{ HE.stoppingPropagation (HE.preventingDefault (HE.handler' (EventType "keydown") (keyStep controls (const True)))) }}>◀</button>
                    <span class="deck-embed-position" role="status">{{ position current count }}</span>
                    <button type="button" class="deck-embed-forward" title="The slide after" aria-label="The slide after" disabled={{ not (can After) }} onClick={{ const (Browse After) }} {{ HE.stoppingPropagation (HE.preventingDefault (HE.handler' (EventType "keydown") (keyStep controls (const True)))) }}>▶</button>
                  </div>
                {% end %}
              </div>
            |]

    -- Which step a keydown in the preview is, while one slide is shown
    -- with its buttons ('stepOfKey'). Each button has a handler of its own,
    -- for the keys pressed on it. The box's handler hears those that reach
    -- it from inside too, and steps only for a key pressed on the box
    -- itself ('onItself').
    keyStep :: Bool -> (Web.Event -> Bool) -> Web.Event -> Maybe Action
    keyStep controls onPreview event
      | not controls = Nothing
      | otherwise = Browse <$> stepOfKey Pressed {key = pressed.key, modified, onPreview = onPreview event}
      where
        pressed = KeyboardEvent event
        modified = pressed.ctrlKey || pressed.metaKey || pressed.altKey || pressed.shiftKey

    -- Whether an event was dispatched to the element listening itself,
    -- rather than to an element inside it: its phase is the target's
    -- (@eventPhase@ 2), which compares the elements themselves, not a class
    -- a slide's content may carry too.
    onItself :: Web.Event -> Bool
    onItself (Web.Event event) = readProp "eventPhase" (Just . foreignToInt) event == Just 2

    -- A change of the slide shown alone, made with the focus kept in the
    -- box ('keepFocus'): when the focus was inside the box before the
    -- render, and the element that had it is gone, hidden or disabled
    -- after it, the box takes it. One rule for a step, the return to the
    -- cursor's slide and a new input.
    keepingFocus :: H.HalogenM State Action IslandSlots Output m () -> H.HalogenM State Action IslandSlots Output m ()
    keepingFocus change = do
      box <- gets (\st -> st.box) >>= H.getRef
      wasInside <- maybe (pure False) (H.liftEffect . focusInside) box
      change
      for_ box $ \element -> H.liftEffect (keepFocus element wasInside)

    handleQuery :: forall a. Query a -> H.HalogenM State Action IslandSlots Output m (Maybe a)
    handleQuery = \case
      -- Nothing is rendered while the preview follows the cursor already.
      -- The cursor's slide may disable the button that had the focus (the
      -- slide before, on the deck's first slide) ('keepingFocus').
      FollowCursor a -> do
        browsed <- gets (\st -> st.browsing)
        when (isJust browsed) $ keepingFocus (modify (\st -> st {browsing = Nothing}))
        pure (Just a)

    handleAction :: Action -> H.HalogenM State Action IslandSlots Output m ()
    handleAction = \case
      Initialize -> resolvePeople >> startWatch
      Finalize -> do
        gets (\st -> st.watch) >>= traverse_ (H.sync . stopFits)
        gets (\st -> st.follow) >>= traverse_ (H.sync . stopFollowing)
      -- Another slide shown is only another card in sight: the deck is
      -- not parsed again, and the cards, laid out the same, are not
      -- measured again. A cursor moved within its slide changes nothing
      -- drawn: the state is left as it is, and nothing is rendered. The
      -- slide shown alone may change, and disable the button that had the
      -- focus ('keepingFocus').
      Receive new -> do
        was <- get
        let old = was.input
            parsed = reparsed new.body was.parsed
            cursorSlide = cursorSlideIn parsed new
            browsing = afterInput old.slides new.slides (length parsed.deck.slides) was.cursorSlide cursorSlide was.browsing
        unless (same old new && cursorSlide == was.cursorSlide) $ do
          -- What was known of the people holds only under the 'Under' it
          -- was looked up under, and a lookup out now is kept only under
          -- the same number.
          let changed = underOf new /= underOf old
              known = if changed then Body.noPeople else was.known
              underTicket = if changed then was.underTicket + 1 else was.underTicket
          keepingFocus (modify (\s -> s {input = new, parsed, cursorSlide, browsing, known, underTicket}))
          startWatch
          unless (sameDraft old new) $ do
            resolvePeople
            -- Each text shown is measured, also when its cards are laid
            -- out as the last ones were.
            gets (\st -> st.watch) >>= traverse_ (H.sync . measureAgain)
      -- A link in the preview is followed as in the page: the shell asks
      -- before it leaves unsaved changes behind.
      FollowLink target -> do
        router <- gets (\st -> st.input.place.context.router)
        H.liftEffect (followArticleLink router target)
      FromIsland key out -> H.raise (IslandDrawn key out)
      -- Another slide shown alone, and nothing else changed. The slide
      -- left is hidden, and a button at the deck's end is disabled: an
      -- element of either that had the focus loses it, and the arrows with
      -- it ('keepingFocus').
      Browse s -> do
        st <- get
        let count = length st.parsed.deck.slides
            browsing = stepped s count st.cursorSlide st.browsing
        when (st.input.slides == Just CursorSlide && browsing /= st.browsing) $ do
          keepingFocus (modify (\x -> x {browsing}))
      -- The cards as they are laid out now, for the text rendered now.
      Measured json -> do
        st <- get
        let fits = maybe [] (map (maybe Unmeasured (uncurry fitOf))) (decodeStrict (encodeUtf8 json) :: Maybe [Maybe (Double, Double)])
            now = (st.input.body, fits)
        when (isJust st.input.slides && st.measured /= Just now) $ do
          modify (\s -> s {measured = Just now})
          H.raise (SlidesMeasured st.input.body fits)

    -- Start measuring a presentation's cards, once they are rendered. The
    -- measuring starts on the loop, without a wait ('H.liftEffect'), in the
    -- step that keeps it in the state and that found none kept. Started
    -- through 'H.async', on a thread of its own, and kept a step later, a
    -- preview closed between the two left it running with nothing to stop
    -- it, and a second start meanwhile (Initialize's and a Receive's)
    -- started a second measuring.
    startWatch :: H.HalogenM State Action IslandSlots Output m ()
    startWatch = when inBrowser $ do
      st <- get
      when (isJust st.input.slides && st.input.measureFits && isNothing st.watch) $
        H.getRef st.root
          >>= traverse_
            ( \element -> do
                channel <- H.liftEffect (liftIO HS.create)
                void (H.subscribe channel.emitter)
                watch <- H.liftEffect (watchFits element (HS.notify channel.listener . Measured))
                modify (\s -> s {watch})
            )
      -- The cursor's slide kept in sight, in the same way, measured or not.
      when (isJust st.input.slides && isNothing st.follow) $
        H.getRef st.root
          >>= traverse_
            ( \element -> do
                follow <- H.liftEffect (followSlides element)
                modify (\s -> s {follow})
            )

    -- Look up the people the draft mentions and nobody has looked up yet,
    -- one lookup at a time ('LookingUp'). While a lookup is out, a new
    -- draft only marks that it came. When the lookup answers, its answer
    -- is kept if the input is still under the number of the 'Under' it was
    -- asked under ('underTicket'), and, if a draft came meanwhile, what is
    -- still lacking is asked. A failed
    -- lookup leaves its logins not asked: the next draft asks them again.
    resolvePeople :: H.HalogenM State Action IslandSlots Output m ()
    resolvePeople = do
      st <- get
      let logins = Set.toList (st.parsed.mentioned `Set.difference` st.known.asked)
          space = st.input.place.space
          ticket = st.underTicket
      case st.lookingUp of
        Just out -> modify (\s -> s {lookingUp = Just out {again = True}})
        Nothing -> unless (null logins || waitsForPage st.input) $ do
          modify (\s -> s {lookingUp = Just LookingUp {ticket, again = False}})
          void . H.fork $ do
            answer <- H.async (attempt (Body.askPeople st.input.page space logins))
            again <-
              state $ \s ->
                let kept = case answer of
                      Right l | s.underTicket == ticket -> Body.learned logins l s.known
                      _ -> s.known
                 in (maybe False (\o -> o.again) s.lookingUp, s {known = kept, lookingUp = Nothing})
            when again resolvePeople

-- | Whether two inputs show the same thing, the cursor's line aside: the
-- same draft, shown the same way, measured or not, with a cursor or
-- without. The cursor's line is compared by its slide ('cursorSlideIn').
same :: Input -> Input -> Bool
same a b = sameDraft a b && a.slides == b.slides && a.measureFits == b.measureFits && isJust a.cursorLine == isJust b.cursorLine

-- | Whether two inputs hold the same draft, read in the same place, at the
-- same revision of the wiki, whichever slides they show. (The router, the
-- one part of the context that cannot be compared, is the application's
-- only one.)
sameDraft :: Input -> Input -> Bool
sameDraft a b =
  a.title == b.title
    && a.page == b.page
    && a.body == b.body
    && a.titled == b.titled
    && a.place.context.revision == b.place.context.revision
    && a.place.context.session == b.place.context.session
    && a.place.context.sessionNumber == b.place.context.sessionNumber
    && a.place.context.spaces == b.place.context.spaces
    && a.place.space == b.place.space
    && a.place.pages == b.place.pages
    && a.place.path == b.place.path
    && a.place.attachments == b.place.attachments
    && a.place.urls == b.place.urls
    && a.place.downloads == b.place.downloads
    && a.place.frames == b.place.frames
    && a.place.people == b.place.people
