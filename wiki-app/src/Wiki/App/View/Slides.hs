{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The slides view: a presentation ("Wiki.Core.PageKind") presented as
-- slides ("Wiki.Core.Slides"), for anyone who may read the page. A
-- document's address here shows a note that it is a document, with a
-- link to it: the kind decides how a page is shown. It shows one slide at a time over the
-- whole window, or full screen, with the speaker's notes below it on
-- request, an overview of every slide, and a print stylesheet that puts
-- each slide on its own page, so that the browser's "Save as PDF" turns
-- the deck into a file.
--
-- A slide may be shown in steps ("Wiki.Core.Slides"): the next key shows
-- the slide's next step before the next slide, and the previous key hides
-- the last step shown before it goes back to the slide before, which it
-- shows whole. All of a slide's content is in the page from its first
-- step; what a later step shows is hidden with @visibility: hidden@
-- ('showingStep'), so the content shown already stays where it is, and
-- fades in when its step comes (without the fade where the reader asks
-- for reduced motion). The overview and the print show whole slides,
-- unless "each step on its own page" is ticked: then the print has a page
-- for each step, made of a copy of the slide at that step.
--
-- It fetches the page from the backend as the page view does ('getPage'),
-- so it is refused where the page is, and for the same reasons. The slides
-- are the page's Markdown rendered as the page is ("Wiki.App.View.Body"):
-- the same links and the same islands. The islands are drawn once, on
-- every slide, when the deck is shown, so that moving between slides draws
-- nothing and printing finds every slide drawn.
--
-- Every slide is in the page, the one shown with the class @current@; the
-- stylesheet (@web/style.css@) hides the others. It also scales a slide to
-- the window: its text is sized in units of the slide's width, so a slide
-- looks the same in a window, on a projector and on paper.
--
-- The keys work anywhere on the page, which the view covers: → ↓ Space
-- PageDown Enter for the next step or slide, ← ↑ PageUp Backspace
-- Shift+Space for the previous one, Home for the first slide, End for the
-- last one, whole, @f@ for full screen (Escape, the browser's own key,
-- leaves it), @n@ or @s@ for the notes, @o@ for the overview, and Escape
-- to close the overview. They are
-- received through haskell-halogen's window emitter ('Window.keyDown'),
-- subscribed to while the view is shown. Each is recognised while the
-- browser dispatches it (@jsbits/slides.js@), so that the browser does not
-- also scroll for one of them. A key typed into a field, Space or Enter on
-- a button or a link (which activates it), and a key with Ctrl, Alt or Cmd
-- held are left to the browser. A swipe to the left or the right on a
-- touch screen goes on or back as the keys do. The view takes focus when
-- it is shown, so that Tab starts among its controls.
--
-- The slide and the step shown are in the address (@?slide=3&step=2@,
-- 'PageSlides'), so that a reload or a link returns to them. Moving between
-- slides and steps replaces the address rather than adding to the session
-- history: the browser's Back leaves the slides, as it leaves a page
-- however far it was scrolled.
--
-- = The notes window
--
-- "Notes window" opens the speaker's notes in a small window of their own
-- (WP5.150 of docs/PLAN.md, "Wiki.App.View.SpeakerNotes"), which the
-- speaker can move to another screen. The view and that window speak on
-- the browser's channel between the wiki's windows, named by the page
-- ("Wiki.App.NotesChannel"), joined while the view is shown. After each
-- move, and once the page is loaded, the view says where it is; it answers
-- a window that asks; it moves when a window asks it to, by the rule its
-- own keys follow ("Wiki.App.View.SpeakerNotes.Machine"'s 'goes'); and it
-- says that it closed when it goes, or goes to another page. Only the
-- slide's and the step's numbers pass, never the page's text: the window
-- reads the page itself. The view is not a machine (decision 82 of
-- docs/PLAN.md): the rules of what it posts and what it does with what it
-- hears are pure, in "Wiki.App.View.SpeakerNotes.Machine", and run here in
-- the step that decides them.
module Wiki.App.View.Slides
  ( Input (..)
  , Slots
  , component

    -- * What the notes window shares
  , Loaded (..)
  , fetch
  , shapeOf
  , Command (..)
  , commandOf

    -- * Slides as cards
  , slideCard
  , fitTitle
  , deckClasses
  , position
  )
where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.UUID (MonadUUID)
import Data.Coerce (coerce)
import Data.List (zip3)
import Data.Text qualified as T
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Halogen.JSBits.Promise (JSError)
import Halogen.Query.Event.Window qualified as Window
import Halogen.Router (Follow)
import Halogen.Router qualified as Router
import Halogen.Subscription (Emitter)
import Halogen.Subscription qualified as HS
import Halogen.TH (hh)
import Halogen.VDom.DOM.Monad.Class (MonadBrowserDOM)
import Protolude hiding (State)
import Web.DOM.Element qualified as Element
import Web.DOM.Internal.Types (Element (..), HTMLElement (..))
import Web.Event.Event (Event (..), EventType (..), defaultPreventedNow, preventDefault)
import Web.Event.Event qualified as Event
import Web.HTML.HTMLElement qualified as HTMLElement
import Web.HTML.Window qualified as HTMLWindow
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent qualified as KeyboardEvent
import Web.UIEvent.TouchEvent (TouchEvent (..))
import Web.UIEvent.TouchEvent qualified as TouchEvent
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), UrlOwner, WikiError (..), noUrlOwner)
import Wiki.App.Backend.Notifications (MonadNotifications)
import Wiki.App.Browser (ArticleLink, followArticleLink)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.NotesChannel (Joined (..), NotesLink (..))
import Wiki.App.Route (Route (..))
import Wiki.App.View.Body qualified as Body
import Wiki.App.View.Common
import Wiki.App.View.SpeakerNotes.Machine (Asked (..), Go, Message (..), Shape, announce, decodeMessage, encodeMessage, goes, notesKey, presentationHears)
import Wiki.App.View.SpeakerNotes.Machine qualified as Notes
import Wiki.Core.Markdown (parseMarkdown)
import Wiki.Core.Page (Page (attachments, body, id, kind, title), PageSummary)
import Wiki.Core.PageKind (isPresentation)
import Wiki.Core.Slides (Aspect (..), Deck (..), DeckOptions (..), Fit (..), RenderedSlide (..), Slide (..), SlideTitle (..), deckOf, fitName, showingStep, sizeClass, themeName)
import Wiki.Core.Slug (Slug)
import Wiki.Core.Space (Space (id))
import Wiki.Core.Version (Author)

-- | The slides view's input: the page at a path in a space the shell has
-- loaded, with the space's pages (for the links between them), the
-- requested slide and step of it, each counted from 1, how the view
-- reaches the notes window ("Wiki.App.NotesChannel"), and the route the
-- shell shows the view for.
data Input = Input
  { context :: Context
  , space :: Space
  , pages :: [PageSummary]
  , path :: [Slug]
  , slide :: Int
  , step :: Int
  , link :: NotesLink
  , route :: Route
  -- ^ The route the shell shows the view for, as the router gave it. An
  -- old address of the page (with the home page's slug first) gives a
  -- route whose path is not 'path', which the shell has made the page's
  -- path as it is now.
  }

type Slots = Body.IslandSlots

data Loaded
  = Loading
  | Failed WikiError
  | -- | The page is a document, which is not presented
    -- ("Wiki.Core.PageKind"): the view says so, with a link to it.
    NotPresentation Page
  | -- | The page, the URL of each of its attachments, the page as slides,
    -- and the people it mentions ("Wiki.App.View.Body").
    Ready Page Body.Addresses Deck (Map Text Author)

data State = State
  { input :: Input
  , loaded :: Loaded
  , current :: Int
  -- ^ The slide shown, counted from 1, within the deck once it is loaded.
  , step :: Int
  -- ^ The step of the slide shown, counted from 1, within the slide's
  -- steps once the deck is loaded.
  , notesOpen :: Bool
  -- ^ Whether the speaker's notes are shown below the slide.
  , overview :: Bool
  -- ^ Whether every slide is shown, small, to pick one.
  , printNotes :: Bool
  -- ^ Whether printing puts each slide's notes under it.
  , printSteps :: Bool
  -- ^ Whether printing puts each step of a slide on a page of its own.
  , asked :: [(Int, Int)]
  -- ^ The slides and steps this view has put in the address, latest
  -- first. The shell passes them back in the input, and they are not
  -- places to go to: the view is there already, or has moved on.
  , view :: H.RefLabel
  , touch :: Maybe (Double, Double)
  -- ^ Where a touch on the slides started.
  , owners :: Body.Owners
  -- ^ Who holds the addresses of the page's attachments: the fetch shown,
  -- and those not answered yet ("Wiki.App.View.Body"'s 'Body.Owners'),
  -- every one of them let go when the view goes to another page or
  -- closes.
  , joined :: Maybe (Joined, H.SubscriptionId)
  -- ^ The view's place on the channel to the notes window of its page,
  -- and the subscription its messages come through: joined when the view
  -- starts, and left when it closes or goes to another page.
  , said :: Maybe (Int, Int)
  -- ^ The slide and the step the view last said on the channel that it
  -- shows: it says so again only when it moves.
  , blocked :: Maybe Text
  -- ^ The notes window's address, when the browser blocked the window
  -- "Notes window" asked for: the view offers it as a link instead, until
  -- a window opens.
  }

-- | The command a key is for ('commandOf').
data Command = Next | Previous | ToFirst | ToLast | Choose | ToggleFullscreen | ToggleNotes | ToggleOverview | Leave
  deriving stock (Eq, Show)

data Action
  = Initialize
  | Finalize
  | Receive Input
  | Followed (Follow Route)
  | FollowLink ArticleLink
  | Key Command
  | Picked Int
  | TouchStart Double Double
  | TouchEnd Double Double
  | SetPrintNotes Bool
  | SetPrintSteps Bool
  | Print
  | Retry
  | Heard Text
  | OpenNotes

component :: forall query m. (MonadLoad m, MonadNotifications m, MonadIslands m, MonadUUID m, MonadBrowserDOM m, MonadUnliftIO m) => H.Component query Input ViewOutput m
component =
  H.mkComponent
    H.ComponentSpec
      { -- Loaded at once rather than in 'Initialize', so that the first
        -- render is the deck the prerender shows (see "Wiki.App.Shell"),
        -- over a backend that can ('atOnce'); otherwise in 'Initialize'.
        initialState = \input -> do
          view <- H.newRefLabel "slides"
          loaded <- fromMaybe Loading <$> atOnce (fetch noUrlOwner input.space input.path)
          let (current, step) = within loaded (input.slide, input.step)
          pure
            State
              { input
              , loaded
              , current
              , step
              , notesOpen = False
              , overview = False
              , printNotes = False
              , printSteps = False
              , asked = []
              , view
              , touch = Nothing
              , owners = Body.ownersOf noUrlOwner
              , joined = Nothing
              , said = Nothing
              , blocked = Nothing
              }
      , render
      , eval =
          H.mkEval
            H.defaultEval
              { H.handleAction = handleAction
              , H.initialize = Just Initialize
              , H.finalize = Just Finalize
              , H.receive = Just . Receive
              }
      }
  where
    render :: State -> H.ComponentHTML Action Slots m
    render st = case st.loaded of
      Loading -> [hh|<p class="loading">Loading…</p>|]
      Failed e -> failureView e Retry
      NotPresentation page ->
        [hh|
          <div class="slides-not-presentation" role="note">
            <p>“{{ page.title }}” is a document, not a presentation, so it is not shown as slides.</p>
            {{ back st.input }}
          </div>
        |]
      Ready page addresses deck people ->
        let place = Body.Place {context = st.input.context, space = st.input.space, pages = st.input.pages, path = st.input.path, attachments = page.attachments, urls = addresses.urls, downloads = addresses.downloads, frames = addresses.frames, people}
            count = length deck.slides
            -- The slide shown at its step; every other slide whole. The
            -- copies for printing come after the slides in the document
            -- rendered, so that the slides' islands keep their keys when
            -- the copies come and go.
            shown = [showingStep (if n == st.current && not st.overview then st.step else s.steps) s | (n, s) <- zip [1 ..] deck.slides]
            copies = [(n, k, showingStep k Slide {title = s.title, body = s.body, notes = [], steps = s.steps, size = s.size}) | st.printSteps, (n, s) <- zip [1 ..] deck.slides, k <- [1 .. s.steps - 1]]
            (rendered, renderedCopies) = splitAt count (Body.slides place deck {slides = shown <> [c | (_, _, c) <- copies]})
            frames = zip3 [1 ..] deck.slides rendered
            copiesOf n = [(k, c, html) | ((m, k, c), html) <- zip copies renderedCopies, m == n]
         in [hh|
              <div
                ref={{ st.view }}
                class="slides-view {{ viewClasses st deck }}"
                {{ [attr "tabindex" "-1", attr "role" "region", attr "aria-label" (page.title <> ", as slides")] }}
              >
                <div
                  class="slides-stage"
                  {{ Body.followingLinks FollowLink place }}
                  {{ HE.handler' (EventType "touchstart") (touchAt TouchStart) }}
                  {{ HE.handler' (EventType "touchend") (touchAt TouchEnd) }}
                >
                  {% for (n, s, html) in frames %}
                    {% for (k, c, copy) in copiesOf n %}
                      {{ stepCopy page count n k c copy }}
                    {% end %}
                    {{ slideFrame st page count n s html }}
                  {% end %}
                </div>
                {{ progress st count }}
                {{ controls st count }}
              </div>
            |]

    slideFrame :: State -> Page -> Int -> Int -> Slide -> RenderedSlide (H.ComponentSlot Slots m Action) Action -> H.ComponentHTML Action Slots m
    slideFrame st page count n s html =
      [hh|
        <div class="slide-frame{% if n == st.current %} current{% end %}" data-slide={{ show n :: Text }} onClick={{ const (Picked n) }}>
          <div class="slide-slot">{{ slideSection page.title count n ("Slide " <> position n count) s html }}</div>
          {% if not (null s.notes) %}
            <aside class="slide-notes page-body" aria-label="Notes">{{ html.notes }}</aside>
          {% end %}
        </div>
      |]

    -- A copy of a slide at one of its steps before the last, for the print
    -- with each step on its own page: hidden on the screen, printed before
    -- the slide itself, which is printed whole.
    stepCopy :: Page -> Int -> Int -> Int -> Slide -> RenderedSlide (H.ComponentSlot Slots m Action) Action -> H.ComponentHTML Action Slots m
    stepCopy page count n k s html =
      [hh|
        <div class="slide-frame slide-step-copy" data-slide={{ show n :: Text }} data-step={{ show k :: Text }}>
          <div class="slide-slot">{{ slideSection page.title count n ("Slide " <> position n count <> ", step " <> show k) s html }}</div>
        </div>
      |]

    progress :: State -> Int -> H.ComponentHTML Action Slots m
    progress st count =
      [hh|
        <div class="slides-progress" {{ [attr "role" "progressbar", attr "aria-label" "Progress", attr "aria-valuemin" "1", attr "aria-valuemax" (show count), attr "aria-valuenow" (show st.current)] }}>
          <div class="slides-progress-bar" {{ [HP.styleText ("width: " <> percent st.current count)] }}></div>
        </div>
      |]

    controls :: State -> Int -> H.ComponentHTML Action Slots m
    controls st count =
      [hh|
        <nav class="slides-controls" aria-label="Slides">
          {{ back st.input }}
          <button type="button" class="slides-previous" disabled={{ (st.current, st.step) <= (1, 1) }} title="Back (←)" aria-label="Back" onClick={{ const (Key Previous) }}>‹</button>
          <span class="slides-position" role="status">{{ position st.current count }}</span>
          <button type="button" class="slides-next" disabled={{ st.current >= count && st.step >= stepsOf st.loaded st.current }} title="Next (→)" aria-label="Next" onClick={{ const (Key Next) }}>›</button>
          <button type="button" class="slides-notes-toggle" aria-pressed={{ ariaBool st.notesOpen }} title="Show the speaker's notes under the slide, in this window (n)" onClick={{ const (Key ToggleNotes) }}>Notes under the slide</button>
          <button type="button" class="slides-notes-window" title="Open the speaker's notes in a window of their own, which you can move to another screen: it follows the slides, and its arrows move them" onClick={{ const OpenNotes }}>Notes window</button>
          <button type="button" class="slides-overview-toggle" aria-pressed={{ ariaBool st.overview }} title="All slides (o)" onClick={{ const (Key ToggleOverview) }}>Overview</button>
          <button type="button" class="slides-fullscreen" title="Full screen (f)" onClick={{ const (Key ToggleFullscreen) }}>Full screen</button>
          <button type="button" class="slides-print" title="Print, or save as PDF" onClick={{ const Print }}>Print</button>
          <label class="slides-print-notes"><input type="checkbox" checked={{ st.printNotes }} onChecked={{ SetPrintNotes }}> with notes</label>
          <label class="slides-print-steps"><input type="checkbox" checked={{ st.printSteps }} onChecked={{ SetPrintSteps }}> each step on its own page</label>
          {% for address in maybeToList st.blocked %}
            <p class="slides-notes-blocked" role="status">The browser blocked the notes window. <a href={{ address }} target="_blank" rel="noopener">Open the notes in a new tab</a></p>
          {% end %}
        </nav>
      |]

    back :: Input -> H.ComponentHTML Action Slots m
    back input =
      Router.link
        input.context.router
        Followed
        (documentRoute input.context input.space.id (Page (spacePathOf input.context.spaces input.space.id) input.path))
        [HP.class_ "button slides-back"]
        [HH.text "Back to page"]

    touchAt :: (Double -> Double -> Action) -> Event -> Maybe Action
    touchAt make event = do
      touch <- TouchEvent.firstChangedTouch (TouchEvent event)
      Just (make touch.clientX touch.clientY)

    handleAction :: Action -> H.HalogenM State Action Slots ViewOutput m ()
    handleAction = \case
      -- The keys are listened to from now until the view goes away, which
      -- unsubscribes. The subscription is made in 'H.liftEffect', before
      -- the load can wait, so that no key pressed meanwhile is missed. The
      -- page was loaded with the initial state, and the shell is told; or
      -- it is loaded now.
      Initialize -> do
        keys <- H.liftEffect slideKeys
        void $ H.subscribe (Key <$> keys)
        joinNotes
        gets (\st -> st.loaded) >>= \case
          Loading -> load
          _ -> do
            announceHere
            focusView
            H.raise Loaded
      Finalize -> do
        Body.releaseOwned ownersOf' setOwners
        leaveNotes
        H.liftEffect (liftIO exitFullscreen)
      Retry -> do
        modify (\st -> st {loaded = Loading})
        load
      Receive input -> do
        st <- get
        let old = st.input
            elsewhere = old.space.id /= input.space.id || old.path /= input.path
        put st {input}
        case () of
          _
            | elsewhere -> do
                Body.releaseOwned ownersOf' setOwners
                -- The notes window of the page left says so; the next
                -- page's channel is another.
                leaveNotes
                modify (\s -> s {loaded = Loading, current = 1, step = 1, notesOpen = False, overview = False, asked = [], said = Nothing, blocked = Nothing})
                joinNotes
                load
            | old.context.revision /= input.context.revision -> load
            -- Another slide or step in the address: the shell waits to
            -- learn that it is shown (a render of the shell passes the same
            -- input again, which needs no reply). The view goes to it,
            -- unless the view put it there itself, in which case it is
            -- already there or has moved on; a place from elsewhere (a
            -- link) is gone to.
            | (input.slide, input.step) /= (old.slide, old.step) -> do
                let wanted = (input.slide, input.step)
                -- This view requested it: the oldest request for it is
                -- answered, and the requests before that were already.
                if wanted `elem` st.asked
                  then
                    modify (\s -> s {asked = reverse (drop 1 (dropWhile (/= wanted) (reverse s.asked)))})
                  else modify (\s -> let (current, step) = within s.loaded wanted in s {current, step, asked = []})
                announceHere
                H.raise Loaded
            | otherwise -> pass
      Followed f -> gets (\st -> st.input.context.router) >>= (`Router.follow` f)
      FollowLink target -> do
        router <- gets (\st -> st.input.context.router)
        H.liftEffect (followArticleLink router target)
      Key command -> do
        st <- get
        case command of
          Next -> goTo (forward st)
          Previous -> goTo (backward st)
          ToFirst -> goTo (moving Notes.First st)
          ToLast -> goTo (moving Notes.Last st)
          Choose
            | st.overview -> modify (\s -> s {overview = False})
            | otherwise -> goTo (forward st)
          ToggleFullscreen -> H.getRef st.view >>= traverse_ (H.liftEffect . liftIO . toggleFullscreen)
          ToggleNotes -> modify (\s -> s {notesOpen = not s.notesOpen})
          ToggleOverview -> modify (\s -> s {overview = not s.overview})
          Leave -> modify (\s -> s {overview = False})
      -- A slide clicked in the overview is the one to show; a click on the
      -- slide shown, outside the overview, is only a click.
      Picked n ->
        gets (\st -> st.overview) >>= \case
          True -> do
            modify (\s -> s {overview = False})
            goTo (n, 1)
          False -> pass
      TouchStart x y -> modify (\st -> st {touch = Just (x, y)})
      -- A swipe: further across than up or down, and far enough not to be
      -- a tap. Leftwards goes forward, as when turning a page.
      TouchEnd x y -> do
        started <- gets (\st -> st.touch)
        modify (\st -> st {touch = Nothing})
        for_ started $ \(x0, y0) -> do
          let dx = x - x0
          when (abs dx > 50 && abs dx > abs (y - y0)) $
            get >>= \st -> goTo (if dx < 0 then forward st else backward st)
      SetPrintNotes b -> modify (\st -> st {printNotes = b})
      SetPrintSteps b -> modify (\st -> st {printSteps = b})
      Print -> H.liftEffect (liftIO (HTMLWindow.window >>= \w -> w.print))
      -- A message on the notes window's channel: a window that asks where
      -- the view is hears it at once; a move it asks for is made as the
      -- view's own key makes it. Anything else, from another presentation
      -- of the page or not the wiki's, is not for this view.
      Heard raw -> for_ (presentationHears =<< decodeMessage raw) $ \case
        WhereAreYou -> do
          now <- state $ \st -> case st.loaded of
            Ready {} -> let at = (st.current, st.step) in (Just at, st {said = Just at})
            _ -> (Nothing, st)
          for_ now (postNotes . uncurry At)
        -- A move asked while the address shows this presentation; one
        -- asked after the reader left it (Back, a link), whose new view
        -- has not come yet, is dropped: 'goTo' writes the address only
        -- while it is still this presentation's.
        Move go -> handleAction (Key (keyOf go))
      -- The notes window of the page, opened from this click, or brought
      -- forward if this tab opened it and it is still open: one window for
      -- each page, kept under the key that names the page's channel. A
      -- browser that blocks it opens none: the view
      -- then offers the notes' address as a link, which opens a tab on a
      -- click.
      OpenNotes -> do
        input <- gets (\st -> st.input)
        let address = Router.href input.context.router (documentRoute input.context input.space.id (SpeakerNotes (spacePathOf input.context.spaces input.space.id) input.path))
        opened <- H.liftEffect (liftIO (input.link.openWindow address (notesKeyOf input)))
        modify (\st -> st {blocked = if opened then Nothing else Just address})

    -- Show a slide at a step, and put them in the address, replacing the
    -- ones there. The address is written on the loop, without a wait, in
    -- the step that decided it ('H.liftEffect'). Written through 'H.async',
    -- on a thread of its own, it came after whatever ran meanwhile: a
    -- reader who had left the slides (Back, a link) was taken back to
    -- them, as the router takes a write to the address for a route to go
    -- to. For the same reason the address is written only if it still
    -- shows this presentation, read in the same step: a move the notes
    -- window asked for can arrive after the reader left the slides and
    -- before this view is told. Then the view does not move. The address
    -- shows this presentation when its route is the one the shell showed
    -- the view for, at any slide (an old address's included), or the one
    -- the view writes, before the shell has passed that one on.
    goTo :: (Int, Int) -> H.HalogenM State Action Slots ViewOutput m ()
    goTo wanted = do
      st <- get
      let (n, k) = within st.loaded wanted
          input = st.input
          router = input.context.router
          target = documentRoute input.context input.space.id (PageSlides (spacePathOf input.context.spaces input.space.id) input.path n k)
      when ((n, k) /= (st.current, st.step)) $ do
        put st {current = n, step = k, asked = take 20 ((n, k) : st.asked)}
        wrote <- H.liftEffect $ do
          now <- Router.current router
          let here = sameDeck now input.route || sameDeck now target
          when here (Router.redirect router target)
          pure here
        if wrote then announceHere else put st

    -- Join the channel to the notes window of the page shown, with the
    -- farewell the browser posts if the tab closes before the view does.
    -- On the loop, without a wait, so that the view cannot close between
    -- joining and keeping its place, which 'leaveNotes' then leaves.
    joinNotes :: H.HalogenM State Action Slots ViewOutput m ()
    joinNotes = do
      input <- gets (\st -> st.input)
      channel <- H.liftEffect (liftIO HS.create)
      subscription <- H.subscribe (Heard <$> channel.emitter)
      joined <- H.liftEffect (liftIO (input.link.join (notesKeyOf input) (encodeMessage Closed) (HS.notify channel.listener)))
      modify (\st -> st {joined = Just (joined, subscription)})

    -- Say on the channel that the view has closed, and leave it.
    leaveNotes :: H.HalogenM State Action Slots ViewOutput m ()
    leaveNotes =
      gets (\st -> st.joined)
        >>= traverse_
          ( \(joined, subscription) -> do
              modify (\st -> st {joined = Nothing})
              H.unsubscribe subscription
              H.liftEffect (liftIO (joined.post (encodeMessage Closed) >> joined.leave))
          )

    -- Say on the channel where the view is, if the deck is loaded and the
    -- view has not said it already: decided and posted in one step. A page
    -- read again that failed, or is no longer a presentation, shows no
    -- slide: the view says that the presentation closed, if it had said
    -- where it was, and says it again once it shows a deck.
    announceHere :: H.HalogenM State Action Slots ViewOutput m ()
    announceHere = do
      message <- state $ \st -> case st.loaded of
        Ready {} | Just m <- announce st.said (st.current, st.step) -> (Just m, st {said = Just (st.current, st.step)})
        Ready {} -> (Nothing, st)
        Loading -> (Nothing, st)
        _ | isJust st.said -> (Just Closed, st {said = Nothing})
        _ -> (Nothing, st)
      traverse_ postNotes message

    postNotes :: Message -> H.HalogenM State Action Slots ViewOutput m ()
    postNotes message = gets (\st -> st.joined) >>= traverse_ (\(joined, _) -> H.liftEffect (liftIO (joined.post (encodeMessage message))))

    -- Focus into the view, where Tab then finds its controls.
    ownersOf' :: State -> Body.Owners
    ownersOf' st = st.owners

    setOwners :: Body.Owners -> State -> State
    setOwners owners st = st {owners}

    focusView :: H.HalogenM State Action Slots ViewOutput m ()
    focusView = gets (\st -> st.view) >>= H.getRef >>= traverse_ (H.liftEffect . liftIO . HTMLElement.focusWithoutScrolling . coerce)

    load :: H.HalogenM State Action Slots ViewOutput m ()
    load = do
      input <- gets (\st -> st.input)
      owner <- Body.beginOwned ownersOf' setOwners
      -- A backend that cannot be reached, at any of the read's asks, gives
      -- 'Failed', which offers to try again.
      loaded <- either Failed identity <$> H.async (attempt (fetch owner input.space input.path))
      -- Only if the requested page is still the one to show: another
      -- navigation may have overtaken this load, whose addresses are then
      -- let go.
      now <- gets (\st -> st.input)
      if now.space.id /= input.space.id || now.path /= input.path
        then Body.settleOwned ownersOf' setOwners owner False
        else do
          Body.settleOwned ownersOf' setOwners owner True
          modify $ \st ->
            let (current, step) = within loaded (if null st.asked then (now.slide, now.step) else (st.current, st.step))
             in st {loaded, current, step}
          announceHere
          focusView
          H.raise Loaded

-- | The slides' keys pressed anywhere on the page, as commands.
--
-- Whether a key is one of them is decided in the window's listener, while
-- the browser dispatches the key, and the browser is told there not to
-- take its own action for it (Space and the arrows would scroll), before
-- the command is passed to the component. The command's action may run
-- later, if the tree is busy when the key arrives, and preventing the
-- default from there would then be too late.
slideKeys :: (MonadBrowserDOM n, MonadUnliftIO n) => n (Emitter IO Command)
slideKeys = do
  HS.Emitter register <- Window.keyDown
  pure . HS.makeEmitter $ \push -> do
    HS.Subscription stop <- register $ \pressed -> do
      for_ (commandOf pressed) $ \command -> do
        preventDefault (KeyboardEvent.toEvent pressed)
        push command
    pure stop

-- | Which of the slides' commands a keydown is for, if any: forward and
-- back, the first and the last slide, Enter (the slide picked in the
-- overview, or the next), full screen, the notes, the overview, and
-- Escape, which leaves the overview. Keys with Ctrl, Alt or Cmd held are
-- the browser's (Ctrl+P prints, Alt+Left goes back), and so is a key
-- typed into a field, and Space or Enter on a button or a link, which
-- press it. It is asked by the window's listener, which hears a key after
-- every element's own: a key one of them has handled already, and kept
-- from the browser, is theirs.
commandOf :: KeyboardEvent -> Maybe Command
commandOf pressed
  | T.null pressed.key || defaultPreventedNow event = Nothing
  | pressed.ctrlKey || pressed.metaKey || pressed.altKey = Nothing
  | inside "input:not([type=checkbox]), textarea, select, [contenteditable]" = Nothing
  | otherwise = case pressed.key of
      " "
        | pressable -> Nothing
        | pressed.shiftKey -> Just Previous
        | otherwise -> Just Next
      "Enter"
        | pressable -> Nothing
        | pressed.shiftKey -> Just Previous
        | otherwise -> Just Choose
      "Home" -> Just ToFirst
      "End" -> Just ToLast
      "Escape" -> Just Leave
      key
        | key `elem` ["ArrowRight", "ArrowDown", "PageDown"] -> Just Next
        | key `elem` ["ArrowLeft", "ArrowUp", "PageUp", "Backspace"] -> Just Previous
        | key `elem` ["f", "F"] -> Just ToggleFullscreen
        | key `elem` ["n", "N", "s", "S"] -> Just ToggleNotes
        | key `elem` ["o", "O"] -> Just ToggleOverview
        | otherwise -> Nothing
  where
    event = KeyboardEvent.toEvent pressed
    target = Event.target event >>= Element.fromEventTarget
    inside selector = isJust (target >>= (`Element.closestNow` selector))
    pressable = inside "button, a[href], summary, input"

-- | The view full screen, or the page back from full screen if anything
-- is. A browser that will not (no user gesture, or not allowed in a frame)
-- refuses, which is ignored: the slides fill the window anyway.
toggleFullscreen :: Element -> IO ()
toggleFullscreen view = do
  w <- HTMLWindow.window
  full <- w.document.fullscreenElement
  void . try @JSError $ if isJust full then void w.document.exitFullscreen else void view.requestFullscreen

-- | Leave full screen, if the page is.
exitFullscreen :: IO ()
exitFullscreen = do
  w <- HTMLWindow.window
  whenM (isJust <$> w.document.fullscreenElement) (void (try @JSError (void w.document.exitFullscreen)))

-- | Fetch the page at a path in a space, with the URL of each of its
-- attachments, and as slides; or the reason it cannot be shown. Markdown
-- that cannot be parsed (which CommonMark makes rare) becomes one slide
-- that says so. The slides view and the notes window
-- ("Wiki.App.View.SpeakerNotes") both read the page with it, with the
-- reader's rights and, in an encrypted space, the reader's key. The people
-- the page mentions are looked up as the page read says
-- ('Body.askPeople'), not as the space given says: the space may
-- have been encrypted since. A lookup that could not reach the server for
-- some of them fails the read as the server not reached: the view offers
-- to read again, and the read asks them again.
fetch :: (MonadLoad n, MonadNotifications n) => UrlOwner -> Space -> [Slug] -> n Loaded
fetch owner space path =
  getPage space.id path >>= \case
    Left e -> pure (Failed e)
    Right page
      | not (isPresentation page.kind) -> pure (NotPresentation page)
    Right page -> do
      addresses <- Body.attachmentAddresses owner page.attachments
      looked <- Body.askPeople (Just page.id) space (Body.unasked Body.noPeople [page.body])
      pure $
        if null looked.unanswered
          then Ready page addresses (either unreadable deckOf (parseMarkdown page.body)) looked.found
          else Failed (Unreachable "The people the presentation mentions could not be looked up.")
  where
    unreadable _ = deckOf []

-- | A slide as the page shows it: its title in a bar, its body, and a
-- footer with the presentation's title and the slide's number out of the
-- total, labelled for a screen reader. A slide whose heading names a size
-- of text has the size's class, which sets the size on the slide in place
-- of the deck's ('deckClasses'). Every place a slide is drawn draws it
-- here.
slideSection :: Text -> Int -> Int -> Text -> Slide -> RenderedSlide w i -> HH.HTML w i
slideSection pageTitle count n label s html =
  [hh|
    <section class="slide{% if titlePage %} slide-title-page{% end %}{% if isNothing s.title %} slide-untitled{% end %}{{ sized }}" {{ [attr "aria-label" label] }}>
      {% if isJust s.title %}
        <header class="slide-title">{{ html.title }}</header>
      {% end %}
      <div class="slide-body page-body">{{ html.body }}<span class="slide-end" aria-hidden="true"></span></div>
      <footer class="slide-footer"><span class="slide-footer-title">{{ pageTitle }}</span><span class="slide-number">{{ position n count }}</span></footer>
    </section>
  |]
  where
    titlePage = maybe False (\t -> t.level == 1) s.title
    sized = maybe "" ((" " <>) . sizeClass) s.size

-- | 'slideCard' is a slide shown as a card, as the editor's preview shows
-- it (WP5.97 of docs/PLAN.md): the slide laid out 1024 CSS pixels wide, of
-- its shape and look, scaled to the card ('slide-scaled'), with whether
-- its content fits ('Fit') and its notes under it. A card not shown is
-- laid out all the same, off the pane, so that it is measured. Inside an
-- element with the deck's classes ('deckClasses'), which set the shape and
-- the colours.
slideCard :: Text -> Int -> Int -> Bool -> Fit -> Slide -> RenderedSlide w i -> HH.HTML w i
slideCard pageTitle count n shown fit s html =
  [hh|
    <div class="slide-frame slide-fit-{{ fitName fit }}{% if not shown %} slide-offstage{% end %}" data-slide={{ show n :: Text }}>
      <span class="slide-fit" {{ [attr "title" (fitTitle fit)] }}></span>
      <div class="slide-scaled"><div class="slide-slot">{{ slideSection pageTitle count n ("Slide " <> position n count) s html }}</div></div>
      {% if not (null s.notes) %}
        <aside class="slide-notes page-body" aria-label="Notes">{{ html.notes }}</aside>
      {% end %}
    </div>
  |]

-- | What a slide's mark of its fit says, on hover.
fitTitle :: Fit -> Text
fitTitle = \case
  Unmeasured -> "Not measured yet"
  Fits -> "Fits on the slide"
  Tight -> "May be cut slightly: less than half a line to spare, or up to a line beyond the slide"
  Overflowing -> "Cut: more than a line beyond the slide"

-- | A deck's classes: its theme, its shape and the size of its text,
-- which set the colours, the shape and the font sizes of its slides. Every
-- place a deck is drawn (the slides view, the editor's preview, a viewer
-- in a page) puts them on the element around its slides.
deckClasses :: Deck -> Text
deckClasses deck =
  T.unwords
    [ "slides-theme-" <> themeName deck.options.theme
    , case deck.options.aspect of
        Wide -> "slides-wide"
        Standard -> "slides-standard"
    , sizeClass deck.options.size
    ]

-- | A slide's number out of the total, as the footer and the controls
-- write it.
position :: Int -> Int -> Text
position n count = show n <> " / " <> show count

-- | The deck as stepping sees it ("Wiki.App.View.SpeakerNotes.Machine"'s
-- 'Shape'): how many steps each slide has; none before the deck is
-- loaded, which steps as one slide of one step.
shapeOf :: Loaded -> Shape
shapeOf = \case
  Ready _ _ deck _ -> map (\s -> s.steps) deck.slides
  _ -> []

-- | How many steps a slide has, by its number.
stepsOf :: Loaded -> Int -> Int
stepsOf = Notes.stepsAt . shapeOf

-- | A slide and a step brought within the deck's range and the slide's.
within :: Loaded -> (Int, Int) -> (Int, Int)
within = Notes.within . shapeOf

-- | Where a move goes from the slide and the step shown, by the rule the
-- keys and the notes window share ('goes').
moving :: Go -> State -> (Int, Int)
moving go st = goes go (shapeOf st.loaded) (st.current, st.step)

-- | Where the next key goes: the next step, or else the next slide's first.
forward :: State -> (Int, Int)
forward = moving Notes.Next

-- | Where the previous key goes: the step before, or else the slide
-- before, whole.
backward :: State -> (Int, Int)
backward = moving Notes.Previous

-- | The key of the presentation that makes a move a notes window asks for.
keyOf :: Go -> Command
keyOf = \case
  Notes.Next -> Next
  Notes.Previous -> Previous
  Notes.First -> ToFirst
  Notes.Last -> ToLast

-- | Whether two routes show the same presentation, at any slide and step.
sameDeck :: Route -> Route -> Bool
sameDeck = curry $ \case
  (PageSlides s p _ _, PageSlides s' p' _ _) -> s == s' && p == p'
  (HomeSlides _ _, HomeSlides _ _) -> True
  _ -> False

-- | The name of the channel to the notes window of the page shown, which
-- is also the key the tab keeps that window under ('notesKey'): under the wiki's own address,
-- its front page's.
notesKeyOf :: Input -> Text
notesKeyOf input = notesKey (Router.href input.context.router Home) input.space.id input.path

-- | The view's classes besides its own: the deck's theme and shape, and
-- which panels are open.
viewClasses :: State -> Deck -> Text
viewClasses st deck =
  T.unwords
    ( [deckClasses deck]
        <> ["notes-open" | st.notesOpen]
        <> ["overview" | st.overview]
        <> ["print-notes" | st.printNotes]
        <> ["print-steps" | st.printSteps]
    )

-- | How far through the deck a slide is, as a width.
percent :: Int -> Int -> Text
percent n count = show (100 * n `div` max 1 count) <> "%"
