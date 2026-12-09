{-# LANGUAGE QuasiQuotes #-}

-- | The speaker's notes in a window of their own (WP5.150 of
-- docs/PLAN.md): "Notes window" in "Present" ("Wiki.App.View.Slides")
-- opens it at the slides' address with @?notes@ ('SpeakerNotes'), small,
-- so that the speaker can move it to another screen and read from it. It
-- shows the number of the slide being presented out of the deck's, the
-- slide's title, its notes rendered as the page renders them, and buttons
-- to the step before and the step after.
--
-- The window reads the page itself, as "Present" does ('Slides.fetch'):
-- with the reader's rights and, in an encrypted space, the reader's key.
-- It hears from the presentation on the browser's channel between the
-- wiki's windows ("Wiki.App.NotesChannel"), named by the page, only which
-- slide and which step are shown; it asks the presentation to move, and
-- moves itself only when the presentation says where it went. The rules
-- are "Wiki.App.View.SpeakerNotes.Machine"'s: the component runs 'step' in
-- one step of its program and posts what it says to post. The keys that
-- move "Present" move it from here too: the arrows, Space, PageUp,
-- PageDown, Home and End, heard at the window while the view is shown, so
-- that they still move the slides when the element that had the focus is
-- gone (a link in the notes of the slide before). Its buttons are
-- available whenever a presentation is followed, and marked unavailable
-- (@aria-disabled@) when none is, but never disabled, which would take the
-- focus from them. Whether a move moves anything is the presentation's to
-- decide: the window's copy of the deck may differ from it.
--
-- When the presentation closes, or leaves the page, the window says so and
-- keeps the notes it showed last; when "Present" opens again on the page,
-- the window follows it again. The window reads the page once, and again
-- when the shell's revision moves, as "Present" does, one read at a time,
-- each numbered so that only the latest is shown (the machine's header
-- says how): an edit of the page
-- made meanwhile elsewhere shows in either window when it reads the page
-- again. Where the two read different decks, the number the presentation
-- says is brought within the window's own deck.
module Wiki.App.View.SpeakerNotes
  ( Input (..)
  , Slots
  , component
  )
where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.UUID (MonadUUID)
import Data.Coerce (coerce)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.Query.Event.Window qualified as Window
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.Subscription (Emitter)
import Halogen.Subscription qualified as HS
import Halogen.TH (hh)
import Halogen.VDom.DOM.Monad.Class (MonadBrowserDOM)
import Protolude hiding (First, Last, State)
import Web.DOM.Element (ScrollBlock (..), scrollIntoViewBlock)
import Web.DOM.Element qualified as Element
import Web.DOM.Internal.Types (Element (..), HTMLElement (..))
import Web.Event.Event (EventType (..), preventDefault)
import Web.HTML.HTMLElement qualified as HTMLElement
import Web.UIEvent.KeyboardEvent qualified as KeyboardEvent
import Wiki.App.Backend (MonadLoad (..), UrlOwner, noUrlOwner)
import Wiki.App.Backend.Notifications (MonadNotifications)
import Wiki.App.Browser (ArticleLink (..), articleLink, clickedLink, followArticleLink)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.NotesChannel (Joined (..), NotesLink (..))
import Wiki.App.Route (Route (Home))
import Wiki.App.View.Body qualified as Body
import Wiki.App.View.Common
import Wiki.App.View.Slides (Loaded (..), commandOf, fetch, position, shapeOf)
import Wiki.App.View.Slides qualified as Slides
import Wiki.App.View.SpeakerNotes.Machine (Effect (..), Go (..), Model, Presenter (..), decodeMessage, encodeMessage, notesKey, takesMoves, withNotesFootnotes, within)
import Wiki.App.View.SpeakerNotes.Machine qualified as Machine
import Wiki.Core.Page (Page (attachments, title), PageSummary)
import Wiki.Core.Slides (Deck (..), RenderedSlide (..), Slide (..))
import Wiki.Core.Slug (Slug)
import Wiki.Core.Space (Space (id))

-- | The window's input: the page at a path in a space the shell has
-- loaded, with the space's pages (for the links in the notes), and how
-- the window reaches the presentation ("Wiki.App.NotesChannel").
data Input = Input
  { context :: Context
  , space :: Space
  , pages :: [PageSummary]
  , path :: [Slug]
  , link :: NotesLink
  }

type Slots = Body.IslandSlots

data State = State
  { input :: Input
  , model :: Model Loaded
  -- ^ What the window knows of the presentation, and the page as read
  -- ("Wiki.App.View.SpeakerNotes.Machine").
  , joined :: Maybe (Joined, H.SubscriptionId)
  -- ^ The window's place on the page's channel, and the subscription its
  -- messages come through: joined when the window starts, and left when it
  -- closes or shows another page.
  , keys :: Maybe H.SubscriptionId
  -- ^ The subscription to the keys pressed in the window: made when the
  -- window starts, and let go when it closes.
  , moving :: IORef Bool
  -- ^ Whether the window takes the keys that move the presentation from
  -- the browser ('takesMoves'), as of the machine's last step: the keys'
  -- listener reads it while the browser dispatches a key.
  , reading :: Map Int UrlOwner
  -- ^ The owner of the addresses each read out makes, by the read's
  -- number (the machine's 'Fetch'), until the read answers.
  , view :: H.RefLabel
  , top :: H.RefLabel
  -- ^ The first element of the window, which 'ToTop' scrolls to.
  , owners :: Body.Owners
  -- ^ Who holds the addresses of the page's attachments, which the notes
  -- may show ("Wiki.App.View.Body"'s 'Body.Owners'): those of the read
  -- shown, and of the reads out; all let go when the window closes.
  }

data Action
  = Initialize
  | Finalize
  | Receive Input
  | Retry
  | Heard Text
  | Pressed Go
  | FollowLink ArticleLink
  | OpenAway Text

component :: forall query m. (MonadLoad m, MonadNotifications m, MonadIslands m, MonadUUID m, MonadBrowserDOM m, MonadUnliftIO m) => H.Component query Input ViewOutput m
component =
  H.mkComponent
    H.ComponentSpec
      { -- Loaded at once where the backend can ('atOnce'), so that the
        -- first render is the one the server prerendered; otherwise in
        -- 'Initialize'.
        initialState = \input -> do
          view <- H.newRefLabel "speaker-notes"
          top <- H.newRefLabel "speaker-notes-top"
          loaded <- atOnce (fetch noUrlOwner input.space input.path)
          let model = Machine.initial loaded
          moving <- liftIO (newIORef (takesMoves model))
          pure State {input, model, joined = Nothing, keys = Nothing, moving, reading = mempty, view, top, owners = Body.ownersOf noUrlOwner}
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
    render st = case fromMaybe Loading st.model.page of
      Loading -> [hh|<p class="loading">Loading…</p>|]
      Failed e -> failureView e Retry
      NotPresentation page ->
        [hh|
          <div class="slides-not-presentation" role="note">
            <p>“{{ page.title }}” is a document, not a presentation, so it has no speaker's notes.</p>
          </div>
        |]
      Ready page addresses deck people ->
        let place = Body.Place {context = st.input.context, space = st.input.space, pages = st.input.pages, path = st.input.path, attachments = page.attachments, urls = addresses.urls, downloads = addresses.downloads, frames = addresses.frames, people}
            shape = shapeOf (Ready page addresses deck people)
            count = max 1 (length shape)
            shown = within shape <$> st.model.at
            -- The deck rendered as "Present" renders it, so that the notes
            -- show what earlier slides give them (a footnote's number, a
            -- formula's macros); only the slide shown is put in the page.
            -- The slides with the footnotes their notes and title refer to
            -- ('withNotesFootnotes'): a slide with no notes of its own may
            -- still have those.
            notesDeck = withNotesFootnotes deck
            slide = shown >>= \(n, _) -> (n,,) <$> atMay notesDeck.slides (n - 1) <*> atMay (Body.slides place notesDeck) (n - 1)
            following = takesMoves st.model
         in [hh|
              <div
                ref={{ st.view }}
                class="speaker-notes"
                {{ [attr "tabindex" "-1", attr "role" "region", attr "aria-label" ("Speaker's notes: " <> page.title)] }}
                {{ notesLinks st.input.context.router }}
              >
                <p ref={{ st.top }} class="speaker-notes-page">{{ page.title }}</p>
                {% for status in maybeToList (statusText st.model.presenter) %}
                  <p class="speaker-notes-status" role="status">{{ status }}</p>
                {% end %}
                {% for (n, s, html) in maybeToList slide %}
                  <div class="speaker-notes-slide">
                    <span class="speaker-notes-number">{{ "Slide " <> position n count }}</span>
                    {% if isJust s.title %}
                      <div class="speaker-notes-title">{{ html.title }}</div>
                    {% end %}
                  </div>
                  {% if null s.notes %}
                    <p class="speaker-notes-empty">No notes for this slide</p>
                  {% else %}
                    <div class="speaker-notes-text page-body">{{ html.notes }}</div>
                  {% end %}
                {% end %}
                <nav class="speaker-notes-controls" aria-label="Slides">
                  <button type="button" class="speaker-notes-previous" {{ [attr "aria-disabled" (ariaBool (not following))] }} title="Back (←)" onClick={{ const (Pressed Previous) }}>‹ Back</button>
                  <span class="speaker-notes-step">{{ stepText shape shown }}</span>
                  <button type="button" class="speaker-notes-next" {{ [attr "aria-disabled" (ariaBool (not following))] }} title="Next (→)" onClick={{ const (Pressed Next) }}>Next ›</button>
                </nav>
              </div>
            |]

    handleAction :: Action -> H.HalogenM State Action Slots ViewOutput m ()
    handleAction = \case
      -- The keys, and the channel, on the loop and without a wait, so that
      -- the window cannot close between making each and keeping it; then
      -- the question to the presentation, which may answer before the
      -- page has loaded: the place it says is kept, and brought within
      -- the deck once there is one.
      Initialize -> do
        gets (\st -> st.input.link) >>= \notes -> H.liftEffect (liftIO notes.detach)
        keys <- gets (\st -> st.moving) >>= H.liftEffect . notesKeys
        subscription <- H.subscribe (Pressed <$> keys)
        modify (\st -> st {keys = Just subscription})
        joinChannel
        gets (\st -> st.model.page) >>= \case
          Nothing -> run Machine.Reread
          Just _ -> do
            focusView
            H.raise Loaded
      Finalize -> do
        gets (\st -> st.keys) >>= traverse_ H.unsubscribe
        modify (\st -> st {keys = Nothing, reading = mempty})
        Body.releaseOwned (\st -> st.owners) (\owners st -> st {owners})
        leaveChannel
      Retry -> run Machine.Retried
      Receive input -> do
        old <- gets (\st -> st.input)
        modify (\st -> st {input})
        case () of
          _
            | old.space.id /= input.space.id || old.path /= input.path -> do
                -- Another page: its own channel, its own presentation, and
                -- a read of it, which the old page's read out, if any,
                -- does not overwrite.
                leaveChannel
                run Machine.Elsewhere
                joinChannel
            | old.context.revision /= input.context.revision -> run Machine.Reread
            | otherwise -> pass
      Heard raw -> traverse_ (run . Machine.Heard) (decodeMessage raw)
      Pressed go -> run (Machine.Pressed go)
      FollowLink target -> do
        router <- gets (\st -> st.input.context.router)
        H.liftEffect (followArticleLink router target)
      OpenAway address -> gets (\st -> st.input.link) >>= \notes -> H.liftEffect (liftIO (notes.openAway address))

    -- The machine's step, in one step of the program, and its effects
    -- carried out at once, with no wait between them: a read is forked,
    -- and its answer comes back as an event. Whether the keys' listener
    -- takes the moving keys is written in the same step.
    run :: Machine.Event Loaded -> H.HalogenM State Action Slots ViewOutput m ()
    run event = do
      (effects, moving, taking) <- state $ \st -> let (model, effects) = Machine.step event st.model in ((effects, st.moving, takesMoves model), st {model})
      H.liftEffect (liftIO (writeIORef moving taking))
      for_ effects $ \case
        Post message -> gets (\st -> st.joined) >>= traverse_ (\(joined, _) -> H.liftEffect (liftIO (joined.post (encodeMessage message))))
        Fetch n -> do
          input <- gets (\st -> st.input)
          owner <- Body.beginOwned (\st -> st.owners) (\owners st -> st {owners})
          modify (\st -> st {reading = Map.insert n owner st.reading})
          -- Every end of the read is an answer: a backend that cannot be
          -- reached, at any of the read's asks, answers 'Failed', and the
          -- machine can ask again. Caught around the whole read, on its
          -- worker thread ('attempt').
          void . H.fork $ do
            loaded <- either Failed identity <$> H.async (attempt (fetch owner input.space input.path))
            run (Machine.Answered n loaded)
        Adopt n -> do
          settle n True
          focusView
          H.raise Loaded
        Drop n -> settle n False
        ToTop -> gets (\st -> st.top) >>= H.getRef >>= traverse_ (\e -> H.liftEffect (liftIO (scrollIntoViewBlock e ToStart)))
        -- The owners of the reads out go too: their answers find none
        -- ('settle'), and the backend lets go of what they would make.
        Release -> do
          Body.releaseOwned (\st -> st.owners) (\owners st -> st {owners})
          modify (\st -> st {reading = mempty})

    -- The owner of a read's addresses, settled: shown, or let go.
    settle :: Int -> Bool -> H.HalogenM State Action Slots ViewOutput m ()
    settle n taken = do
      owner <- state (\st -> (Map.lookup n st.reading, st {reading = Map.delete n st.reading}))
      for_ owner $ \o -> Body.settleOwned (\st -> st.owners) (\owners st -> st {owners}) o taken

    -- Join the page's channel, keep the place, and ask where the
    -- presentation is. A notes window says no farewell: nothing waits for
    -- it.
    joinChannel :: H.HalogenM State Action Slots ViewOutput m ()
    joinChannel = do
      input <- gets (\st -> st.input)
      channel <- H.liftEffect (liftIO HS.create)
      subscription <- H.subscribe (Heard <$> channel.emitter)
      let name = notesKey (Router.href input.context.router Home) input.space.id input.path
      joined <- H.liftEffect (liftIO (input.link.join name "" (HS.notify channel.listener)))
      modify (\st -> st {joined = Just (joined, subscription)})
      run Machine.Joined

    leaveChannel :: H.HalogenM State Action Slots ViewOutput m ()
    leaveChannel =
      gets (\st -> st.joined)
        >>= traverse_
          ( \(joined, subscription) -> do
              modify (\st -> st {joined = Nothing})
              H.unsubscribe subscription
              H.liftEffect (liftIO joined.leave)
          )

    -- Focus the window's element, so that a screen reader starts there.
    focusView :: H.HalogenM State Action Slots ViewOutput m ()
    focusView = gets (\st -> st.view) >>= H.getRef >>= traverse_ (H.liftEffect . liftIO . HTMLElement.focusWithoutScrolling . coerce)

-- | The moves the keys pressed in the window ask for: the keys that move
-- "Present" ("Wiki.App.View.Slides"'s 'commandOf'), with its exceptions
-- (a key with Ctrl, Alt or Cmd held, one typed in a field, Space or Enter
-- on a button or a link). Heard at the window, after every element's own
-- listener, so that a key is heard wherever the focus is, or when the
-- element that had it is gone. A key that is a move is kept from the
-- browser, and from "Present"'s own listener in a page where both are,
-- while the browser dispatches it. Enter goes on, as it does in "Present"
-- outside its overview. The keys are taken only while the window follows
-- a presentation, as the machine says ('takesMoves'): otherwise
-- they scroll the notes, as the browser's own keys.
notesKeys :: (MonadBrowserDOM n, MonadUnliftIO n) => IORef Bool -> n (Emitter IO Go)
notesKeys moving = do
  HS.Emitter register <- Window.keyDown
  pure . HS.makeEmitter $ \push -> do
    HS.Subscription stop <- register $ \pressed -> do
      for_ (moveOf =<< commandOf pressed) $ \go -> do
        taking <- readIORef moving
        when taking $ do
          preventDefault (KeyboardEvent.toEvent pressed)
          push go
    pure stop
  where
    moveOf = \case
      Slides.Next -> Just Next
      Slides.Choose -> Just Next
      Slides.Previous -> Just Previous
      Slides.ToFirst -> Just First
      Slides.ToLast -> Just Last
      _ -> Nothing

-- | The links of the window, as it follows them: those of the slide's
-- title and of its notes, on the element that holds both. A link to a place
-- in the notes (a footnote, a heading) is followed in the window; any other
-- link, to a page of the wiki or to another site, opens in a new tab
-- (the input's 'openAway'), so that the window stays on the notes. Decided
-- in the listener, as 'Body.followingLinks' decides: a 'Just' is what stops
-- the browser from following the link here.
notesLinks :: Router Route -> HH.IProp r Action
notesLinks router = HE.preventingDefault (HE.handler' (EventType "click") clicked)
  where
    clicked event = case articleLink router event of
      Just (ToRoute _ _) -> away event
      Just inNotes -> Just $! FollowLink inNotes
      Nothing -> away event
    away event = do
      anchor <- clickedLink event
      address <- mfilter (not . T.null) (Element.getAttributeNow anchor "href")
      Just $! OpenAway address

-- | What the window says of the presentation, when it follows none.
statusText :: Presenter -> Maybe Text
statusText = \case
  Waiting -> Just "Waiting for the presentation: open “Present” on this page in another window, and these notes follow it."
  Following -> Nothing
  Gone -> Just "The presentation was closed. These are the notes of the slide it showed last; when “Present” opens again on this page, they follow it again."

-- | The step of the slide shown, out of the slide's, for a slide shown in
-- steps; nothing otherwise.
stepText :: Machine.Shape -> Maybe (Int, Int) -> Text
stepText shape = \case
  Just (n, k) | Machine.stepsAt shape n > 1 -> "Step " <> show k <> " / " <> show (Machine.stepsAt shape n)
  _ -> ""
