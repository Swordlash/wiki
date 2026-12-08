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
-- PageDown, Home and End, heard on the window's own element, which takes
-- the focus when the page is loaded and covers the window. Its buttons are
-- marked unavailable (@aria-disabled@) where they would move nothing, but
-- not disabled: a disabled button loses the focus, and the keys would go
-- unheard until the next click.
--
-- When the presentation closes, or leaves the page, the window says so and
-- keeps the notes it showed last; when "Present" opens again on the page,
-- the window follows it again. The window reads the page once, and again
-- when the shell's revision moves, as "Present" does: an edit of the page
-- made meanwhile elsewhere shows in either window when it reads the page
-- again. Where the two read different decks, the number the presentation
-- says is brought within the window's own deck.
module Wiki.App.View.SpeakerNotes
  ( Input (..)
  , Slots
  , component
  )
where

import Control.Monad.UUID (MonadUUID)
import Data.Coerce (coerce)
import Halogen qualified as H
import Halogen.HTML.Events qualified as HE
import Halogen.Subscription qualified as HS
import Halogen.TH (hh)
import Protolude hiding (First, Last, State)
import Web.DOM.Internal.Types (Element (..), HTMLElement (..))
import Web.Event.Event (Event, EventType (..))
import Web.HTML.HTMLElement qualified as HTMLElement
import Web.UIEvent.KeyboardEvent (KeyboardEvent (..))
import Wiki.App.Backend (MonadLoad (..), noUrlOwner)
import Wiki.App.Backend.Notifications (MonadNotifications)
import Wiki.App.Browser (ArticleLink, followArticleLink)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.NotesChannel (Joined (..), NotesLink (..))
import Wiki.App.View.Body qualified as Body
import Wiki.App.View.Common
import Wiki.App.View.Slides (Loaded (..), commandOf, fetch, position, shapeOf)
import Wiki.App.View.Slides qualified as Slides
import Wiki.App.View.SpeakerNotes.Machine (Effect (..), Go (..), Model, Presenter (..), decodeMessage, encodeMessage, notesKey, within)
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
  , loaded :: Loaded
  , model :: Model
  -- ^ What the window knows of the presentation
  -- ("Wiki.App.View.SpeakerNotes.Machine").
  , joined :: Maybe (Joined, H.SubscriptionId)
  -- ^ The window's place on the page's channel, and the subscription its
  -- messages come through: joined when the window starts, and left when it
  -- closes or shows another page.
  , view :: H.RefLabel
  , owners :: Body.Owners
  -- ^ Who holds the addresses of the page's attachments, which the notes
  -- may show ("Wiki.App.View.Body"'s 'Body.Owners'): let go when the
  -- window shows another page or closes.
  }

data Action
  = Initialize
  | Finalize
  | Receive Input
  | Retry
  | Heard Text
  | Pressed Go
  | FollowLink ArticleLink

component :: forall query m. (MonadLoad m, MonadNotifications m, MonadIslands m, MonadUUID m, MonadIO m) => H.Component query Input ViewOutput m
component =
  H.mkComponent
    H.ComponentSpec
      { -- Loaded at once where the backend can ('atOnce'), so that the
        -- first render is the one the server prerendered; otherwise in
        -- 'Initialize'.
        initialState = \input -> do
          view <- H.newRefLabel "speaker-notes"
          loaded <- fromMaybe Loading <$> atOnce (fetch noUrlOwner input.space input.path)
          pure State {input, loaded, model = Machine.initial, joined = Nothing, view, owners = Body.ownersOf noUrlOwner}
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
            <p>“{{ page.title }}” is a document, not a presentation, so it has no speaker's notes.</p>
          </div>
        |]
      Ready page addresses deck people ->
        let place = Body.Place {context = st.input.context, space = st.input.space, pages = st.input.pages, path = st.input.path, attachments = page.attachments, urls = addresses.urls, downloads = addresses.downloads, frames = addresses.frames, people}
            shape = shapeOf st.loaded
            count = max 1 (length shape)
            shown = within shape <$> st.model.at
            -- The deck rendered as "Present" renders it, so that the notes
            -- show what earlier slides give them (a footnote's number, a
            -- formula's macros); only the slide shown is put in the page.
            slide = shown >>= \(n, _) -> (n,,) <$> atMay deck.slides (n - 1) <*> atMay (Body.slides place deck) (n - 1)
            following = st.model.presenter == Following
         in [hh|
              <div
                ref={{ st.view }}
                class="speaker-notes"
                {{ [attr "tabindex" "-1", attr "role" "region", attr "aria-label" ("Speaker's notes: " <> page.title)] }}
                {{ HE.preventingDefault (HE.handler' (EventType "keydown") keyAction) }}
              >
                <p class="speaker-notes-page">{{ page.title }}</p>
                {% for status in maybeToList (statusText st.model.presenter) %}
                  <p class="speaker-notes-status" role="status">{{ status }}</p>
                {% end %}
                {% for (n, s, html) in maybeToList slide %}
                  <h1 class="speaker-notes-slide">
                    <span class="speaker-notes-number">{{ "Slide " <> position n count }}</span>
                    {% if isJust s.title %}
                      <span class="speaker-notes-title">{{ html.title }}</span>
                    {% end %}
                  </h1>
                  {% if null s.notes %}
                    <p class="speaker-notes-empty">No notes for this slide</p>
                  {% else %}
                    <div class="speaker-notes-text page-body" {{ Body.followingLinks FollowLink place }}>{{ html.notes }}</div>
                  {% end %}
                {% end %}
                <nav class="speaker-notes-controls" aria-label="Slides">
                  <button type="button" class="speaker-notes-previous" {{ [attr "aria-disabled" (ariaBool (not following || maybe True (<= (1, 1)) shown))] }} title="Back (←)" onClick={{ const (Pressed Previous) }}>‹ Back</button>
                  <span class="speaker-notes-step">{{ stepText shape shown }}</span>
                  <button type="button" class="speaker-notes-next" {{ [attr "aria-disabled" (ariaBool (not following || maybe True (\at -> Machine.forward shape at == at) shown))] }} title="Next (→)" onClick={{ const (Pressed Next) }}>Next ›</button>
                </nav>
              </div>
            |]

    handleAction :: Action -> H.HalogenM State Action Slots ViewOutput m ()
    handleAction = \case
      -- The channel first, on the loop and without a wait, so that the
      -- window cannot close between joining and keeping its place; then
      -- the question to the presentation, which may answer before the
      -- page has loaded: the place it says is kept, and brought within
      -- the deck once there is one.
      Initialize -> do
        joinChannel
        gets (\st -> st.loaded) >>= \case
          Loading -> load
          _ -> do
            focusView
            H.raise Loaded
      Finalize -> do
        Body.releaseOwned (\st -> st.owners) (\owners st -> st {owners})
        leaveChannel
      Retry -> do
        modify (\st -> st {loaded = Loading})
        load
      Receive input -> do
        old <- gets (\st -> st.input)
        modify (\st -> st {input})
        case () of
          _
            | old.space.id /= input.space.id || old.path /= input.path -> do
                -- Another page: its own channel, its own presentation.
                Body.releaseOwned (\st -> st.owners) (\owners st -> st {owners})
                leaveChannel
                modify (\st -> st {loaded = Loading, model = Machine.initial})
                joinChannel
                load
            | old.context.revision /= input.context.revision -> load
            | otherwise -> pass
      Heard raw -> traverse_ (run . Machine.Heard) (decodeMessage raw)
      Pressed go -> run (Machine.Pressed go)
      FollowLink target -> do
        router <- gets (\st -> st.input.context.router)
        H.liftEffect (followArticleLink router target)

    -- The machine's step, in one step of the program, and its effects
    -- carried out at once, with no wait between them.
    run :: Machine.Event -> H.HalogenM State Action Slots ViewOutput m ()
    run event = do
      effects <- state $ \st -> let (model, effects) = Machine.step event st.model in (effects, st {model})
      for_ effects $ \(Post message) ->
        gets (\st -> st.joined) >>= traverse_ (\(joined, _) -> H.liftEffect (liftIO (joined.post (encodeMessage message))))

    -- Join the page's channel, keep the place, and ask where the
    -- presentation is. A notes window says no farewell: nothing waits for
    -- it.
    joinChannel :: H.HalogenM State Action Slots ViewOutput m ()
    joinChannel = do
      input <- gets (\st -> st.input)
      channel <- H.liftEffect (liftIO HS.create)
      subscription <- H.subscribe (Heard <$> channel.emitter)
      joined <- H.liftEffect (liftIO (input.link.join (notesKey input.space.id input.path) "" (HS.notify channel.listener)))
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

    load :: H.HalogenM State Action Slots ViewOutput m ()
    load = do
      input <- gets (\st -> st.input)
      owner <- Body.beginOwned (\st -> st.owners) (\owners st -> st {owners})
      loaded <- fetch owner input.space input.path
      -- Only if the page is still the one to show: another may have
      -- overtaken this load, whose addresses are then let go.
      now <- gets (\st -> st.input)
      if now.space.id /= input.space.id || now.path /= input.path
        then Body.settleOwned (\st -> st.owners) (\owners st -> st {owners}) owner False
        else do
          Body.settleOwned (\st -> st.owners) (\owners st -> st {owners}) owner True
          modify (\st -> st {loaded})
          focusView
          H.raise Loaded

    -- Focus the window's element, where its keys are heard.
    focusView :: H.HalogenM State Action Slots ViewOutput m ()
    focusView = gets (\st -> st.view) >>= H.getRef >>= traverse_ (H.liftEffect . liftIO . HTMLElement.focusWithoutScrolling . coerce)

-- | A move a key pressed in the window asks for: the keys that move
-- "Present" ("Wiki.App.View.Slides"'s 'commandOf'), read while the browser
-- dispatches the key, which is kept from the browser (and from
-- "Present"'s own listener, in a page where both are) only when it is one
-- of them. Enter goes on, as it does in "Present" outside its overview.
keyAction :: Event -> Maybe Action
keyAction event =
  commandOf (KeyboardEvent event) >>= \case
    Slides.Next -> Just (Pressed Next)
    Slides.Choose -> Just (Pressed Next)
    Slides.Previous -> Just (Pressed Previous)
    Slides.ToFirst -> Just (Pressed First)
    Slides.ToLast -> Just (Pressed Last)
    _ -> Nothing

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
