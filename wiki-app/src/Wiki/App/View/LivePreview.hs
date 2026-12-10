{-# LANGUAGE QuasiQuotes #-}

-- | The preview of a page being edited, in a window of its own (WP5.36 of
-- docs/PLAN.md): "Detach preview" in the editor opens it at the page's
-- @live-preview@ address, so that the editor can fill one screen and the
-- preview another.
--
-- The window shows the page as saved until the editor of the page speaks.
-- The editor's CodeMirror sends what is typed, and the line being written,
-- on the browser's channel between the wiki's windows ('listenLive'), with
-- no server between them; this window renders the text with the editor's
-- own preview ("Wiki.App.View.Preview"), and scrolls to the block of that
-- line ('followLine'). When the editor goes (saved and closed, cancelled,
-- its window closed), the window says so and keeps the last text, but in
-- an encrypted space: there it shows nothing more, since the editor that
-- fed it may have gone because its reader left the space, signed out, or
-- closed a space that asks each time it is opened, and this window is not
-- to keep the page's text open on the screen after it. A window
-- opened, or loaded again, while the editor is open asks it for what it
-- has, and follows it from there. When a file is uploaded in the editor,
-- the window fetches the page's attachments again. In the demo, whose wiki
-- each tab keeps in memory from what was stored when it loaded, the window
-- does not see a file uploaded after it opened until it is reloaded.
--
-- = A presentation
--
-- A presentation is shown as the editor's own preview shows it: as slides
-- (WP5.144 of docs/PLAN.md). With its text the editor sends how its
-- preview shows the deck ('liveSlides'): every slide, or one slide, the
-- cursor's; nothing for a document. Until the editor speaks, a page saved
-- as a presentation is shown as its whole deck. Once the editor has
-- spoken, its word wins over the saved kind, since the writer may be
-- changing the kind ('shownMode'). An editor's tab loaded before the field
-- existed sends none, and its text is shown as a document, as it was then.
--
-- The window gives its preview the text and the caret's line it was sent
-- together, and the preview finds the caret's slide in the text it draws
-- ('Preview.cursorLine'): an index worked out by the editor could be of an
-- older draft than the text, and the window does not parse the text for
-- it. The caret's line is sent apart from the line the editor follows,
-- which is the top one while its text is scrolled: a scroll moves a
-- document shown, not the slide shown. A message with only the lines (the
-- caret moved, the text did not) shows the caret's line's slide. The
-- slides carry no markers of their lines for 'followLine' to find: the
-- preview keeps the caret's slide in sight instead, going to its top when
-- the caret goes to another slide, or the editor turns from the whole deck
-- to one slide or back, as the editor's own preview does; a caret moved
-- within the slide scrolls nothing. The first slides drawn from an
-- editor's text are followed too, whether they come with the window's first
-- message or replace a text shown as a document: the caret's card is
-- brought to the top. The page as saved has no caret ('editorsCaret'),
-- and its deck opens at its top. The window does not measure whether a
-- slide fits: its cards are sized by the stylesheet alone
-- ('Preview.measureFits'). It has no viewer's keys or full screen. With one
-- slide shown, the preview's buttons and arrows flip through the deck here
-- as in the editor (WP5.149); the preview shows the caret's slide again
-- when the caret goes to another slide, and when the editor's text takes
-- the focus, which the editor sends as a message of its own ('focused').
--
-- = Laid out as the page
--
-- The window is there for the writer to see the page as its readers will,
-- so it lays the text out with the page view's own markup and classes
-- ("Wiki.App.View.Reading"): the page's frame, at the width the reader
-- chose, with the same switch, Compact and Full width, in the window's
-- line at the top; the title's row; a template's note and a blog post's
-- date and neighbours, from the page as saved; the "Contents" panel beside
-- the text when the text shown has enough headings, places no
-- @[[!toc]]@ and is not shown as slides; and the attachments under it.
-- The panel's entries are worked out from the text shown, each time that
-- text changes while it is shown as a document, so they follow what is
-- typed. The page's actions, its comments, who reads it and who
-- wrote it are left out: they are about the page as saved, and need asks
-- the window does not make.
module Wiki.App.View.LivePreview
  ( Input (..)
  , Listener (..)
  , browserListener
  , component
  , liveKey

    -- * The editor's messages
  , Heard (..)
  , DeckShown (..)
  , heardOf
  , liveSlides
  , shownMode
  , slidesWith

    -- * What the window holds of the text
  , Draft (..)
  , Shown (..)
  , Source (..)
  , draftOf
  , heardIn
  , closedIn
  , shownSlidesIn
  )
where

import Control.Monad.UUID (MonadUUID)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, withObject, (.!=), (.:?))
import Data.Aeson.Types (Parser, explicitParseFieldMaybe, parseFail)
import Data.Row (type (.==))
import Data.Text qualified as T
import Data.Time (UTCTime)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.Router (Follow)
import Halogen.Router qualified as Router
import Halogen.Subscription qualified as HS
import Halogen.TH (hh)
import Protolude hiding (State)
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), UrlOwner, WikiError, noUrlOwner)
import Wiki.App.Backend.Notifications (MonadNotifications)
import Wiki.App.Browser (ArticleLink, followArticleLink)
import Wiki.App.Editor.Browser (followLine, listenLive, stopLive)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Route (Route)
import Wiki.App.View.Body qualified as Body
import Wiki.App.View.Common
import Wiki.App.View.Preview qualified as Preview
import Wiki.App.View.Reading qualified as Reading
import Wiki.Core.Attachment (Attachment (..))
import Wiki.Core.Id (PageId, SpaceId (..))
import Wiki.Core.Markdown qualified as Md
import Wiki.Core.Page (Page (..), PageSummary)
import Wiki.Core.PageKind (isPresentation)
import Wiki.Core.Slug (Slug, slugText)
import Wiki.Core.Space (Space (encryption, id))

-- | The window's input: the page, where it is, and how the window hears
-- the page's editor.
data Input = Input
  { context :: Context
  , space :: Space
  , pages :: [PageSummary]
  , path :: [Slug]
  , listener :: Listener
  }

-- | 'Listener' is how the window hears the editor of its page. 'listen'
-- starts listening for the page a key names ('liveKey'), gives each
-- message, as JSON, to the handler, and returns what stops it. It does not
-- wait, so that it runs in the step that keeps what stops it. The shell
-- gives 'browserListener'; a native test, which has no browser, gives one
-- of its own and speaks through it as the editor would.
newtype Listener = Listener
  { listen :: Text -> (Text -> IO ()) -> IO (IO ())
  }

-- | The browser's channel between the wiki's windows, which the editor's
-- CodeMirror speaks on ("Wiki.App.Editor.Browser"'s 'listenLive').
browserListener :: Listener
browserListener = Listener {listen = \key heard -> stopLive <$> listenLive key heard}

-- | Where the text shown comes from.
data Source
  = -- | The page as saved: no editor of it has spoken.
    Saved
  | -- | The editor, as typed.
    Editor
  | -- | The editor, which has gone; the text as last typed.
    Gone
  deriving stock (Eq)

-- | What the window shows: the text of the page, or why there is none.
data Shown
  = Loading
  | Failed WikiError
  | -- | A title and a text.
    Shows Source Text Text
  | -- | The editor of a page of an encrypted space has gone: nothing of
    -- the page is shown.
    Closed

-- | 'Facts' is what the window shows of the page as saved besides its
-- text: its id and when it was created (a blog post's date and its
-- neighbours), whether it is a template (the note above it), and whether
-- it is a presentation (shown as slides until the editor speaks). Read
-- with the page; the editor sends none of them.
data Facts = Facts
  { page :: PageId
  , createdAt :: UTCTime
  , template :: Bool
  , deck :: Bool
  }

data State = State
  { input :: Input
  , facts :: Maybe Facts
  , feed :: Maybe (IO (), H.SubscriptionId)
  -- ^ What stops the listening for the editor, and the subscription its
  -- messages come through.
  , article :: H.RefLabel
  , attachments :: [Attachment]
  -- ^ The page's attachments, and their addresses: what its links to them
  -- are resolved with. Fetched again each time the editor uploads a file.
  , addresses :: Body.Addresses
  , owners :: Body.Owners
  -- ^ Who holds those addresses ("Wiki.App.View.Body"'s 'Body.Owners'):
  -- one owner for each page the window shows, registered before anything
  -- is asked under it, and let go when the window shows another page or
  -- closes.
  , page :: Int
  -- ^ How many pages this window has shown: an answer to a read made for
  -- an earlier one is dropped.
  , refreshes :: Int
  -- ^ How many times the attachments were fetched again: only the answer
  -- to the last is kept, whichever arrives first.
  , fetched :: Bool
  -- ^ Whether the saved page has been fetched: at once in the initial
  -- state when the backend can, so that the first render matches the
  -- server's prerender, and otherwise in 'Initialize'.
  , draft :: Draft
  }

-- | 'Draft' is everything the window holds of the text it shows, and
-- everything made from that text or sent with it by the editor. It is one
-- record so that the window can let go of all of it in one step: when the
-- editor of a page of an encrypted space goes, nothing of the text may stay
-- ('closedIn'). The rest of the window's state is not made from the text:
-- the page's facts and attachments come from the server, the rest is the
-- window's own bookkeeping.
data Draft = Draft
  { shown :: Shown
  -- ^ The text shown, with its title.
  , said :: Maybe (Maybe DeckShown)
  -- ^ How the editor's preview shows a presentation, as the editor sent it
  -- with its last text ('Nothing' inside for a document). 'Nothing' until
  -- the editor sends a text: the saved kind decides until then
  -- ('shownMode').
  , caretLine :: Maybe Int
  -- ^ The line of the editor's caret last heard: the preview shows that
  -- line's slide alone, or keeps it in sight in the whole deck. 'Nothing'
  -- until an editor has spoken, and kept when the editor goes, so that
  -- the text as last typed is shown at the slide it was at.
  , entries :: Maybe (Text, Maybe [Md.Entry])
  -- ^ The "Contents" panel's entries of a text, and the text. Worked out
  -- when the text is shown as a document ('derivedIn'), not at each
  -- render, and not for a text shown as slides, which has no panel.
  , editorsPage :: Maybe PageId
  -- ^ The page the editor's text is of, as the editor sent it with its
  -- last text ('Heard''s @page@). 'Nothing' until the editor sends a
  -- text, and from an editor of an older release, which sends none. The
  -- window listens by path ('liveKey'): the page saved there when the
  -- window read it ('Facts') may have moved since, and another page taken
  -- its path. The people the editor's text mentions are looked up as of
  -- this page ('textPage').
  }

-- | A draft that shows this, with nothing heard from the editor and
-- nothing made from a text yet.
draftOf :: Shown -> Draft
draftOf shown = Draft {shown, said = Nothing, caretLine = Nothing, entries = Nothing, editorsPage = Nothing}

-- | How the text shown is shown: as slides, and which, or as a document;
-- the page saved as a presentation or not.
modeIn :: Bool -> Draft -> Maybe DeckShown
modeIn savedDeck d = shownMode savedDeck d.said

-- | The draft with what a render reads of the text shown worked out for
-- that text, if it was not yet: the "Contents" panel's entries for a
-- document, kept with its text, so that the same text shown again, or
-- shown as slides and back, is not parsed again for it. A text shown as
-- slides is parsed by the preview alone, which finds the caret's slide in
-- its own parse.
derivedIn :: Bool -> Draft -> Draft
derivedIn savedDeck d = case (d.shown, modeIn savedDeck d) of
  (Shows _ _ body, Nothing)
    | fmap fst d.entries /= Just body ->
        d {entries = Just (body, either (const Nothing) Md.contentsPanel (Md.parseMarkdown body))}
  _ -> d

-- | The draft after a message of the editor with a text, lines or both,
-- the page saved as a presentation or not; 'Nothing' when the message
-- changes nothing the window draws: the same text under the same title,
-- shown the same way, and, for a text shown as slides, the caret on the
-- same line. A line that only scrolls a document then leaves the window's
-- state as it was, and the window is not rendered again for it. A caret
-- moved to another line of a text shown as slides renders the window: the
-- window does not parse the text to tell whether the line is in another
-- slide. The preview does, and a line in the same slide renders nothing
-- of it. The text and the caret's line of one message are taken together,
-- so that the slide shown is that line's in that text.
heardIn :: Bool -> Heard -> Draft -> Maybe Draft
heardIn savedDeck heard d =
  let -- An editor loaded before the caret's line was sent sends only the
      -- line it follows, which is the caret's unless its text is scrolled.
      withLine = d {caretLine = heard.caret <|> heard.line <|> d.caretLine}
      kept = case d.shown of
        Shows _ t _ -> t
        _ -> ""
      withText body = withLine {shown = Shows Editor (fromMaybe kept (mfilter (not . T.null) heard.title)) body, said = Just heard.slides, editorsPage = heard.page}
      new = derivedIn savedDeck (maybe withLine withText heard.text)
      drawn x =
        let slides = shownSlidesIn savedDeck x
         in (textOf x.shown, slides, x.caretLine <$ slides, x.editorsPage)
      textOf = \case
        Shows source title body -> Just (source, title, body)
        _ -> Nothing
   in if drawn new == drawn d then Nothing else Just new

-- | 'textPage' is the page the text shown is of, which the preview looks
-- the people it mentions up as of ("Wiki.App.View.Body"'s
-- 'Body.askPeople'): for the text as saved, the page read with it
-- ('Facts'); for the editor's text, the page the editor sent with it
-- ('editorsPage'), or 'Nothing' if it sent none. The page read may not be
-- the editor's: another page may have taken its path since.
textPage :: State -> Maybe PageId
textPage st = case st.draft.shown of
  Shows Saved _ _ -> (\f -> f.page) <$> st.facts
  Shows {} -> st.draft.editorsPage
  _ -> Nothing

-- | The line of the editor's caret in the text shown, for the preview to
-- keep its slide in sight: none before an editor has spoken, so that the
-- deck of the page as saved opens where the page puts it. The editor gone,
-- the text as last typed keeps the caret's line last heard.
editorsCaret :: Draft -> Maybe Int
editorsCaret d = case d.shown of
  Shows {} -> d.caretLine
  _ -> Nothing

-- | What the window's preview shows of the draft's text, the page saved as
-- a presentation or not: nothing of slides for a document, the whole deck,
-- or the slide of the caret's line.
shownSlidesIn :: Bool -> Draft -> Maybe Preview.Slides
shownSlidesIn savedDeck d = case d.shown of
  Shows {} -> slidesWith (modeIn savedDeck d)
  _ -> Nothing

-- | The draft once the editor of a page of an encrypted space has gone:
-- nothing of the text, and nothing made from it or sent with it.
closedIn :: Draft -> Draft
closedIn _ = draftOf Closed

-- | 'Heard' is a message of the editor: the text, with the line it
-- follows, its caret's line and how its preview shows a presentation; the
-- lines alone, when only the caret moved or the text was scrolled; that a
-- file was uploaded to the page; that the editor's text took the focus;
-- or that the editor has gone.
data Heard = Heard
  { text :: Maybe Text
  , title :: Maybe Text
  , line :: Maybe Int
  -- ^ The line the editor follows: the caret's, or the top one while its
  -- text is scrolled. A document is scrolled to it ('followLine').
  , caret :: Maybe Int
  -- ^ The line of the editor's caret, sent with every text and each time
  -- it changes: the slide shown is that line's. A message without one
  -- keeps the line last heard.
  , slides :: Maybe DeckShown
  -- ^ Read with a text only. Absent for a document, and in every message
  -- of an editor loaded before the field existed.
  , uploaded :: Bool
  , focused :: Bool
  -- ^ The editor's text took the focus: the preview shows the caret's
  -- slide again, if the writer flipped to another one here (WP5.149).
  -- The message has nothing else. A window of an older release reads it
  -- as a message without a text or a line, which changes nothing.
  , closed :: Bool
  , page :: Maybe PageId
  -- ^ The page the text is of, sent with a text. Absent in every message
  -- of an editor loaded before the field existed.
  }
  deriving stock (Eq, Show)

instance FromJSON Heard where
  parseJSON = withObject "message" $ \o ->
    Heard
      <$> o
      .:? "text"
      <*> o .:? "title"
      <*> o .:? "line"
      <*> o .:? "caret"
      <*> explicitParseFieldMaybe slidesFrom o "slides"
      <*> o .:? "attachments" .!= False
      <*> o .:? "focus" .!= False
      <*> o .:? "closed" .!= False
      <*> o .:? "page"

-- | A message of the editor read from its JSON, or why it cannot be.
heardOf :: Text -> Either [Char] Heard
heardOf raw = eitherDecodeStrict (encodeUtf8 raw)

-- | 'DeckShown' is how a preview shows a presentation: every slide, one
-- under the other, or one slide, the one of the cursor's line.
data DeckShown = AllSlides | CursorSlide
  deriving stock (Eq, Show)

-- | 'DeckShown' in the editor's message: the string @"deck"@ or
-- @"slide"@.
slidesFrom :: Value -> Parser DeckShown
slidesFrom = \case
  String "deck" -> pure AllSlides
  String "slide" -> pure CursorSlide
  _ -> parseFail "neither \"deck\" nor \"slide\""

-- | How the editor's preview shows a presentation, as JSON for the
-- editor's message ('slidesFrom' reads it), or "" for a document. The
-- editor keeps it on CodeMirror's host (@data-live-slides@), and its
-- CodeMirror sends it with the text (web/src/editor.js). Which slide the
-- editor's preview shows is left out: the window works it out from the
-- text and the line sent with it, so the value changes only when the way
-- of showing does.
liveSlides :: Maybe Preview.Slides -> Text
liveSlides = \case
  Nothing -> ""
  Just Preview.WholeDeck -> "\"deck\""
  Just Preview.CursorSlide -> "\"slide\""

-- | How the window shows a presentation: as the editor said with its last
-- text, once it has sent one; until then the whole deck when the page is
-- saved as a presentation, and as a document otherwise.
shownMode :: Bool -> Maybe (Maybe DeckShown) -> Maybe DeckShown
shownMode savedDeck = fromMaybe (if savedDeck then Just AllSlides else Nothing)

-- | What the window's preview shows of a text shown this way: nothing of
-- slides for a document, the whole deck, or the slide of the caret's
-- line, which the preview finds in the text, as the editor's preview does.
slidesWith :: Maybe DeckShown -> Maybe Preview.Slides
slidesWith = fmap $ \case
  AllSlides -> Preview.WholeDeck
  CursorSlide -> Preview.CursorSlide

-- | The page as saved: what the window shows until the editor speaks, its
-- facts, and the attachments its links resolve to, with their addresses.
data Fetched = Fetched Shown (Maybe Facts) [Attachment] Body.Addresses

fetchSaved :: (MonadWiki m) => UrlOwner -> Input -> m Fetched
fetchSaved owner input =
  getPage input.space.id input.path >>= \case
    Left e -> pure (Fetched (Failed e) Nothing [] Body.noAddresses)
    Right page -> do
      addresses <- Body.attachmentAddresses owner page.attachments
      pure (Fetched (Shows Saved page.title page.body) (Just Facts {page = page.id, createdAt = page.createdAt, template = page.template, deck = isPresentation page.kind}) page.attachments addresses)

data Action
  = Initialize
  | Finalize
  | Receive Input
  | Listened Text
  | ChooseWidth PageWidth
  | FollowLink ArticleLink
  | Followed (Follow Route)

type Slots = ("preview" .== H.Slot Preview.Query Preview.Output ())

-- | The name of a page on the channel between the wiki's windows: its
-- space's id and its path. The editor's CodeMirror is given the same
-- ("Wiki.App.View.Editor").
liveKey :: SpaceId -> [Slug] -> Text
liveKey (SpaceId sid) path = sid <> "/" <> T.intercalate "/" (map slugText path)

component :: forall query m. (MonadLoad m, MonadNotifications m, MonadIslands m, MonadUUID m, MonadIO m) => H.Component query Input ViewOutput m
component =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> do
          article <- H.newRefLabel "live-preview"
          found <- atOnce (fetchSaved noUrlOwner input)
          pure $ case found of
            Just (Fetched shown facts attachments addresses) -> State {input, facts, feed = Nothing, article, attachments, addresses, owners = Body.ownersOf noUrlOwner, page = 0, refreshes = 0, fetched = True, draft = derivedIn (savedDeck facts) (draftOf shown)}
            Nothing -> State {input, facts = Nothing, feed = Nothing, article, attachments = [], addresses = Body.noAddresses, owners = Body.ownersOf noUrlOwner, page = 0, refreshes = 0, fetched = False, draft = draftOf Loading}
      , render
      , eval = H.mkEval H.defaultEval {H.handleAction = handleAction, H.receive = Just . Receive, H.initialize = Just Initialize, H.finalize = Just Finalize}
      }
  where
    -- The page view's frame, with the window's line in the place of the
    -- page's bar of actions: what the window follows, and the width.
    render :: State -> H.ComponentHTML Action Slots m
    render st =
      [hh|
        <div class="live-preview page-view {{ Reading.widthClass width }}">
          <div class="actions page-actions live-preview-bar"><p class="live-preview-state" role="status">{{ stateText st.draft.shown }}</p>{{ Reading.widthSwitch ChooseWidth width }}</div>
          {{ bodyOf st }}
        </div>
      |]
      where
        width = st.input.context.pageWidth

    -- What the page view shows of a page as it reads it, in its order,
    -- each part the page view's own ("Wiki.App.View.Reading"); the text in
    -- the editor's preview, which marks each block's line to follow. Every
    -- part is the text's: none is left once the text is gone ('Closed').
    -- The text's element is @live-preview-body@ in every state. A text
    -- shown as slides has no "Contents" panel: its entries would lead to
    -- headings that are slides' titles, on cards.
    bodyOf :: State -> [H.ComponentHTML Action Slots m]
    bodyOf st = case st.draft.shown of
      Shows _ title text ->
        let slides = shownSlidesIn (savedDeck st.facts) st.draft
            contents = if isJust slides then Nothing else snd =<< mfilter ((== text) . fst) st.draft.entries
         in toList (Reading.templateNote . (\f -> f.template) =<< st.facts)
              <> [Reading.titleRow title text [] | not (Body.startsWithHeading text)]
              <> toList (st.facts >>= \f -> Reading.postInfo Followed st.input.context st.input.space st.input.pages f.page f.createdAt)
              <> [ [hh|
                <div class={{ Reading.mainClasses (isJust contents) False }}>
                  <div class="page-text live-preview-body" ref={{ st.article }}>{{ previewOf st title text slides }}{{ Reading.textEnd }}</div>
                  {% for entries in maybeToList contents %}
                    <div class="page-side">{{ Reading.contentsPanel FollowLink (place st) entries }}</div>
                  {% end %}
                </div>
              |]
                 ]
              <> Reading.attachmentList st.attachments st.addresses
      Failed e -> [[hh|<div class="live-preview-body">{{ errorView e }}</div>|]]
      Loading -> [[hh|<div class="live-preview-body"><p class="loading">Loading…</p></div>|]]
      Closed -> [[hh|<div class="live-preview-body"></div>|]]

    -- The text in the editor's preview, without its title: the title's
    -- row is above the column of the text, as on the page. The preview's
    -- outputs are left: an island's failure is marked in the editor's
    -- text, and whether a slide fits is measured by the editor's preview.
    previewOf :: State -> Text -> Text -> Maybe Preview.Slides -> H.ComponentHTML Action Slots m
    previewOf st title text slides = HH.slot_ "preview" () Preview.component Preview.Input {place = place st, page = textPage st, title, body = text, titled = False, slides, measureFits = False, cursorLine = editorsCaret st.draft}

    stateText :: Shown -> Text
    stateText = \case
      Shows Saved _ _ -> "The page as saved. Once its editor is open in another window, this follows what is typed there."
      Shows Editor _ _ -> "Following the editor."
      Shows Gone _ _ -> "The editor was closed: this is the text as it was last typed."
      Closed -> "The editor was closed. This space is encrypted, so nothing of the page is kept here: open the page again to read it."
      _ -> ""

    handleAction :: Action -> H.HalogenM State Action Slots ViewOutput m ()
    handleAction = \case
      Initialize -> do
        -- The channel first, so that an open editor is asked at once, and
        -- what it says is shown whether or not the page has loaded.
        input <- gets (\st -> st.input)
        -- On the loop, without a wait, so that the window cannot be
        -- finalized between listening and keeping what stops it.
        channel <- H.liftEffect (liftIO HS.create)
        subscription <- H.subscribe (Listened <$> channel.emitter)
        stop <- H.liftEffect (liftIO (input.listener.listen (liveKey input.space.id input.path) (HS.notify channel.listener)))
        modify (\st -> st {feed = Just (stop, subscription)})
        fetched <- gets (\st -> st.fetched)
        unless fetched $ do
          shownPage <- gets (\st -> st.page)
          owner <- Body.ensureOwned (\st -> st.owners) (\owners st -> st {owners})
          Fetched saved facts attachments addresses <- H.async (fetchSaved owner input)
          modifyFor shownPage $ \st ->
            let d = st.draft
                shown = case (d.shown, saved) of
                  -- The editor spoke while the page was loading: its text,
                  -- under its title, or the page's if it sent none.
                  (Shows source typed body, Shows _ title _) -> Shows source (if T.null typed then title else typed) body
                  (Shows {}, _) -> d.shown
                  (Closed, _) -> Closed
                  _ -> saved
             in st {attachments, addresses, facts, fetched = True, draft = derivedIn (savedDeck facts) d {shown}}
        H.raise Loaded
      Finalize -> do
        Body.releaseOwned (\st -> st.owners) (\owners st -> st {owners})
        stopListening
      Receive input -> do
        old <- gets (\st -> st.input)
        modify (\st -> st {input})
        -- Another page in the same window: its own text and attachments,
        -- and its own editor to listen for.
        when (liveKey old.space.id old.path /= liveKey input.space.id input.path) $ do
          stopListening
          -- The new page's fetch registers its own owner.
          Body.releaseOwned (\st -> st.owners) (\owners st -> st {owners})
          modify (\st -> st {draft = draftOf Loading, facts = Nothing, attachments = [], addresses = Body.noAddresses, page = st.page + 1, fetched = False})
          handleAction Initialize
      Listened raw -> case heardOf raw of
        Left _ -> pass
        Right heard
          | heard.closed -> modify $ \st -> case st.draft.shown of
              _ | isJust st.input.space.encryption -> st {draft = closedIn st.draft}
              Shows _ title body -> let d = st.draft in st {draft = d {shown = Shows Gone title body}}
              _ -> st
          | heard.uploaded -> do
              -- The page's attachments as the server has them now. The
              -- page as the server prerendered it is cached until the
              -- first route; this window has no other route, so the cache
              -- is told to fetch from now on.
              H.async endPreload
              modify (\st -> st {refreshes = st.refreshes + 1})
              owner <- Body.ensureOwned (\st -> st.owners) (\owners st -> st {owners})
              State {input, page = shownPage, refreshes = refresh} <- get
              H.async (fetchSaved owner input) >>= \case
                Fetched (Shows {}) _ attachments addresses ->
                  modifyFor shownPage (\st -> if st.refreshes == refresh then st {attachments, addresses} else st)
                -- Not fetched: the attachments as they were.
                _ -> pass
          -- The preview, if it shows a slide the writer flipped to here,
          -- shows the caret's again.
          | heard.focused -> H.tell "preview" () Preview.FollowCursor
          | otherwise -> do
              -- A message that changes nothing drawn hands the state back
              -- as it was, and nothing is rendered. The caret's slide,
              -- when it changes, is brought into view by the preview
              -- ('Preview.cursorLine'). The state handed back is the one
              -- given, not a new value that equals it: the library renders
              -- again for any other.
              state $ \st -> case heardIn (savedDeck st.facts) heard st.draft of
                Nothing -> ((), st)
                Just d -> ((), st {draft = d})
              for_ heard.line $ \n ->
                gets (\st -> st.article) >>= H.getRef >>= traverse_ (H.liftEffect . (`followLine` n))
      -- The same choice as on a page: the shell keeps it, and gives it back
      -- in the context.
      ChooseWidth width -> H.raise (ChoseWidth width)
      -- An entry of the "Contents" panel is followed as a link in the
      -- text is: scrolled to, with the address's fragment changed in place,
      -- so the route, and the editor followed, stay the same.
      FollowLink target -> do
        router <- gets (\st -> st.input.context.router)
        H.liftEffect (followArticleLink router target)
      Followed f -> gets (\st -> st.input.context.router) >>= (`Router.follow` f)

    -- Whether the page as saved is a presentation.
    savedDeck :: Maybe Facts -> Bool
    savedDeck = maybe False (\f -> f.deck)

    -- Change the state with what was read for a page, if the window still
    -- shows that page.
    modifyFor :: Int -> (State -> State) -> H.HalogenM State Action Slots ViewOutput m ()
    modifyFor shownPage f = modify (\st -> if st.page == shownPage then f st else st)

    stopListening :: H.HalogenM State Action Slots ViewOutput m ()
    -- On the loop, without a wait, so that a second change of page cannot
    -- stop the same feed again.
    stopListening =
      gets (\st -> st.feed)
        >>= traverse_
          ( \(stop, subscription) -> do
              modify (\st -> st {feed = Nothing})
              H.unsubscribe subscription
              H.liftEffect (liftIO stop)
          )

    -- Links are resolved from where the page is, as in its editor.
    place :: State -> Body.Place
    place st =
      Body.Place
        { Body.context = st.input.context
        , Body.space = st.input.space
        , Body.pages = st.input.pages
        , Body.path = st.input.path
        , Body.attachments = st.attachments
        , Body.urls = st.addresses.urls
        , Body.downloads = st.addresses.downloads
        , Body.frames = st.addresses.frames
        , Body.people = mempty
        }
