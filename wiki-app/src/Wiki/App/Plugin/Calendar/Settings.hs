{-# LANGUAGE QuasiQuotes #-}

-- | The calendar's options ("Wiki.App.Plugin"'s 'Options'), in the
-- settings' section "Plugins": the calendars the reader subscribed to, and
-- "Add calendar".
--
-- The subscriptions are listed through the host, as the start page's
-- "Today" lists them ('OwnPages''s @list@): each calendar that can be read
-- is its name, a link to it, with "Unsubscribe"; one that cannot is the
-- row "Today" draws for it ("Wiki.App.Plugin.Calendar.Rows"). Nothing is
-- listed before the page has settled.
--
-- "Add calendar" subscribes the reader to a calendar in their personal
-- space ('Personal'), in order: to a calendar already at the top of that
-- space that they are not subscribed to, if there is one; otherwise to a
-- calendar it makes there, titled "Calendar". So a second press, after a
-- failure between the making and the subscribing, makes no second
-- calendar. One ask is out at a time, the button is busy meanwhile, and a
-- failure says why and leaves what was done. The subscription is an edit
-- of the options as the server keeps them, as the calendar's "Subscribe"
-- makes it ('EditOptions'). A change of reader drops the press under way.
--
-- While the reader's personal space is not enabled, the button stays in
-- the Tab order and does nothing: it is @aria-disabled@, with the line
-- under it as its description and the same words as its title, for a
-- pointer. The line links to where the space is enabled.
module Wiki.App.Plugin.Calendar.Settings
  ( component
  , madeTitle
  )
where

import Data.Map.Strict qualified as Map
import Data.Row (Empty)
import Halogen qualified as H
import Halogen.TH (hh)
import Protolude hiding (State)
import Wiki.App.Plugin (Link, LinkClick, OptionsChange (..), OptionsInput (..), OptionsOutput (..), OwnPage (..), OwnPages (..), Personal (..), Unreached, attr, followLink, linkProps)
import Wiki.App.Plugin.Calendar.Options (Subscription (..), isSubscribed, subscribe, subscriptions, unsubscribe)
import Wiki.App.Plugin.Calendar.Rows qualified as Rows
import Wiki.Core.Id (PageId)
import Wiki.Core.Page (PageSummary (..))

data State m = State
  { input :: OptionsInput m
  , listed :: Maybe (Map PageId (Either Unreached OwnPage))
  -- ^ The subscriptions as the last list answered them; 'Nothing' before
  -- a list of this reader's answered.
  , lists :: Int
  -- ^ The number of the last list asked: an older one's answer is dropped.
  , pressing :: Maybe Int
  -- ^ The number of the press of "Add calendar" under way, if one is.
  , presses :: Int
  , sent :: Bool
  -- ^ Whether an edit was told the host that the input has not shown
  -- yet. Until it does, no other edit is told.
  , problem :: Maybe Text
  -- ^ Why the last press did not do all it does.
  }

data Action m
  = Initialize
  | Receive (OptionsInput m)
  | Add
  | Unsubscribe PageId
  | Followed Link LinkClick

-- | The title of a calendar "Add calendar" makes.
madeTitle :: Text
madeTitle = "Calendar"

component :: forall m. (Typeable m, MonadIO m) => H.Component (Const Void) (OptionsInput m) OptionsOutput m
component =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> pure State {input, listed = Nothing, lists = 0, pressing = Nothing, presses = 0, sent = False, problem = Nothing}
      , render
      , eval =
          H.mkEval
            H.defaultEval
              { H.handleAction = handleAction
              , H.receive = Just . Receive
              , H.initialize = Just Initialize
              }
      }
  where
    render :: State m -> H.ComponentHTML (Action m) Empty m
    render st =
      [hh|
        <section class="calendar-options" aria-label="Calendar">
          <h3>Calendar</h3>
          {{ subscribed }}
          {{ addButton }}
          {% for why in maybeToList st.problem %}<p class="error calendar-options-problem" role="alert">{{ why }}</p>{% end %}
        </section>
      |]
      where
        subs = subscriptions st.input.options
        busy' = busy st
        subscribed = case (subs, st.input.own, st.listed) of
          ([], _, _) -> [hh|<p class="calendar-options-none">You are subscribed to no calendar. “Today” on the start page shows the entries of the calendars you subscribe to.</p>|]
          (_, Just own, Just answer) -> [hh|<ul class="calendar-subscriptions">{% for s in subs %}{{ row own answer s }}{% end %}</ul>|]
          _ -> [hh|<p class="calendar-options-reading">Reading your calendars…</p>|]
        row own answer s = case Map.lookup s.page answer of
          Just (Right o) ->
            let l = own.link o.ref
             in [hh|
                  <li class="calendar-subscribed">
                    <a {{ linkProps l (Followed l) }}>{{ o.page.title }}</a>
                    <button type="button" class="calendar-unsubscribe" {{ [attr "aria-busy" "true" | busy'] }} {{ [attr "aria-disabled" "true" | busy'] }} onClick={{ const (Unsubscribe s.page) }}>Unsubscribe</button>
                  </li>
                |]
          Just (Left u) -> [hh|<li class="calendar-subscribed">{{ Rows.unlistedRow own.permanent busy' Unsubscribe Followed s.page (Rows.unlistedOf u) }}</li>|]
          -- Subscribed since the list: read with the next one.
          Nothing -> [hh|<li class="calendar-subscribed calendar-options-reading">Reading…</li>|]
        addButton = case st.input.personal of
          Right _ ->
            [hh|
              <p class="calendar-add-line">
                <button type="button" class="calendar-add" {{ [attr "aria-busy" "true" | busy'] }} {{ [attr "aria-disabled" "true" | busy'] }} onClick={{ const Add }}>Add calendar</button>
              </p>
            |]
          Left enable ->
            [hh|
              <div class="calendar-add-line">
                <button type="button" class="calendar-add" aria-disabled="true" aria-describedby="calendar-add-why" title="Enable your personal space in Profile to unlock this.">Add calendar</button>
                <p id="calendar-add-why" class="calendar-add-why">Enable your personal space in <a {{ linkProps enable (Followed enable) }}>Profile</a> to unlock this.</p>
              </div>
            |]

    handleAction :: Action m -> H.HalogenM (State m) (Action m) Empty OptionsOutput m ()
    handleAction = \case
      Initialize -> relist
      -- The host gives the input at each of its renders. Another reader:
      -- the press under way and the list are not theirs. An edit told is
      -- shown, or refused, by a change of the options or of their writing.
      -- The subscriptions changed, or the page settled: listed again.
      Receive input -> do
        st <- get
        let readerChanged = input.reader /= st.input.reader
            moved = input.options /= st.input.options || input.writingOptions /= st.input.writingOptions || input.settingsRead /= st.input.settingsRead || readerChanged
        put
          st
            { input
            , sent = st.sent && not moved
            , problem = if readerChanged then Nothing else st.problem
            , pressing = if readerChanged then Nothing else st.pressing
            , listed = if readerChanged then Nothing else st.listed
            }
        when (readerChanged || input.pageSettled /= st.input.pageSettled || subscriptions input.options /= subscriptions st.input.options) relist
      Add -> do
        st <- get
        case st.input.personal of
          Right personal
            | isJust st.input.user && not (busy st) -> do
                let n = st.presses + 1
                modify (\s -> s {presses = n, pressing = Just n, problem = Nothing})
                found <- H.async personal.pages
                still n $ case found of
                  Left why -> failed why
                  Right tops -> do
                    options <- gets (\s -> s.input.options)
                    case [o | o <- tops, not (isSubscribed o.page.id options)] of
                      o : _ -> subscribeTo o
                      [] -> do
                        made <- H.async (personal.make madeTitle "")
                        still n (either failed subscribeTo made)
          _ -> pass
      Unsubscribe p -> do
        st <- get
        when (isJust st.input.user && not (busy st)) $ do
          modify (\s -> s {sent = True, problem = Nothing})
          H.raise (EditOptions (ChangeOptions (Right . unsubscribe p)))
      Followed l click -> followLink l click

    busy st = st.sent || isJust st.pressing || st.input.writingOptions || not st.input.settingsRead

    -- The rest of a press, while it is still the one under way.
    still n k = gets (\s -> s.pressing == Just n) >>= (`when` k)

    failed why = modify (\s -> s {pressing = Nothing, problem = Just why})

    -- The subscription, as an edit of the options the server keeps.
    subscribeTo o = do
      modify (\s -> s {pressing = Nothing, sent = True})
      H.raise (EditOptions (ChangeOptions (subscribe Subscription {page = o.page.id, space = o.page.space})))

    -- The subscriptions listed, once the page has settled; an older list's
    -- answer is dropped.
    relist = do
      st <- get
      for_ st.input.own $ \own ->
        when st.input.pageSettled $ do
          let n = st.lists + 1
              wanted = [(s.page, Just s.space) | s <- subscriptions st.input.options]
          modify (\s -> s {lists = n})
          unless (null wanted) $ do
            answer <- H.async (own.list wanted)
            current <- gets (\s -> s.lists == n)
            when current (modify (\s -> s {listed = Just answer}))
