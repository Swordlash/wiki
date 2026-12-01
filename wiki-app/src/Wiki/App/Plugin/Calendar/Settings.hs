{-# LANGUAGE QuasiQuotes #-}

-- | The calendar's options ("Wiki.App.Plugin"'s 'Options'), in the
-- settings' section "Plugins": the calendars the reader subscribed to, and
-- "Add calendar".
--
-- The subscriptions are listed through the host, as the start page's
-- "Today" lists them ('OwnPages''s @list@): each calendar that can be read
-- is its name, a link to it, with "Unsubscribe"; one that cannot is the
-- row "Today" draws for it ("Wiki.App.Plugin.Calendar.Rows").
--
-- "Add calendar" subscribes the reader to a calendar in their personal
-- space ('Personal'): to one already in that space, anywhere in it, that
-- they are not subscribed to, if there is one; otherwise to one it makes
-- at the top of the space, titled "Calendar". The subscription is an edit of the options as the
-- server keeps them, as the calendar's "Subscribe" makes it
-- ('EditOptions'). What is asked, and when, is the machine's
-- ("Wiki.App.Plugin.Calendar.Settings.Machine"), which the surface runs:
-- each event is one step, and the step's effects are carried out in their
-- order, none waiting.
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
import Halogen.Machine qualified as Machine
import Halogen.Sync qualified as Sync
import Halogen.TH (hh)
import Protolude hiding (State)
import Wiki.App.Plugin (Link, LinkClick, OptionsChange (..), OptionsInput (..), OptionsOutput (..), OwnPage (..), OwnPages (..), Personal (..), Unreached (..), attr, followLink, linkProps)
import Wiki.App.Plugin.Calendar.Brief.Machine qualified as M'
import Wiki.App.Plugin.Calendar.Options (Subscription (..), subscribe, subscriptions, unsubscribe)
import Wiki.App.Plugin.Calendar.Rows qualified as Rows
import Wiki.App.Plugin.Calendar.Settings.Machine qualified as M
import Wiki.Core.Id (PageId)
import Wiki.Core.Page (PageSummary (..))

-- | What the host's list gives for a subscribed calendar.
type Row = Either Unreached OwnPage

data State m = State
  { input :: OptionsInput m
  , machine :: Machine.Machine () (M.Event Row) (M.Model Row)
  }

data Action m
  = Initialize
  | Receive (OptionsInput m)
  | Add
  | TryAgain
  | Unsubscribe PageId
  | Followed Link LinkClick

-- | The title of a calendar "Add calendar" makes.
madeTitle :: Text
madeTitle = "Calendar"

-- | What the machine is told of the surface's input.
machineInput :: OptionsInput m -> M.Input
machineInput i =
  M.Input
    { reader = i.reader
    , user = isJust i.user
    , subscribed = [(s.page, s.space) | s <- subscriptions i.options]
    , personal = isRight i.personal
    , settled = i.pageSettled
    , writing = i.writingOptions
    , settingsRead = i.settingsRead
    }

component :: forall m. (Typeable m, MonadIO m) => H.Component (Const Void) (OptionsInput m) OptionsOutput m
component =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> pure State {input, machine = Machine.new (M.initial (machineInput input))}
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
          {% for why in maybeToList (model.problem <|> st.input.refused) %}<p class="error calendar-options-problem" role="alert">{{ why }}</p>{% end %}
          {% if failedRows %}
            <div class="error stale-reload">
              <p>Some of your calendars could not be read.</p>
              <button type="button" class="retry" onClick={{ const TryAgain }}>Try again</button>
            </div>
          {% end %}
        </section>
      |]
      where
        model = Machine.current st.machine
        subs = subscriptions st.input.options
        busy' = M.busy model
        subscribed = case (subs, st.input.own, model.listed) of
          ([], _, _) -> [hh|<p class="calendar-options-none">You are subscribed to no calendar. “Today” on the start page shows the entries of the calendars you subscribe to.</p>|]
          (_, Just own, Just answer) -> [hh|<ul class="calendar-subscriptions">{% for s in subs %}{{ row own answer s }}{% end %}</ul>|]
          _ -> [hh|<p class="calendar-options-reading">Reading your calendars…</p>|]
        failedRows = case model.listed of
          Just answer -> not (null [() | Left (Unlisted _) <- Map.elems answer])
          Nothing -> False
        unsubscribeButton :: PageId -> H.ComponentHTML (Action m) Empty m
        unsubscribeButton p = [hh|<button type="button" class="calendar-unsubscribe" {{ [attr "aria-busy" "true" | busy'] }} {{ [attr "aria-disabled" "true" | busy'] }} onClick={{ const (Unsubscribe p) }}>Unsubscribe</button>|]
        row own answer s = case Map.lookup s.page answer of
          Just (Right o) ->
            let l = own.link o.ref
             in [hh|
                  <li class="calendar-subscribed">
                    <a {{ linkProps l (Followed l) }}>{{ o.page.title }}</a>
                    <button type="button" class="calendar-unsubscribe" {{ [attr "aria-busy" "true" | busy'] }} {{ [attr "aria-disabled" "true" | busy'] }} onClick={{ const (Unsubscribe s.page) }}>Unsubscribe</button>
                  </li>
                |]
          -- However its list answered, a row says what it can and can be
          -- unsubscribed from: the edit needs the page's id alone.
          Just (Left u) -> case Rows.unlistedOf u of
            gone@M'.Gone -> [hh|<li class="calendar-subscribed">{{ Rows.unlistedRow own.permanent busy' Unsubscribe Followed s.page gone }}</li>|]
            gone@(M'.NotCalendar _) -> [hh|<li class="calendar-subscribed">{{ Rows.unlistedRow own.permanent busy' Unsubscribe Followed s.page gone }}</li>|]
            M'.Failed _ -> [hh|<li class="calendar-subscribed"><span class="calendar-options-unread">A calendar that could not be read.</span>{{ unsubscribeButton s.page }}</li>|]
            locked -> [hh|<li class="calendar-subscribed">{{ Rows.unlistedRow own.permanent busy' Unsubscribe Followed s.page locked }}{{ unsubscribeButton s.page }}</li>|]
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
      Initialize -> gets (\st -> st.input) >>= happen . M.Inputs . machineInput
      -- The host gives the input at each of its renders: taken, and told
      -- the machine, in one step.
      Receive input -> do
        modify (\st -> st {input})
        happen (M.Inputs (machineInput input))
      Add -> happen M.Pressed
      TryAgain -> happen M.Retried
      Unsubscribe p -> happen (M.Unsubscribed p)
      Followed l click -> followLink l click

    happen :: M.Event Row -> H.HalogenM (State m) (Action m) Empty OptionsOutput m ()
    happen = Machine.happen machineSpec

    machineSpec :: Machine.Spec () (State m) (Action m) Empty OptionsOutput m (M.Event Row) M.Effect (M.Model Row)
    machineSpec = Machine.Spec {Machine.step = M.step, Machine.carry = carry, Machine.get = \st -> st.machine, Machine.set = \machine st -> st {machine}}

    -- The asks are forked through the host's capabilities of this step's
    -- input; an edit is told the host at once.
    carry :: M.Effect -> Machine.Carry () (State m) (Action m) Empty OptionsOutput m (M.Event Row)
    carry = \case
      M.List ticket wanted ->
        Machine.AskWith
          (gets (\st -> st.input.own))
          (\own -> Machine.run (maybe (pure mempty) (\o -> o.list [(p, Just s) | (p, s) <- wanted]) own))
          ( \case
              Right answer -> M.Listed ticket answer
              Left _ -> M.Listed ticket (Map.fromList [(p, Left (Unlisted "Your calendars could not be listed.")) | (p, _) <- wanted])
          )
      M.FindPersonal ticket ->
        Machine.AskWith
          (gets (\st -> st.input.personal))
          (\personal -> Machine.run (either (const (pure (Left notEnabled))) (\p -> map (map (\o -> (o.page.id, o.page.space))) <$> p.pages) personal))
          (M.Found ticket . either (const (Left "Your personal space could not be read.")) identity)
      M.Make ticket ->
        Machine.AskWith
          (gets (\st -> st.input.personal))
          (\personal -> Machine.run (either (const (pure (Left notEnabled))) (\p -> p.make madeTitle "") personal))
          (M.Made ticket . either (const (Left "The calendar could not be made.")) identity)
      M.Subscribe (page, space) -> Machine.Now (Sync.raise (EditOptions (ChangeOptions (subscribe Subscription {page, space}))))
      M.Unsubscribe p -> Machine.Now (Sync.raise (EditOptions (ChangeOptions (Right . unsubscribe p))))

    notEnabled = "Your personal space is not enabled."
