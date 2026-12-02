{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Budgets, a built-in plugin ("Wiki.App.Plugin"; WP5.142 of
-- docs/PLAN.md, issue #399): a kind of page, "budget", whose page is a
-- sheet of expenses. The sheet's months are the pages directly under it
-- titled with a month (@2026-11@), each holding a table of expenses
-- ("Wiki.Plugin.Budget.Format"); its settings (currency, settlement, categories)
-- are a list marked @{.budget}@ in its own text. The page view shows the
-- sheet's own text as a document's, and the sheet's surface after it.
--
-- The surface shows one period at a time, the week, the month or the
-- year of today ('Wiki.Plugin.Budget.Sums.View'), with the period's
-- expenses listed by date or by category, the lines of its months' pages
-- that could not be read, and a summary per category or per stretch of
-- time (the days of the week, the weeks of the month, the months of the
-- year) with the total ("Wiki.Plugin.Budget.Sums"). It lists the sheet's
-- months as links, and shows its settings.
--
-- Each month's page is read through the page view's read of it ('Child''s
-- @readText@, decrypted in this browser in an encrypted space) and parsed
-- in the read's work, once the reader's clock has said what today is.
-- Which page is read and when is the machine's
-- ("Wiki.Plugin.Budget.Machine"), which the surface runs. The surface's
-- first render draws from its input alone: in the page the server renders
-- there is no clock, so it shows the switch, the months and the settings,
-- and a place for the expenses.
--
-- Amounts are drawn as the wiki writes them ('writeAmount': @-1234.50@),
-- followed by the sheet's currency code when it names one.
--
-- A reader who may edit the page adds an expense with the sheet's form:
-- the day (today by default, from the reader's clock), a category of the
-- sheet, the amount (a comma or a point, read with 'readAmount'), a note,
-- and with "Settlement" on who paid. The form is cleared at once, and the
-- focus is put in the new form's amount, so that the next expense can be
-- typed at once; the expense is shown as being added ("Adding…") until its month's page is
-- read again with it. The host writes it ('KindInput''s @write@): it
-- appends the row to the first page under the sheet titled with the
-- expense's month, or makes that page, reading the sheet's settings from
-- the sheet's text as it is when the write runs. A refused expense is
-- shown with why, "Try again" and "Discard". An expense whose write's
-- answer did not arrive may be on its page: it is shown as "It may have
-- been added", with what happened, a link to its month's page, "Add
-- again" and "Discard", and the month's pages are read again; it is never
-- sent again by itself. The writes are the
-- machine's too: one out at a time, in the order asked. The surface tells
-- the page view their state ('Writes'), so that a link followed while one
-- is under way waits for it, and one followed while a refused expense is
-- shown asks first.
--
-- The form's fields hold what the reader types; no render writes it. A
-- field's default is its @value@ attribute, which a browser shows only
-- until the reader types: a render that comes between a key and the
-- program's handling of its input event (an answer of a read, a write,
-- the pages listed again) leaves the text alone. Halogen's @value@
-- property would put the text the state had back on such a render
-- ('Form'). So the submit reads every field from its element, the list of
-- categories and "Paid by" included, and a new form is new elements
-- ('Form''s @number@): what is sent is what the reader sees.
--
-- Who paid: the reader, by their login. The sheet's administrators (the
-- space's administrators, and the sheet's author) have a field "Paid by"
-- instead, filled with their own login ('paidByDefault': @\@login@ where
-- a mention can name the login): @\@@ and a login is
-- that user, any other text a person named so, nothing is unknown. That
-- rule is the form's only: the cell is text of the page, which whoever may
-- edit the page may change in the editor.
--
-- A reader who may edit corrects or deletes an expense from the list:
-- each readable row has "Edit" and "Delete". "Edit" puts a form in the
-- row's place, the add form's fields with the row's values as their
-- defaults, read from the elements at "Save" as the add form's are. A
-- reader who does not administer the sheet has no "Paid by" there, and the
-- payer stays as it was. A field left as the form showed it gives the
-- row's own value, and the cell stays as written ('correctedExpense').
-- "Delete" asks in the row: "Delete this expense?". One row is open at a
-- time. The write is made on the month's text the row was read from,
-- under the settings that read was made under, or not at all
-- ('M.rowChange'): the row's key (its line and its counts of equal rows)
-- finds the line inside that text, and the host writes exactly that page,
-- while its title still names the row's month. When the page changed
-- since, the write is refused with "This expense's page changed since you
-- saw it.", and an open row whose page's read is no longer the one it was
-- opened on closes and says why (the machine's rule 1), in the empty
-- sheet too. Edit and Delete
-- are not offered on a page while any write of it, an add included, is
-- under way or refused (the machine's rule 2), and a row that cannot be
-- read is corrected on its page. The corrections and the deletes go
-- through the same queue as the expenses added, and the list of writes
-- shows them: "Changing…", "Deleting…", refused with why and "Discard",
-- and "Try again" while the read of the page kept is still the one the
-- write was bound to (the machine's rule 3); or, when the answer did not
-- arrive, "It may have been changed" or "It may have been deleted", with
-- the page's link and "Discard" only. Such a write is never sent again:
-- the page shows whether it was made. The list shows a row's note as the row shows
-- it ('noteShown').
--
-- Accepted from the start: text typed into an open edit form is not
-- guarded when the page is left (only writes are); moving an expense to
-- another month is a delete and an add; a delete is not undone from the
-- sheet (the page's history holds the version before it).
--
-- Changing the settings is done in the editor. With the plugin off, "New
-- page" offers no budget, and a sheet's page is shown as a document.
module Wiki.App.Plugin.Budget
  ( budget
  , budgetId
  , expenseWrite
  , machineInput
  , noteShown
  , paidByDefault
  , payerKept
  , payerOfField
  , surface

    -- * The form to correct a row
  , Typed (..)
  , Field (..)
  , openedWith
  , correctedExpense
  )
where

import Control.Monad.UUID (MonadUUID)
import DOM.HTML.Indexed qualified as I
import Data.Coerce (coerce)
import Data.Map.Strict qualified as Map
import Data.Row (Empty)
import Data.Text qualified as T
import Data.Time (Day, LocalTime (..), defaultTimeLocale, formatTime, toGregorian)
import Data.Time.Calendar (DayPeriod (..))
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Halogen.JSBits (Inert)
import Halogen.JSBits.Fields (Member (..), jsFields)
import Halogen.Machine qualified as Machine
import Halogen.Sync qualified as Sync
import Halogen.TH (hh)
import Protolude hiding (State)
import Web.DOM.Element qualified as Element
import Web.DOM.Internal.Types (Element (..))
import Web.HTML.HTMLElement qualified as HTMLElement
import Web.HTML.HTMLInputElement qualified as HTMLInputElement
import Wiki.App.Plugin (Child (..), ChildData (..), KindData (..), KindInput (..), KindOutput (..), KindView (..), Link, LinkClick, Manifest (..), PageText (..), PageWrite (..), Plugin (..), PluginId, ReaderClock (..), Target (..), WriteFailure (..), WritesState (..), attr, builtin, followLink, kindData, linkAddress, linkProps)
import Wiki.Core.Id (PageId (..))
import Wiki.Core.Markdown.Ast (Block (..), Inline (..), classes, mentionsWhole, plainText)
import Wiki.Core.Markdown.Html qualified as Html
import Wiki.Core.Markdown.Render (defaultOptions, renderBlocks)
import Wiki.Core.Page (Page (..), PageSummary (..))
import Wiki.Core.PageKind (budgetKind)
import Wiki.Core.User qualified as User
import Wiki.Core.Version (Author (..))
import Wiki.Plugin.Budget.Amount (currencyCode, minorDigits, readAmount, writeAmount)
import Wiki.Plugin.Budget.Format (Category (..), Expense (..), Payer (..), Row (..), RowKey (..), Settings (..), YearMonth, appendExpense, categoryOf, monthName, readSettings, rowKey, rowProblemText, writeErrorText)
import Wiki.Plugin.Budget.Machine qualified as M
import Wiki.Plugin.Budget.Sums (CategorySum (..), Period (..), SortBy (..), Stretch (..), Sums (..), View (..), monthOfTitle, monthTitle, sortedBy)

-- | 'CategoryList' is the form's list of categories, a @\<select>@
-- element. haskell-halogen has no type for a list, so the wiki reads its
-- @value@ through this one: the value of the option shown as chosen.
newtype CategoryList = CategoryList Element
  deriving newtype (Inert)

$( jsFields
     ''CategoryList
     [ -- The value of the option chosen.
       Live "value" ''Text
     ]
 )

-- | The plugin.
budget :: (Typeable m, MonadUUID m, MonadIO m) => Plugin m
budget =
  Plugin
    { manifest
    , diagnostics = Nothing
    , agent = Nothing
    , pageKind = Just KindView {kind = budgetKind, label = "Budget", hint = "A sheet of expenses by week, month and year, kept in the pages under it titled with a month.", surface}
    , start = Nothing
    , options = Nothing
    }

-- | The plugin's id.
budgetId :: PluginId
budgetId = manifest.id

manifest :: Manifest
manifest = builtin "budget" "Budgets" "A kind of page that sums expenses by category and by week, month and year: the pages under it titled with a month, each holding a table of expenses, as the templates “Budget” and “Budget with settlement” start a sheet."

-- | What the machine is told of the surface's input, made from the
-- input's data, without the reads and the clock: the reader's session,
-- the sheet's page, every page under it whose title is a month (a
-- template is none) with its address and the time of its latest version
-- as the list gives them, in the space's order, and the settings read from
-- the sheet's text. The address is the one 'Child''s link leads to: the
-- host makes the child's read at the same address.
machineInput :: KindData -> M.Input
machineInput given =
  M.Input
    { reader = given.reader
    , sheet = given.page.id
    , months = [M.Listed {page = c.page.id, address = M.Address (linkAddress c.link), month = m, version = M.Version c.page.updatedAt} | c <- given.under, not c.page.template, Just m <- [monthOfTitle c.page.title]]
    , settings = readSettings given.page.body
    }

data State m = State
  { input :: KindInput m
  , machine :: Machine.Machine () (M.Event (Child m)) (M.Model (Child m))
  -- ^ The reads of the months' pages, what they gave, the reader's
  -- choices of view, order and summary, and the expenses being added.
  , form :: Form
  , formRef :: H.RefLabel
  -- ^ The form's element, which stays while its fields are made anew:
  -- the submit reads the fields in it, and focuses the new amount.
  , editRef :: H.RefLabel
  -- ^ The form of the row open to correct, while there is one: "Save"
  -- reads the fields in it.
  , editProblem :: Maybe (Int, (Field, Text))
  -- ^ What is wrong with a field of the form of the open row with this
  -- number, after a "Save" that sent nothing.
  }

-- | 'Form' is what the surface keeps of the form to add an expense. The
-- text typed in a field is not kept: the field's element holds it, and
-- the submit reads it there ('fieldsIn'). The reason: Halogen sets a
-- rendered @value@ property again on every render where the element's
-- value differs, and on wasm an input event's value is read when the
-- program handles the event, not when the browser sends it. A render
-- between the two (the sheet renders when a read or a write answers)
-- would put the state's older text back, and the event would then read
-- that text. So the fields have no @value@ property, only their default
-- as the @value@ attribute, which does not replace what was typed.
data Form = Form
  { number :: Int
  -- ^ Which form this is. The fields are keyed by it: a submit, and
  -- another reader or sheet, make a new form, whose fields are new
  -- elements with the defaults. An event from a field of an earlier form
  -- is ignored.
  , defaultDay :: Maybe Day
  -- ^ The day field's default: today, where there is a clock; none in
  -- the page the server renders.
  , problem :: Maybe (Field, Text)
  -- ^ What is wrong with a field, after a submit that sent nothing.
  }

-- | 'Typed' is what the form's fields hold at a submit, as their elements
-- give it.
data Typed = Typed
  { typedDay :: Text
  -- ^ The day, as the date input gives it (@2026-12-02@).
  , chosenCategory :: Text
  -- ^ The category the list shows as chosen.
  , typedAmount :: Text
  , typedNote :: Text
  , typedPayer :: Maybe Text
  -- ^ Who paid, as an administrator of the sheet types it: their own
  -- login as @\@login@ to start with. 'Nothing' when the form shows no
  -- such field.
  }

-- | 'Field' is a field of the form that can be wrong.
data Field = DayField | AmountField
  deriving stock (Eq, Show)

data Action m
  = Initialize
  | Receive (KindInput m)
  | ChoseView View
  | ChoseSort SortBy
  | ChoseSummary M.Summary
  | TryAgain
  | Followed Link LinkClick
  | -- | A field of the form with this number was typed in, or its list
    -- of categories changed: what is wrong is said no more.
    Edited Int
  | Submit
  | AddAgain M.WriteTicket
  | Discard M.WriteTicket
  | -- | "Edit" on the row of this page with this key.
    OpenEdit PageId RowKey
  | -- | "Delete" on the row of this page with this key.
    AskDelete PageId RowKey
  | -- | "Cancel" on the open row with this number.
    CloseRow Int
  | -- | "Save" on the open row with this number.
    SaveRow Int
  | -- | "Delete" in the question of the open row with this number.
    ConfirmDelete Int
  | -- | A field of the open row's form with this number was typed in: what
    -- is wrong is said no more.
    EditedRow Int

-- | The sheet. The reads of its months' pages are a machine's
-- ("Wiki.Plugin.Budget.Machine"): the surface steps it with its input,
-- today's date, the reader's choices and "Try again", and carries out its
-- reads.
surface :: forall m. (Typeable m, MonadUUID m, MonadIO m) => H.Component (Const Void) (KindInput m) KindOutput m
surface =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> do
          formRef <- H.newRefLabel "budget-add"
          editRef <- H.newRefLabel "budget-edit"
          pure State {input, machine = Machine.new (M.initial (machineInput (kindData input))), form = newForm 0 Nothing, formRef, editRef, editProblem = Nothing}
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
        <section class="budget-sheet" aria-label="Expenses">
          {% if null (M.months model) %}
            {{ emptySheet }}
            {{ noticeShown }}
            {{ addForm }}
            {{ pendingList }}
          {% else %}
            {{ controls }}
            {{ addForm }}
            {{ pendingList }}
            {{ body }}
            {{ monthsList }}
          {% end %}
          {{ settingsShown }}
        </section>
      |]
      where
        model = Machine.current st.machine
        settings = model.input.settings
        linkOf l = (\c -> c.link) <$> childOf st l.page

        emptySheet
          | st.input.mayEdit = [hh|<p class="budget-empty">No expenses yet. Add the first one below; it goes on a page under this sheet titled with its month, such as 2026-12.</p>|]
          | otherwise = [hh|<p class="budget-empty">No expenses yet.</p>|]

        -- The form to add an expense, for a reader who may edit the sheet.
        -- Each field has its label; Enter in a field submits. The form's
        -- element stays; its fields are keyed by the form's number, each
        -- by its name too, so that a new form is new fields, and "Paid by"
        -- shown or not moves no other field's text to another field.
        ids = "budget-add-" <> st.input.page.id.text
        problemOf f = case st.form.problem of
          Just (g, why) | g == f -> Just why
          _ -> Nothing
        invalid f = [attr "aria-invalid" "true" | isJust (problemOf f)] <> [attr "aria-describedby" (ids <> fieldName f) | isJust (problemOf f)]
        current = st.form.number
        addForm
          | not st.input.mayEdit = []
          | otherwise =
              [ [hh|
                  <form class="budget-add" aria-label="Add an expense" ref={{ st.formRef }} {{ HE.preventingDefault (HE.onSubmit (const Submit)) }}>
                    <h4>Add an expense</h4>
                    {{ fields }}
                    <button type="submit" class="primary">Add</button>
                  </form>
                |]
              ]
        fields =
          HH.keyed
            @I.HTMLdiv
            (HH.ElemName "div")
            [HP.class_ "budget-add-fields"]
            ( [(keyOf "day", dayField), (keyOf "category", categoryField), (keyOf "amount", amountField)]
                <> [(keyOf "paid-by", payerField) | settings.settlement && administers st.input]
                <> [(keyOf "note", noteField)]
            )
        keyOf name = name <> "-" <> show current
        dayField =
          [hh|
            <label class="field budget-add-day">
              <span>Day</span>
              <input type="date" name="day" {{ attr "value" (maybe "" isoText st.form.defaultDay) }} {{ invalid DayField }} onValueInput={{ const (Edited current) }}>
              {% for why in maybeToList (problemOf DayField) %}<span class="budget-add-problem" id={{ ids <> fieldName DayField }}>{{ why }}</span>{% end %}
            </label>
          |]
        -- The sheet's categories, keyed by name, so that a change of the
        -- settings keeps the reader's choice on its option. The first is
        -- the default, marked by the attribute.
        categoryField =
          [hh|
            <label class="field budget-add-category">
              <span>Category</span>
              {{ HH.keyed @I.HTMLselect (HH.ElemName "select") [attr "name" "category", HE.onValueChange (const (Edited current))] [(c.name, categoryOption (i == 0) c) | (i, c) <- zip [0 :: Int ..] settings.categories] }}
            </label>
          |]
        categoryOption isDefault c = [hh|<option {{ [attr "value" c.name] <> [attr "selected" "" | isDefault] }}>{{ c.name }}</option>|]
        amountField =
          [hh|
            <label class="field budget-add-amount">
              <span>Amount{{ maybe "" ((" in " <>) . currencyCode) settings.currency :: Text }}</span>
              <input type="text" name="amount" inputmode="decimal" autocomplete="off" {{ invalid AmountField }} onValueInput={{ const (Edited current) }}>
              {% for why in maybeToList (problemOf AmountField) %}<span class="budget-add-problem" id={{ ids <> fieldName AmountField }}>{{ why }}</span>{% end %}
            </label>
          |]
        payerField =
          [hh|
            <label class="field budget-add-payer">
              <span>Paid by</span>
              <input type="text" name="paid-by" autocomplete="off" {{ attr "value" (loginField st.input) }} onValueInput={{ const (Edited current) }}>
            </label>
          |]
        noteField =
          [hh|
            <label class="field budget-add-note">
              <span>Note</span>
              <input type="text" name="note" autocomplete="off" onValueInput={{ const (Edited current) }}>
            </label>
          |]

        -- The writes asked, in the order asked: being added, changed or
        -- deleted; refused with why, "Discard", and "Try again" when it may
        -- be sent again ('M.mayAddAgain'); or, when
        -- the write's answer did not arrive, said to be maybe added,
        -- changed or deleted, with what happened and a link to each page
        -- it may have written. An add has "Add again" and "Discard" then,
        -- and while the sheet lists no page for its month, says so (the
        -- write may have made one, and the pages are listed again). A
        -- correction or a delete has "Discard" only: the page, read again,
        -- shows whether it was made (the machine's rule 5). Its place
        -- is there with no write too, so that the list coming or going
        -- moves none of the sheet's elements after it: a form open in the
        -- list of expenses keeps what was typed in it.
        pendingList =
          [ [hh|
              <div class="budget-pending-place">
                {% if not (null model.adding) %}
                <ul class="budget-pending" aria-label="Expenses being saved">
                  {% for a in model.adding %}
                    <li class={{ pendingClass a.state }}>
                      {{ pendingWhat a }}
                      {% for why in maybeToList (refusalOf a.state) %}
                        <span class="budget-pending-state" role="alert">{{ refusedWords a.change }} {{ why }}</span>
                        <span class="budget-pending-actions">
                          {% if M.mayAddAgain model a %}<button type="button" class="retry" onClick={{ const (AddAgain a.ticket) }}>Try again</button>{% end %}
                          <button type="button" onClick={{ const (Discard a.ticket) }}>Discard</button>
                        </span>
                      {% end %}
                      {% for what in maybeToList (unconfirmedOf a.state) %}
                        <span class="budget-pending-state" role="alert">{{ unconfirmedWords a.change }} {{ what }}</span>
                        {% for (l, name) in writtenPagesOf a %}<span class="budget-pending-page">{{ pageLink l name }}</span>{% end %}
                        {% if null (writtenPagesOf a) %}<span class="budget-pending-page">{{ noPageWords a.change }}</span>{% end %}
                        <span class="budget-pending-actions">
                          {% if a.change == M.Append %}<button type="button" class="retry" onClick={{ const (AddAgain a.ticket) }}>Add again</button>{% end %}
                          <button type="button" onClick={{ const (Discard a.ticket) }}>Discard</button>
                        </span>
                      {% end %}
                      {% if isNothing (refusalOf a.state) && isNothing (unconfirmedOf a.state) %}
                        <span class="budget-pending-state" role="status">{{ underWayWords a.change }}</span>
                      {% end %}
                    </li>
                  {% end %}
                </ul>
                {% end %}
              </div>
            |]
          ]
        -- The pages a write may have written, each with its link's text:
        -- for an add, every page the sheet lists for its month (two pages
        -- of one month are expected, when two readers made the month's
        -- first page at once, and the write may be on either); for a
        -- correction or a delete, its row's page.
        writtenPagesOf a = case filter (\l -> l.month == M.monthOfWrite a && onPage a.change l) (M.months model) of
          [l] -> [(l, monthName l.month)]
          ls -> [(l, monthName l.month <> ", page " <> show i) | (i, l) <- zip [1 :: Int ..] ls]
        onPage change l = case change of
          M.Append -> True
          M.Replace r -> r.page == l.page
          M.Remove r -> r.page == l.page
        -- What a write is of: the expense's fields, and its note. An
        -- added expense's note is shown as the reader typed it. The note of
        -- a correction or a delete is a row's (or typed in its place) and
        -- is shown as the row shows it ('noteShown'), so a spoiler stays
        -- hidden.
        pendingWhat a =
          let e = a.expense
              written = T.intercalate " · " (filter (not . T.null) [dayText e.day, e.category, amountText settings e.amount, if settings.settlement then payerText e.payer else ""])
              noteShownHere = case a.change of
                M.Append -> [HH.text e.note | not (T.null e.note)]
                _ -> if null (noteShown e.noteInlines) then [] else noteOf e
           in HH.span [HP.class_ "budget-pending-what"] (HH.text written : (if null noteShownHere then [] else HH.text " · " : noteShownHere))

        -- The view's switch, and the order of the list.
        controls =
          [hh|
            <div class="budget-controls">
              <div class="budget-switch budget-views" role="group" aria-label="Period">
                {% for (v, name) in [(WeekView, "Week"), (MonthView, "Month"), (YearView, "Year")] %}
                  <button type="button" {{ [attr "aria-pressed" (pressed (v == model.view))] }} onClick={{ const (ChoseView v) }}>{{ name :: Text }}</button>
                {% end %}
              </div>
              <div class="budget-switch budget-order" role="group" aria-label="Order">
                {% for (s, name) in [(ByDate, "By date"), (ByCategory, "By category")] %}
                  <button type="button" {{ [attr "aria-pressed" (pressed (s == model.sortBy))] }} onClick={{ const (ChoseSort s) }}>{{ name :: Text }}</button>
                {% end %}
              </div>
            </div>
          |]

        -- Before today is known (the page the server renders, and the
        -- program's first render), a place for the expenses.
        body = case M.shown model of
          Nothing -> [hh|<p class="budget-reading" role="status">Reading…</p>|]
          -- The period's parts are keyed: a part that comes or goes (a
          -- failure, the notice, a month with two pages) moves no other
          -- part's elements, so a form open in the list keeps what was
          -- typed in it.
          Just s ->
            HH.keyed
              @I.HTMLdiv
              (HH.ElemName "div")
              [HP.class_ "budget-period-shown"]
              ( [("period", [hh|<h3 class="budget-period">{{ periodName s.period }}</h3>|])]
                  <> [("failures", x) | x <- failures s]
                  <> [("notice", x) | x <- noticeShown]
                  <> [ ("doubled-" <> monthTitle m, [hh|<p class="budget-doubled">{{ monthName m }} has {{ countText (length ls) }} pages: {{ intersperse (HH.text ", ") [pageLink l ("page " <> show i) | (i, l) <- zip [1 :: Int ..] ls] }}.</p>|])
                     | (m, ls) <- s.doubled
                     ]
                  <> [("expenses", expenses s)]
                  <> [("not-counted", x) | x <- notCounted s]
                  <> [("summary", summaryOf s)]
              )

        failures s = case s.failed of
          [] -> []
          fs ->
            [ [hh|
                <div class="error budget-failed" role="alert">
                  {% for (l, why) in fs %}
                    <p>{{ pageLink l (monthName l.month) }} could not be read. The sums do not include it. <small class="budget-why">{{ why }}</small></p>
                  {% end %}
                  <button type="button" class="retry" onClick={{ const TryAgain }}>Try again</button>
                </div>
              |]
            ]

        -- The readable rows of the period, in the order chosen. The row
        -- open to correct or delete is among them while its page's read
        -- is held. While its page is read again (after a write of that
        -- page, or a new version listed), the row is drawn from what the
        -- machine kept of it ('M.Open''s @was@), so that its form, and
        -- what the reader typed in it, stays.
        expenses s =
          let shownRows = [(l, r) | (l, r) <- s.rows, isRight r.reading]
              kept = case model.open of
                Just o
                  | not (any (\(l, r) -> l.page == o.row.page && rowKey r == o.row.key) shownRows)
                  , Just l <- find (\x -> x.page == o.row.page) (M.months model) ->
                      [(l, Row {line = 0, source = o.row.key.source, occurrence = o.row.key.occurrence, copies = o.row.key.copies, reading = Right o.was})]
                _ -> []
              readable = [(l, r, e) | (l, r) <- sortedBy settings model.sortBy (\(_, r) -> r.reading) (shownRows <> kept), Right e <- [r.reading]]
              stillReading = any (\(_, st') -> st' == M.Reading) s.pages
              mayChange = st.input.mayEdit
           in case readable of
                []
                  | stillReading -> [hh|<p class="budget-reading" role="status">Reading…</p>|]
                  | otherwise -> [hh|<p class="budget-none">No expenses in this {{ viewNoun s.period.view }}.</p>|]
                _ ->
                  [hh|
                    <div class="budget-table-wrap">
                      <table class="budget-expenses">
                        <thead>
                          <tr>
                            <th scope="col">Day</th>
                            <th scope="col">Category</th>
                            <th scope="col" class="budget-amount">Amount</th>
                            {% if settings.settlement %}<th scope="col">Paid by</th>{% end %}
                            <th scope="col">Note</th>
                            {% if mayChange %}<th scope="col" class="budget-row-actions"><span class="visually-hidden">Actions</span></th>{% end %}
                          </tr>
                        </thead>
                        {{ HH.keyed @I.HTMLtbody (HH.ElemName "tbody") [] [(rowKeyText l r, expenseRow mayChange l r e) | (l, r, e) <- readable] }}
                      </table>
                    </div>
                  |]

        -- A row of the list: its cells, and for a reader who may edit,
        -- "Edit" and "Delete", offered while the machine offers them on its
        -- page (rule 2). The row open to correct is the form in its
        -- place; the row open to delete keeps its cells, with the question
        -- in place of its buttons.
        expenseRow mayChange l r e = case model.open of
          Just o
            | mayChange
            , o.row.page == l.page && o.row.key == rowKey r ->
                case o.asking of
                  M.Editing -> editRow o
                  M.Deleting -> cellsOf e [deleteQuestion o]
          _ -> cellsOf e [rowButtons l r | mayChange]
        cellsOf e actions =
          [hh|
            <tr class="budget-expense">
              <td class="budget-day"><time {{ [attr "datetime" (toS (iso8601Show e.day))] }}>{{ dayText e.day }}</time></td>
              <td class="budget-category">{{ categoryCell e.category }}</td>
              <td class="budget-amount">{{ amountText settings e.amount }}</td>
              {% if settings.settlement %}<td class="budget-payer">{{ payerText e.payer }}</td>{% end %}
              <td class="budget-note">{{ noteOf e }}</td>
              {% for a in actions %}<td class="budget-row-actions">{{ a }}</td>{% end %}
            </tr>
          |]
        rowButtons l r
          | M.editable model l.page =
              [hh|
                <span class="budget-row-buttons">
                  <button type="button" class="budget-edit-button" onClick={{ const (OpenEdit l.page (rowKey r)) }}>Edit</button>
                  <button type="button" class="budget-delete-button" onClick={{ const (AskDelete l.page (rowKey r)) }}>Delete</button>
                </span>
              |]
          | otherwise = [hh|<span class="budget-row-buttons"></span>|]
        deleteQuestion o =
          [hh|
            <span class="budget-delete-ask" role="group" aria-label="Delete this expense?">
              <span>Delete this expense?</span>
              <button type="button" class="danger" onClick={{ const (ConfirmDelete o.number) }}>Delete</button>
              <button type="button" onClick={{ const (CloseRow o.number) }}>Cancel</button>
            </span>
          |]
        -- The form to correct the open row, across the row's columns: the
        -- add form's fields, with the row's values as their defaults. The
        -- fields are keyed by the row's key and the form's number, so a
        -- form opened again is new elements with the defaults. "Paid by"
        -- is shown to an administrator of the sheet with settlement on;
        -- otherwise the payer stays as it was.
        editRow o =
          [hh|
            <tr class="budget-edit">
              <td {{ [attr "colspan" (show (columnCount + 1))] }}>
                <form class="budget-edit-form" aria-label="Correct this expense" ref={{ st.editRef }} {{ HE.preventingDefault (HE.onSubmit (const (SaveRow o.number))) }}>
                  {{ editFields o }}
                  <span class="budget-edit-actions">
                    <button type="submit" class="primary">Save</button>
                    <button type="button" onClick={{ const (CloseRow o.number) }}>Cancel</button>
                  </span>
                </form>
              </td>
            </tr>
          |]
        columnCount = if settings.settlement then 5 else 4 :: Int
        editFields o =
          let editKey name = name <> "-" <> show o.number <> "-" <> show o.row.key.occurrence <> "-" <> o.row.key.source
              editProblemOf f = case st.editProblem of
                Just (n, (g, why)) | n == o.number && g == f -> Just why
                _ -> Nothing
              editIds = "budget-edit-" <> show o.number
              editInvalid f = [attr "aria-invalid" "true" | isJust (editProblemOf f)] <> [attr "aria-describedby" (editIds <> fieldName f) | isJust (editProblemOf f)]
              -- What the fields show as the form opens.
              opened = openedWith settings o.was
              -- The row's category as written, chosen; the sheet's
              -- categories besides. A category the sheet does not name (a
              -- former name, another name) is an option of its own, so
              -- that a correction of another field leaves it as written.
              written = opened.chosenCategory
              options = [written | written `notElem` map (\c -> c.name) settings.categories] <> map (\c -> c.name) settings.categories
              between = (periodFirstDay o.row.month, periodLastDay o.row.month)
           in HH.keyed
                @I.HTMLdiv
                (HH.ElemName "div")
                [HP.class_ "budget-add-fields"]
                ( [
                    ( editKey "day"
                    , [hh|
                        <label class="field budget-add-day">
                          <span>Day</span>
                          <input type="date" name="day" {{ [attr "value" opened.typedDay, attr "min" (isoText (fst between)), attr "max" (isoText (snd between))] }} {{ editInvalid DayField }} onValueInput={{ const (EditedRow o.number) }}>
                          {% for why in maybeToList (editProblemOf DayField) %}<span class="budget-add-problem" id={{ editIds <> fieldName DayField }}>{{ why }}</span>{% end %}
                        </label>
                      |]
                    )
                  ,
                    ( editKey "category"
                    , [hh|
                        <label class="field budget-add-category">
                          <span>Category</span>
                          {{ HH.keyed @I.HTMLselect (HH.ElemName "select") [attr "name" "category", HE.onValueChange (const (EditedRow o.number))] [(c, categoryOption (c == written) (Category c [])) | c <- options] }}
                        </label>
                      |]
                    )
                  ,
                    ( editKey "amount"
                    , [hh|
                        <label class="field budget-add-amount">
                          <span>Amount{{ maybe "" ((" in " <>) . currencyCode) settings.currency :: Text }}</span>
                          <input type="text" name="amount" inputmode="decimal" autocomplete="off" {{ [attr "value" opened.typedAmount] }} {{ editInvalid AmountField }} onValueInput={{ const (EditedRow o.number) }}>
                          {% for why in maybeToList (editProblemOf AmountField) %}<span class="budget-add-problem" id={{ editIds <> fieldName AmountField }}>{{ why }}</span>{% end %}
                        </label>
                      |]
                    )
                  ]
                    <> [ ( editKey "paid-by"
                         , [hh|
                             <label class="field budget-add-payer">
                               <span>Paid by</span>
                               <input type="text" name="paid-by" autocomplete="off" {{ [attr "value" (fromMaybe "" opened.typedPayer)] }} onValueInput={{ const (EditedRow o.number) }}>
                             </label>
                           |]
                         )
                       | settings.settlement && administers st.input
                       ]
                    <> [
                         ( editKey "note"
                         , [hh|
                             <label class="field budget-add-note">
                               <span>Note</span>
                               <input type="text" name="note" autocomplete="off" {{ [attr "value" opened.typedNote] }} onValueInput={{ const (EditedRow o.number) }}>
                             </label>
                           |]
                         )
                       ]
                )
        -- Why the open row was closed by the machine.
        noticeShown = case model.notice of
          Just why -> [[hh|<p class="budget-notice" role="status">{{ why }}</p>|]]
          Nothing -> []

        categoryCell written = case categoryOf settings written of
          Just c -> [HH.text c.name]
          Nothing -> [HH.text (T.strip written <> " "), [hh|<small class="budget-foreign">not a category of this sheet</small>|]]

        -- The rows that could not be read, the lines outside a table
        -- that look like rows, and the pages read that hold no table of
        -- expenses: each with its line's number, why, and a link to its
        -- page. Never the line as written: it may hold what the month's
        -- page hides (a spoiler in a note, a line inside a block
        -- spoiler), and the page, behind the link, shows it as written.
        notCounted s =
          let unreadable = [(l, r, why) | (l, r) <- s.rows, Left why <- [r.reading]]
           in if null unreadable && null s.outside && null s.noTable
                then []
                else
                  [ [hh|
                      <div class="budget-not-counted">
                        <h4>Not counted</h4>
                        <ul>
                          {% for (l, r, why) in unreadable %}
                            <li class="budget-unreadable"><span>Line {{ show r.line :: Text }}: {{ rowProblemText l.month why }}</span> {{ pageLink l (monthName l.month) }}</li>
                          {% end %}
                          {% for (l, (n, _)) in s.outside %}
                            <li class="budget-outside"><span>Line {{ show n :: Text }} looks like an expense and is not in the table, so it is not counted.</span> {{ pageLink l (monthName l.month) }}</li>
                          {% end %}
                          {% for l in s.noTable %}
                            <li class="budget-no-table"><span>{{ monthName l.month }}'s page has no table of expenses: a table whose header names Day, Category and Amount.</span> {{ pageLink l (monthName l.month) }}</li>
                          {% end %}
                        </ul>
                      </div>
                    |]
                  ]

        summaryOf s =
          [hh|
            <section class="budget-summary" aria-label="Summary">
              <div class="budget-summary-head">
                <h4>Summary</h4>
                <div class="budget-switch budget-sums-by" role="group" aria-label="Summary">
                  {% for (k, name) in [(M.PerCategory, "Per category"), (M.PerStretch, stretchNoun s.period.view)] %}
                    <button type="button" {{ [attr "aria-pressed" (pressed (k == model.summary))] }} onClick={{ const (ChoseSummary k) }}>{{ name :: Text }}</button>
                  {% end %}
                </div>
              </div>
              {{ sumsTable s }}
            </section>
          |]

        sumsTable s = case s.sums of
          Nothing -> [hh|<p class="budget-reading" role="status">Reading…</p>|]
          Just sums' ->
            [hh|
              <table class="budget-sums">
                <tbody>
                  {% if model.summary == M.PerCategory %}
                    {% for c in sums'.byCategory %}
                      <tr><th scope="row">{{ c.name }}{% if not c.ofSheet %} <small class="budget-foreign">not a category of this sheet</small>{% end %}</th><td class="budget-amount">{{ amountText settings c.amount }}</td></tr>
                    {% end %}
                  {% else %}
                    {% for (stretch, amount) in sums'.byStretch %}
                      <tr><th scope="row">{{ stretchName s.period.view stretch }}</th><td class="budget-amount">{{ amountText settings amount }}</td></tr>
                    {% end %}
                  {% end %}
                </tbody>
                <tfoot>
                  <tr class="budget-total"><th scope="row">Total</th><td class="budget-amount">{{ amountText settings sums'.total }}</td></tr>
                </tfoot>
              </table>
            |]

        -- Every month's page under the sheet, newest first, each a link.
        monthsList =
          let ls = sortOn (Down . (\l -> l.month)) (M.months model)
           in [hh|
                <details class="budget-months">
                  <summary>All months ({{ show (length ls) :: Text }})</summary>
                  <ul class="budget-month-list">
                    {% for l in ls %}
                      <li class="budget-month">{{ pageLink l (monthName l.month) }}</li>
                    {% end %}
                  </ul>
                </details>
              |]

        settingsShown =
          [hh|
            <div class="budget-settings">
              <h4>Settings</h4>
              <dl>
                <dt>Currency</dt>
                <dd>{{ maybe "None named" currencyCode settings.currency }}</dd>
                <dt>Settlement</dt>
                <dd>{{ if settings.settlement then "On: the sheet shows who paid each expense" else "Off" :: Text }}</dd>
                <dt>Categories</dt>
                <dd>{{ T.intercalate ", " (map categoryName settings.categories) }}</dd>
              </dl>
              {% if st.input.mayEdit %}
                <p class="budget-settings-how">To change them, edit this page: they are its list marked {.budget}.</p>
              {% end %}
            </div>
          |]

        pageLink l name = case linkOf l of
          Just target -> [hh|<a {{ linkProps target (Followed target) }}>{{ name :: Text }}</a>|]
          Nothing -> HH.text name

    handleAction :: Action m -> H.HalogenM (State m) (Action m) Empty KindOutput m ()
    handleAction = \case
      -- Today, read once as the surface starts: the period is known, and
      -- its months are read; the form's day is today. That is the day
      -- field's attribute: a reader who typed a day before keeps it.
      Initialize ->
        today
          >>= traverse_
            ( \day -> do
                modify (\st -> st {form = if isNothing st.form.defaultDay then st.form {defaultDay = Just day} else st.form})
                happen (M.Clock day)
            )
      -- The page view gives its input at each of its renders: taken only
      -- when its data changed. The machine is told every change: of the
      -- months, the reader, the sheet or its settings, with today in the
      -- same event.
      Receive input -> do
        st <- get
        unless (input == st.input) $ do
          day <- today
          -- Another reader, or another sheet: the form starts again, for
          -- them, as the machine forgets the expenses being added.
          let another = input.reader /= st.input.reader || input.page.id /= st.input.page.id
          put st {input, form = if another then newForm (st.form.number + 1) day else st.form}
          happen (M.Inputs (machineInput (kindData input)) day)
      ChoseView v -> today >>= happen . M.Viewed v
      ChoseSort s -> happen (M.Sorted s)
      ChoseSummary k -> happen (M.Summed k)
      TryAgain -> happen M.Retry
      Followed l click -> followLink l click
      -- A keystroke in the form clears the problem it shows. With no
      -- problem shown, the state is given back as it was: the library
      -- renders only a state that is not the same value in memory, so
      -- typing does not draw the sheet again for each character. 'state',
      -- not 'modify': the pair it answers is taken apart by the library,
      -- so the state it holds is the one given, where 'modify' would give
      -- a new, unevaluated value, which never counts as the same.
      Edited k -> state (\st -> if k == st.form.number && isJust st.form.problem then ((), st {form = st.form {problem = Nothing}}) else ((), st))
      -- The form read, its fields from their elements, in place: what is
      -- wrong is said beside its field, and nothing is sent; or the
      -- expense is asked of the machine, and a new form made in the same
      -- step, with today read again, and the focus put in its amount.
      Submit -> do
        st <- get
        let settings = (Machine.current st.machine).input.settings
        typed <- H.getRef st.formRef >>= traverse (H.sync . liftIO . fieldsIn)
        for_ typed $ \t -> case formExpense settings (readerPayer st.input settings) t of
          Left problem -> modify (\s -> s {form = s.form {problem = Just problem}})
          Right expense -> do
            day <- today
            modify (\s -> s {form = newForm (s.form.number + 1) day})
            H.getRef st.formRef >>= traverse_ (H.sync . liftIO . focusAmount)
            happen (M.Submitted expense)
      AddAgain t -> happen (M.AddAgain t)
      Discard t -> happen (M.Discarded t)
      -- The row is taken from the read the machine holds in the step that
      -- takes the click; a click on a row no longer there, or on a page
      -- whose rows are not offered, changes nothing.
      OpenEdit page key -> modify (\st -> st {editProblem = Nothing}) *> happen (M.EditOpened page key)
      AskDelete page key -> happen (M.DeleteAsked page key)
      CloseRow n -> happen (M.Closed n)
      ConfirmDelete n -> happen (M.Confirmed n)
      -- Typing in the open row's form, as in the add form ('Edited'):
      -- the state changes, and the sheet is drawn again, only when a
      -- problem shown is cleared.
      EditedRow n -> state (\st -> if fmap fst st.editProblem == Just n then ((), st {editProblem = Nothing}) else ((), st))
      -- The open row's form read, its fields from their elements, in
      -- place: what is wrong is said beside its field, and nothing is sent;
      -- or the correction is asked of the machine, which closes the row.
      SaveRow n -> do
        st <- get
        let model = Machine.current st.machine
        for_ model.open $ \o -> when (o.number == n && o.asking == M.Editing) $ do
          typed <- H.getRef st.editRef >>= traverse (H.sync . liftIO . fieldsIn)
          for_ typed $ \t -> case correctedExpense model.input.settings o t of
            Left problem -> modify (\s -> s {editProblem = Just (n, problem)})
            Right expense -> do
              modify (\s -> s {editProblem = Nothing})
              happen (M.Saved n expense)

    happen :: M.Event (Child m) -> H.HalogenM (State m) (Action m) Empty KindOutput m ()
    happen = Machine.happen machineSpec

    -- Today's date, read from the reader's clock in place, where there is
    -- one ('Nothing' where there is none). It goes with a change of the
    -- input or the view in one event, so that the step that takes the
    -- change takes the day as it is then, and asks its reads under both.
    today :: H.HalogenM (State m) (Action m) Empty KindOutput m (Maybe Day)
    today = gets (\st -> st.input.clock) >>= traverse (\clock -> localDay <$> H.sync (liftIO clock.readNow))

    -- The machine's step runs in one change of the state, and its effects
    -- are carried out in their order, none waiting: a read is an ask, whose
    -- work, forked ('Machine.run', in 'H.async'), reads the month's page
    -- found in the input of this step (or as a write made it) and parses
    -- it, and whose answer is stepped when it comes; a write is an ask too,
    -- of the input's write of this step; a state of the writes, and the ask
    -- to list the pages again, are told the page view in place.
    machineSpec :: Machine.Spec () (State m) (Action m) Empty KindOutput m (M.Event (Child m)) M.Effect (M.Model (Child m))
    machineSpec = Machine.Spec {Machine.step = M.step, Machine.carry = carry, Machine.get = \st -> st.machine, Machine.set = \machine st -> st {machine}}

    carry :: M.Effect -> Machine.Carry () (State m) (Action m) Empty KindOutput m (M.Event (Child m))
    carry = \case
      M.ReadMonth ticket page month settings ->
        Machine.AskWith
          (gets (`childOf` page))
          (Machine.run . readMonthOf settings month)
          ( \case
              Right answer -> M.Answered ticket answer
              Left _ -> M.Answered ticket (M.NotRead (monthName month <> "'s page could not be read."))
          )
      M.WriteExpense ticket expense -> pageWrite ticket "The expense's write stopped before its answer. Look at the month's page before adding it again." (expenseWrite expense)
      M.WriteChange ticket row expense -> pageWrite ticket "The expense's write stopped before its answer. Look at the month's page: it may have been changed." (changeWrite row (Just expense))
      M.WriteDelete ticket row -> pageWrite ticket "The expense's write stopped before its answer. Look at the month's page: it may have been deleted." (changeWrite row Nothing)
      M.TellWrites now -> Machine.Now (Sync.raise (Writes (writesState now)))
      M.TellDropped -> Machine.Now (Sync.raise WritesDropped)
      M.ListAgain -> Machine.Now (Sync.raise ListAgain)
      where
        -- A write of the host's, asked with the input's write of this
        -- step, and its answer as the machine takes it. A write that
        -- stopped with an exception may have been sent, so the page may
        -- hold it: unconfirmed, with these words.
        pageWrite ticket stopped pw =
          Machine.AskWith
            (gets (\st -> st.input.write))
            (\write -> Machine.run (write pw))
            ( \case
                Right (Right c) -> M.Wrote ticket (Right (c.page.id, M.Address (linkAddress c.link), M.Version c.page.updatedAt, c))
                Right (Left (Refused why)) -> M.Wrote ticket (Left (M.Refused why))
                Right (Left (Unconfirmed what)) -> M.Wrote ticket (Left (M.Unconfirmed what))
                Left _ -> M.Wrote ticket (Left (M.Unconfirmed stopped))
            )

-- | The page under the sheet with this id, as the input lists it, else as
-- a write made it while the input does not list it ('M.made'): what it is
-- read through, at the address the machine asked the read for
-- ('M.months': the input's where it lists the page), and its link.
childOf :: State m -> PageId -> Maybe (Child m)
childOf st page = find (\c -> c.page.id == page) st.input.under <|> ((\w -> w.child) <$> Map.lookup page (Machine.current st.machine).made)

-- | The write of an expense: to the first page under the sheet titled with
-- its month, or a page made so. The settings are read from the sheet's
-- text the host gives when the write runs, so that a change of them since
-- the click counts; the expense is appended to the month's text the host
-- gives ('appendExpense'), and why it cannot be is said in the reader's
-- words ('writeErrorText'). An expense whose payer those settings would
-- drop is refused ('payerKept').
expenseWrite :: Expense -> PageWrite
expenseWrite expense =
  PageWrite
    { title = monthTitle month
    , target = FirstTitled
    , change = \sheetText monthText -> do
        let settings = readSettings sheetText
        payerKept settings expense
        first (writeErrorText month) (appendExpense settings month expense monthText)
    }
  where
    month = dayPeriod expense.day

-- | The write of a correction ('Just' the row's new values) or of a delete
-- ('Nothing'): to exactly the row's page, and no other. The settings are
-- read from the sheet's text the host gives when the write runs, as for
-- an add. The write is bound to the read the row was taken from: unless
-- the page's version the host reads is that read's version
-- ('ExactlyAt'), its text that read's text, and the settings those it was
-- read under ('M.rowChange'), it is refused with "This expense's page
-- changed since you saw it." ('M.pageChanged'). A page the host
-- finds no more, or finds under another title (renamed to another month,
-- whose days a row's day number would then name), is refused by the host.
changeWrite :: M.RowRef -> Maybe Expense -> PageWrite
changeWrite row new =
  PageWrite
    { title = monthTitle row.month
    , target = let M.Version seen = row.version in ExactlyAt row.page seen M.pageChanged
    , change = \sheetText monthText -> M.rowChange row new (readSettings sheetText) monthText
    }

-- | The key of a row of the list, among the rows of every page: its page,
-- its count of equal rows before it and its line.
rowKeyText :: M.Listed -> Row -> Text
rowKeyText l r = l.page.text <> "/" <> show r.occurrence <> "/" <> r.source

-- | What the list of writes says of a write refused, before why.
refusedWords :: M.Change -> Text
refusedWords = \case
  M.Append -> "Not added:"
  M.Replace _ -> "Not changed:"
  M.Remove _ -> "Not deleted:"

-- | What the list of writes says of a write whose answer did not arrive,
-- before what happened.
unconfirmedWords :: M.Change -> Text
unconfirmedWords = \case
  M.Append -> "It may have been added:"
  M.Replace _ -> "It may have been changed:"
  M.Remove _ -> "It may have been deleted:"

-- | What the list of writes says of a write under way.
underWayWords :: M.Change -> Text
underWayWords = \case
  M.Append -> "Adding…"
  M.Replace _ -> "Changing…"
  M.Remove _ -> "Deleting…"

-- | What the list of writes says of a write whose answer did not arrive,
-- when the sheet lists no page it may have written.
noPageWords :: M.Change -> Text
noPageWords = \case
  M.Append -> "The sheet lists no page for this month."
  _ -> "The sheet no longer lists this expense's page."

-- | What the fields of the form to correct a row show as it opens, under
-- the sheet's settings: the row's day, its category as read, its amount
-- written as the wiki writes amounts, its payer as the list shows it, and
-- its note's source.
openedWith :: Settings -> Expense -> Typed
openedWith settings was =
  Typed
    { typedDay = isoText was.day
    , chosenCategory = T.strip was.category
    , typedAmount = writeAmount (minorDigits settings.currency) was.amount
    , typedNote = was.note
    , typedPayer = Just (payerText was.payer)
    }

-- | The expense the open row's form says, under the sheet's settings, or
-- the field that is wrong and why. As the add form's ('formExpense'),
-- but who paid stays the row's when the form shows no "Paid by", and the
-- day must be in the row's month: moving an expense to another month is a
-- delete and an add.
--
-- A field whose text is what the form opened with ('openedWith') gives
-- the row's own value, not its text read again. Not every field's text
-- reads back as the value it shows. A payer named by text that looks like
-- a mention (inline code @\@ada@ in the cell, read as the name @\@ada@)
-- is shown as @\@ada@, which the field reads as the user ada. A note with
-- a no-break space at an end is shown so, and the field's text is trimmed
-- of it. With the row's own values, the correction ("Wiki.Plugin.Budget.Format"'s
-- 'replaceRow') keeps the cells of the fields the reader did not change
-- as written. A note left as it was keeps the row's note's inlines too, and
-- a note typed is its text, so that the list of writes shows a note as
-- the row shows it.
correctedExpense :: Settings -> M.Open -> Typed -> Either (Field, Text) Expense
correctedExpense settings o typed = do
  e <- formExpense settings o.was.payer typed
  let opened = openedWith settings o.was
      untouched :: (Eq a) => (Typed -> a) -> Bool
      untouched f = f typed == f opened
      noteKept = untouched (\t -> t.typedNote)
      kept =
        e
          { day = if untouched (\t -> t.typedDay) then o.was.day else e.day
          , category = if untouched (\t -> t.chosenCategory) then o.was.category else e.category
          , amount = if untouched (\t -> t.typedAmount) then o.was.amount else e.amount
          , payer = if untouched (\t -> t.typedPayer) then o.was.payer else e.payer
          , note = if noteKept then o.was.note else e.note
          , noteInlines = if noteKept then o.was.noteInlines else [Str e.note | not (T.null e.note)]
          }
  when (dayPeriod kept.day /= o.row.month) $
    Left (DayField, "Choose a day of " <> monthName o.row.month <> ". To move the expense to another month, delete it and add it again.")
  pure kept

-- | Whether a write of this expense keeps who paid, under the sheet's
-- settings read when the write runs: a refusal in the reader's words
-- otherwise. With settlement off, the writer writes no payer
-- ('Wiki.Plugin.Budget.Format.writtenExpense'). An expense made with a payer while
-- settlement was on (at the click, or before an expense refused is tried
-- again) would then be saved without one, and the form would say it was
-- added. So such an expense is refused, and the reader discards it and
-- adds it again under the settings as they are. Only the add of an
-- expense asks this; a correction of a row writes who paid whatever the
-- settlement, so it never drops a payer and has nothing to refuse.
payerKept :: Settings -> Expense -> Either Text ()
payerKept settings expense
  | not settings.settlement && expense.payer /= Unknown = Left "Settlement was turned off on this sheet, so who paid cannot be saved. Discard this expense and add it again."
  | otherwise = Right ()

-- | The state of the writes as the page view is told it.
writesState :: M.WritesNow -> WritesState
writesState now = WritesState {out = now.sending, waiting = now.waiting, refused = now.notAdded}

-- | Whether the reader administers the sheet: an administrator of its
-- space, or the sheet's author. Such a reader names who paid an expense.
administers :: KindInput m -> Bool
administers input = input.mayAdminister || (isJust input.user && ((\a -> a.id) <$> input.page.createdBy) == input.user)

-- | A new form, with this number: the day given as its default, nothing
-- wrong. Its list shows the sheet's first category.
newForm :: Int -> Maybe Day -> Form
newForm number defaultDay = Form {number, defaultDay, problem = Nothing}

-- | The default of the field "Paid by": the reader's own login, as
-- 'paidByDefault' writes it, or nothing without one.
loginField :: KindInput m -> Text
loginField input = maybe "" (\l -> paidByDefault l.text) input.login

-- | The text of the field "Paid by" that names the user with this login,
-- as its default. It is @\@login@ when a mention can name the login whole
-- ('mentionsWhole'). A valid login such as @ada.@ cannot be: @\@ada.@
-- would be read as a person named so, whose cell holds a partial mention,
-- and the writer would refuse the expense until the reader changed the
-- field. Then the default is the bare login, which the field reads as a
-- person named by it ('payerOfField'), as the writer writes such a login
-- ('Wiki.Plugin.Budget.Format.writtenExpense'). A login that starts with @\@@
-- (@\@ada@) keeps @\@login@: bare, the field would read it as the mention
-- of another user (@ada@).
paidByDefault :: Text -> Text
paidByDefault login
  | mentionsWhole login = "@" <> login
  | payerOfField login == Named login = login
  | otherwise = "@" <> login

-- | What the form's fields hold now, read from their elements in the form:
-- what the reader sees, typed, chosen or the default. A field the form
-- does not show ("Paid by" for a reader who pays themselves) is 'Nothing'.
fieldsIn :: Element -> IO Typed
fieldsIn form = do
  typedDay <- fromMaybe "" <$> field "day"
  typedAmount <- fromMaybe "" <$> field "amount"
  typedNote <- fromMaybe "" <$> field "note"
  typedPayer <- field "paid-by"
  chosenCategory <- category
  pure Typed {typedDay, chosenCategory, typedAmount, typedNote, typedPayer}
  where
    field name =
      form.querySelector ("input[name=" <> name <> "]")
        >>= traverse (\i -> i.value)
        . (>>= HTMLInputElement.fromElement)
    -- The list's value. A browser always gives the value of an option, the
    -- default one if the reader chose none. The in-memory DOM of the tests
    -- gives a list's value only once one is set, so an empty one is read
    -- as the option marked as the default, which is what a browser shows.
    category =
      form.querySelector "select[name=category]" >>= \case
        Nothing -> pure ""
        Just categories ->
          (coerce categories :: CategoryList).value >>= \case
            "" -> form.querySelector "select[name=category] option[selected]" >>= maybe (pure Nothing) (`Element.getAttribute` "value") <&> fromMaybe ""
            chosen -> pure chosen

-- | Give the focus to the amount of the form, as made anew by a submit:
-- the field that took the focus went with the form before.
focusAmount :: Element -> IO ()
focusAmount form = form.querySelector "input[name=amount]" >>= traverse_ HTMLElement.focus . (>>= HTMLElement.fromElement)

-- | Who paid an expense the add form adds when it shows no "Paid by": the
-- reader, with settlement on; nobody while it is off.
readerPayer :: KindInput m -> Settings -> Payer
readerPayer input settings
  | settings.settlement = maybe Unknown (\l -> Login l.text) input.login
  | otherwise = Unknown

-- | The expense a form says, under the sheet's settings, or the field
-- that is wrong and why. The amount is read under the sheet's currency
-- ('readAmount'). Who paid is what "Paid by" holds, where the form shows
-- it (to an administrator of the sheet, with settlement on;
-- 'payerOfField'); otherwise the payer given.
formExpense :: Settings -> Payer -> Typed -> Either (Field, Text) Expense
formExpense settings otherwise' form = do
  day <- maybeToRight (DayField, "Choose the day of the expense.") (iso8601ParseM (toS (T.strip form.typedDay)))
  amount <- case T.strip form.typedAmount of
    "" -> Left (AmountField, "Write the amount.")
    written -> maybeToRight (AmountField, "“" <> written <> "” is not an amount. Write it as 12.50 or 12,50.") (readAmount (minorDigits settings.currency) settings.currency written)
  pure
    Expense
      { day
      , category = form.chosenCategory
      , amount
      , payer
      , note = T.strip form.typedNote
      , noteInlines = []
      }
  where
    -- "Paid by" shown: what it holds. Otherwise the payer given.
    payer = maybe otherwise' payerOfField form.typedPayer

-- | Who paid, from the text of the field "Paid by": @\@@ and a login is
-- that user; empty is unknown; any other text is a person named so.
payerOfField :: Text -> Payer
payerOfField typed = case T.stripPrefix "@" t of
  Just l | mentionsWhole l -> Login l
  _ | T.null t -> Unknown
  _ -> Named t
  where
    t = T.strip typed

-- | The suffix of a field's message's id.
fieldName :: Field -> Text
fieldName = \case
  DayField -> "-day-problem"
  AmountField -> "-amount-problem"

-- | A day as the date input writes it: @2026-12-02@.
isoText :: Day -> Text
isoText = toS . iso8601Show

-- | The class of an expense being added: refused, unconfirmed (which is
-- styled as refused), or neither.
pendingClass :: M.AddState -> Text
pendingClass = \case
  M.NotAdded (M.Refused _) -> "budget-pending-expense budget-refused"
  M.NotAdded (M.Unconfirmed _) -> "budget-pending-expense budget-refused budget-unconfirmed"
  _ -> "budget-pending-expense"

-- | Why an expense was not added, if it was refused.
refusalOf :: M.AddState -> Maybe Text
refusalOf = \case
  M.NotAdded (M.Refused why) -> Just why
  _ -> Nothing

-- | What happened to an expense whose write's answer did not arrive, if
-- that is its state.
unconfirmedOf :: M.AddState -> Maybe Text
unconfirmedOf = \case
  M.NotAdded (M.Unconfirmed what) -> Just what
  _ -> Nothing

-- | A month's page, read for a month and parsed under the sheet's
-- settings ('M.monthOfPage': 'M.Renamed' when the page's title names
-- that month no more; a read that failed is 'M.NotRead'), and evaluated before it is given back, so that the
-- parse is done in the read's fork, not in the step that takes the answer
-- or in a render.
readMonthOf :: (MonadIO m) => Settings -> YearMonth -> Maybe (Child m) -> m M.Answer
readMonthOf settings month = \case
  Nothing -> pure (M.NotRead (monthName month <> "'s page is no longer under the sheet."))
  Just c -> c.readText >>= \answer -> liftIO (evaluate (forced (either M.NotRead (\p -> M.monthOfPage settings month p.title p.body (M.Version p.updatedAt)) answer)))
  where
    -- The rows' inlines are not strict: the answer's text, shown, is
    -- evaluated whole.
    forced r = length (show r :: [Char]) `seq` r

-- | A number of pages in words: "two", "three", then figures.
countText :: Int -> Text
countText = \case
  2 -> "two"
  3 -> "three"
  n -> show n

-- | "true" or "false", as ARIA writes a pressed button.
pressed :: Bool -> Text
pressed b = if b then "true" else "false"

-- | A category as the settings list it: its name, then its former names.
categoryName :: Category -> Text
categoryName c = T.unwords (c.name : ["(was " <> w <> ")" | w <- c.was])

-- | An amount as the wiki writes it, followed by the sheet's currency
-- code when it names one: @42.50 PLN@.
amountText :: Settings -> Integer -> Text
amountText settings n = writeAmount (minorDigits settings.currency) n <> maybe "" ((" " <>) . currencyCode) settings.currency

-- | Who paid: nobody said, a user by their login, or a person by name.
payerText :: Payer -> Text
payerText = \case
  Unknown -> ""
  Login l -> "@" <> l
  Named t -> t

-- | An expense's note, drawn as the wiki draws a paragraph's inlines,
-- from what 'noteShown' keeps of it. The renderer's own resolver is
-- enough: the only links left are to an absolute address, and no raw HTML
-- or image is left.
noteOf :: Expense -> [HH.HTML w i]
noteOf e = renderBlocks defaultOptions [Plain (noteShown e.noteInlines)]

-- | A note's inlines as the sheet draws them. 'noteShown' is a
-- whitelist: it keeps text, spaces and line breaks, emphasis, strong,
-- strikeout, an emoji, inline code, math, a mention, and a link whose
-- destination is an absolute address ('absoluteAddress'), each with this
-- rule applied to the inlines inside. Any other link, a wiki link
-- (@[[…]]@) included, is drawn as its text, with the rule applied inside.
-- An image and a presentation's marked step are drawn as the plain text
-- ('plainText') of what the rule keeps of the inlines inside. Every other
-- inline becomes its plain text. That is the case of a footnote
-- reference, a pause, and any kind of inline the wiki's tree gains later:
-- the last case of the function is a wildcard to plain text, so a new
-- kind is shown as text until it is added to the whitelist.
--
-- Why: a note is written on its month's page, and the sheet shows it
-- elsewhere. A link relative to that page, or one that starts with @/@,
-- would lead elsewhere from the sheet: the browser resolves it against
-- the wiki's base address, and a wiki served under a prefix is bypassed.
-- A plugin's surface has no resolver for a page's links. A footnote
-- reference links to a footnote that is not on the sheet. Raw HTML may
-- load an image or a video when the sheet is opened. The note as written
-- is on the month's page, which the sheet links to.
--
-- What the month's page hides stays hidden. A spoiler (@||…||@) is
-- shown as "(hidden)": the styles and the handlers that hide and reveal
-- a spoiler apply only in a page's body, and the sheet is drawn outside
-- it, while 'plainText' of a spoiler is its text. Raw HTML is read with
-- the inlines around it as the renderer reads it ('Html.parseFragments'),
-- so an element the page drops is dropped with what is in it (a
-- @\<template>@, a @\<style>@), an element of the class @spoiler@ is
-- "(hidden)", and any other element is replaced by what is in it: the
-- text between the tags stays, as the month's page shows it, and the
-- tags go.
noteShown :: [Inline] -> [Inline]
noteShown = joinText . shownIn Html.Phrasing
  where
    -- Inlines among which raw HTML is read in this context: in a link's
    -- text, an @a@ element is not one.
    shownIn context xs
      | any isRawHtml xs = concatMap (shownNode context) (Html.parseFragments context (map fragment xs))
      | otherwise = concatMap (shownInline context) xs
    fragment = \case
      RawHtml raw -> Html.Markup raw
      x -> Html.Markdown x
    isRawHtml = \case
      RawHtml _ -> True
      _ -> False
    shownNode context = \case
      Html.TextNode t -> [Str t]
      Html.Content x -> shownInline context x
      Html.Element _ attrs children
        | "spoiler" `elem` classes attrs -> [hidden]
        | otherwise -> concatMap (shownNode context) children
    shownInline context = \case
      Str t -> [Str t]
      SoftBreak -> [SoftBreak]
      LineBreak -> [LineBreak]
      Emph xs -> [Emph (inside context xs)]
      Strong xs -> [Strong (inside context xs)]
      Strikeout xs -> [Strikeout (inside context xs)]
      Hidden _ -> [hidden]
      Emoji keyword emoji -> [Emoji keyword emoji]
      Code attrs code -> [Code attrs code]
      Math kind tex -> [Math kind tex]
      Mention login -> [Mention login]
      Link attrs dest title xs
        | "wikilink" `notElem` classes attrs
        , absoluteAddress dest ->
            [Link attrs dest title (inside Html.PhrasingInLink xs)]
        | otherwise -> shownIn context xs
      Image _ _ _ xs -> textOf (inside context xs)
      Marked _ xs -> textOf (inside context xs)
      -- Everything else, and any kind of inline added later.
      x -> textOf [x]
    inside context = joinText . shownIn context
    hidden = Str "(hidden)"
    textOf xs = [Str t | let t = plainText xs, not (T.null t)]
    -- Adjacent text made one 'Str', as the parser makes it.
    joinText = \case
      Str a : Str b : rest -> joinText (Str (a <> b) : rest)
      x : rest -> x : joinText rest
      [] -> []

-- | Whether a link's destination is an absolute address, which leads to
-- the same place from any page: @http://@, @https://@ or @mailto:@, in
-- any case. @http:page@, without the two slashes, is relative.
absoluteAddress :: Text -> Bool
absoluteAddress dest = any (`T.isPrefixOf` T.toLower (T.strip dest)) ["http://", "https://", "mailto:"]

-- | A day in the list: "Tue 3 Nov".
dayText :: Day -> Text
dayText = toS . formatTime defaultTimeLocale "%a %-d %b"

-- | The period's name, over the list: "30 November to 6 December 2026",
-- "December 2026", "2026".
periodName :: Period -> Text
periodName p = case p.view of
  WeekView
    | yearOf p.firstDay == yearOf p.lastDay -> fmt "%-d %B" p.firstDay <> " to " <> fmt "%-d %B %Y" p.lastDay
    | otherwise -> fmt "%-d %B %Y" p.firstDay <> " to " <> fmt "%-d %B %Y" p.lastDay
  MonthView -> monthName (dayPeriod p.firstDay)
  YearView -> fmt "%Y" p.firstDay
  where
    yearOf d = let (y, _, _) = toGregorian d in y

-- | The view's period in words, for "No expenses in this week."
viewNoun :: View -> Text
viewNoun = \case
  WeekView -> "week"
  MonthView -> "month"
  YearView -> "year"

-- | What the summary's switch calls the stretches of a view.
stretchNoun :: View -> Text
stretchNoun = \case
  WeekView -> "Per day"
  MonthView -> "Per week"
  YearView -> "Per month"

-- | A stretch's name in the summary: a day of a week ("Mon 30 Nov"), a
-- week of a month ("2 to 8 Nov", or "1 Nov" for one day), a month of a
-- year ("January").
stretchName :: View -> Stretch -> Text
stretchName view s = case view of
  WeekView -> dayText s.firstDay
  MonthView
    | s.firstDay == s.lastDay -> fmt "%-d %b" s.firstDay
    | otherwise -> fmt "%-d" s.firstDay <> " to " <> fmt "%-d %b" s.lastDay
  YearView -> fmt "%B" s.firstDay

fmt :: [Char] -> Day -> Text
fmt pattern' = toS . formatTime defaultTimeLocale pattern'
