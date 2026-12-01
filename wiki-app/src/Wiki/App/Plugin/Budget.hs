{-# LANGUAGE QuasiQuotes #-}

-- | Budgets, a built-in plugin ("Wiki.App.Plugin"; WP5.142 of
-- docs/PLAN.md, issue #399): a kind of page, "budget", whose page is a
-- sheet of expenses. The sheet's months are the pages directly under it
-- titled with a month (@2026-11@), each holding a table of expenses
-- ("Wiki.Core.Budget"); its settings (currency, settlement, categories)
-- are a list marked @{.budget}@ in its own text. The page view shows the
-- sheet's own text as a document's, and the sheet's surface after it.
--
-- The surface shows one period at a time, the week, the month or the
-- year of today ('Wiki.Core.Budget.Sums.View'), with the period's
-- expenses listed by date or by category, the lines of its months' pages
-- that could not be read, and a summary per category or per stretch of
-- time (the days of the week, the weeks of the month, the months of the
-- year) with the total ("Wiki.Core.Budget.Sums"). It lists the sheet's
-- months as links, and shows its settings.
--
-- Each month's page is read through the page view's read of it ('Child''s
-- @readText@, decrypted in this browser in an encrypted space) and parsed
-- in the read's work, once the reader's clock has said what today is.
-- Which page is read and when is the machine's
-- ("Wiki.App.Plugin.Budget.Machine"), which the surface runs. The surface's
-- first render draws from its input alone: in the page the server renders
-- there is no clock, so it shows the switch, the months and the settings,
-- and a place for the expenses.
--
-- Amounts are drawn as the wiki writes them ('writeAmount': @-1234.50@),
-- followed by the sheet's currency code when it names one.
--
-- Nothing here writes: an expense is added to its month's page in the
-- editor. With the plugin off, "New page" offers no budget, and a sheet's
-- page is shown as a document.
module Wiki.App.Plugin.Budget
  ( budget
  , budgetId
  , machineInput
  , noteShown
  , surface
  )
where

import Data.Row (Empty)
import Data.Text qualified as T
import Data.Time (Day, LocalTime (..), defaultTimeLocale, formatTime, toGregorian)
import Data.Time.Calendar (DayPeriod (..))
import Data.Time.Format.ISO8601 (iso8601Show)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.Machine qualified as Machine
import Halogen.TH (hh)
import Protolude hiding (State)
import Wiki.App.Plugin (Child (..), ChildData (..), KindData (..), KindInput (..), KindView (..), Link, LinkClick, Manifest (..), OptionsChange, PageText (..), Plugin (..), PluginId, ReaderClock (..), attr, builtin, followLink, kindData, linkAddress, linkProps)
import Wiki.App.Plugin.Budget.Machine qualified as M
import Wiki.Core.Budget (Category (..), Expense (..), Month (..), Payer (..), Row (..), Settings (..), YearMonth, categoryOf, monthName, readSettings, rowProblemText)
import Wiki.Core.Budget.Amount (currencyCode, minorDigits, writeAmount)
import Wiki.Core.Budget.Sums (CategorySum (..), Period (..), SortBy (..), Stretch (..), Sums (..), View (..), monthOfTitle)
import Wiki.Core.Markdown.Ast (Block (..), Inline (..), classes, plainText)
import Wiki.Core.Markdown.Html qualified as Html
import Wiki.Core.Markdown.Render (defaultOptions, renderBlocks)
import Wiki.Core.Page (Page (..), PageSummary (..))
import Wiki.Core.PageKind (budgetKind)

-- | The plugin.
budget :: (Typeable m, MonadIO m) => Plugin m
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
  , machine :: Machine.Machine () M.Event M.Model
  -- ^ The reads of the months' pages, what they gave, and the reader's
  -- choices of view, order and summary.
  }

data Action m
  = Initialize
  | Receive (KindInput m)
  | ChoseView View
  | ChoseSort SortBy
  | ChoseSummary M.Summary
  | TryAgain
  | Followed Link LinkClick

-- | The sheet. The reads of its months' pages are a machine's
-- ("Wiki.App.Plugin.Budget.Machine"): the surface steps it with its input,
-- today's date, the reader's choices and "Try again", and carries out its
-- reads.
surface :: forall m. (Typeable m, MonadIO m) => H.Component (Const Void) (KindInput m) OptionsChange m
surface =
  H.mkComponent
    H.ComponentSpec
      { initialState = \input -> pure State {input, machine = Machine.new (M.initial (machineInput (kindData input)))}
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
          {% if null model.input.months %}
            {{ emptySheet }}
          {% else %}
            {{ controls }}
            {{ body }}
            {{ monthsList }}
          {% end %}
          {{ settingsShown }}
        </section>
      |]
      where
        model = Machine.current st.machine
        settings = model.input.settings
        linkOf l = (\c -> c.link) <$> find (\c -> c.page.id == l.page) st.input.under

        emptySheet
          | st.input.mayEdit = [hh|<p class="budget-empty">No expenses yet. To add some, make a page under this sheet titled with the month, such as 2026-12, holding a table with the columns Day, Category, Amount, Paid by and Note.</p>|]
          | otherwise = [hh|<p class="budget-empty">No expenses yet.</p>|]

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
          Just s ->
            [hh|
              <div class="budget-period-shown">
                <h3 class="budget-period">{{ periodName s.period }}</h3>
                {{ failures s }}
                {% for (m, ls) in s.doubled %}
                  <p class="budget-doubled">{{ monthName m }} has {{ countText (length ls) }} pages: {{ intersperse (HH.text ", ") [pageLink l ("page " <> show i) | (i, l) <- zip [1 :: Int ..] ls] }}.</p>
                {% end %}
                {{ expenses s }}
                {{ notCounted s }}
                {{ summaryOf s }}
              </div>
            |]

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

        expenses s =
          let readable = [(l, r, e) | (l, r) <- s.rows, Right e <- [r.reading]]
              stillReading = any (\(_, st') -> st' == M.Reading) s.pages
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
                          </tr>
                        </thead>
                        <tbody>
                          {% for (_, _, e) in readable %}
                            <tr class="budget-expense">
                              <td class="budget-day"><time {{ [attr "datetime" (toS (iso8601Show e.day))] }}>{{ dayText e.day }}</time></td>
                              <td class="budget-category">{{ categoryCell e.category }}</td>
                              <td class="budget-amount">{{ amountText settings e.amount }}</td>
                              {% if settings.settlement %}<td class="budget-payer">{{ payerText e.payer }}</td>{% end %}
                              <td class="budget-note">{{ noteOf e }}</td>
                            </tr>
                          {% end %}
                        </tbody>
                      </table>
                    </div>
                  |]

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
          let ls = sortOn (Down . (\l -> l.month)) model.input.months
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

    handleAction :: Action m -> H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    handleAction = \case
      -- Today, read once as the surface starts: the period is known, and
      -- its months are read.
      Initialize -> today >>= traverse_ (happen . M.Clock)
      -- The page view gives its input at each of its renders: taken only
      -- when its data changed. The machine is told every change: of the
      -- months, the reader, the sheet or its settings, with today in the
      -- same event.
      Receive input -> do
        st <- get
        unless (input == st.input) $ do
          put st {input}
          today >>= happen . M.Inputs (machineInput (kindData input))
      ChoseView v -> today >>= happen . M.Viewed v
      ChoseSort s -> happen (M.Sorted s)
      ChoseSummary k -> happen (M.Summed k)
      TryAgain -> happen M.Retry
      Followed l click -> followLink l click

    happen :: M.Event -> H.HalogenM (State m) (Action m) Empty OptionsChange m ()
    happen = Machine.happen machineSpec

    -- Today's date, read from the reader's clock in place, where there is
    -- one ('Nothing' where there is none). It goes with a change of the
    -- input or the view in one event, so that the step that takes the
    -- change takes the day as it is then, and asks its reads under both.
    today :: H.HalogenM (State m) (Action m) Empty OptionsChange m (Maybe Day)
    today = gets (\st -> st.input.clock) >>= traverse (\clock -> localDay <$> H.sync (liftIO clock.readNow))

    -- The machine's step runs in one change of the state, and its effects
    -- are carried out in their order, none waiting: a read is an ask, whose
    -- work, forked ('Machine.run', in 'H.async'), reads the month's page
    -- found in the input of this step and parses it, and whose answer is
    -- stepped when it comes.
    machineSpec :: Machine.Spec () (State m) (Action m) Empty OptionsChange m M.Event M.Effect M.Model
    machineSpec = Machine.Spec {Machine.step = M.step, Machine.carry = carry, Machine.get = \st -> st.machine, Machine.set = \machine st -> st {machine}}

    carry :: M.Effect -> Machine.Carry () (State m) (Action m) Empty OptionsChange m M.Event
    carry = \case
      M.ReadMonth ticket page month settings ->
        Machine.AskWith
          (gets (\st -> find (\c -> c.page.id == page) st.input.under))
          (Machine.run . readMonthOf settings month)
          ( \case
              Right answer -> M.Answered ticket answer
              Left _ -> M.Answered ticket (Left (monthName month <> "'s page could not be read."))
          )

-- | A month's page, read for a month and parsed under the sheet's
-- settings ('M.monthOfPage': nothing when the page's title names that
-- month no more), and evaluated before it is given back, so that the
-- parse is done in the read's fork, not in the step that takes the answer
-- or in a render.
readMonthOf :: (MonadIO m) => Settings -> YearMonth -> Maybe (Child m) -> m (Either Text Month)
readMonthOf settings month = \case
  Nothing -> pure (Left (monthName month <> "'s page is no longer under the sheet."))
  Just c -> c.readText >>= \answer -> liftIO (evaluate (forced (answer >>= \p -> M.monthOfPage settings month p.title p.body)))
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
