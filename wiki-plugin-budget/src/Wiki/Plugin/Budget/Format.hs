-- | A budget's written format (WP5.142 of docs/PLAN.md): the settings in
-- a sheet's own text, and the expenses of a month in a table on the
-- month's page.
--
-- A sheet is a page of the kind "budget". Its settings are one list
-- marked @{.budget}@, as a day's list is marked @{.day}@:
--
-- > {.budget}
-- > - Currency: PLN
-- > - Settlement: on
-- > - Categories:
-- >   - home
-- >   - food (was groceries)
--
-- A month's page is an ordinary document under the sheet, titled with the
-- month (@2026-11@), that holds one pipe table:
--
-- > | Day | Category | Amount | Paid by | Note |
-- > |---|---|--:|---|---|
-- > | 2026-11-01 | home | 2100.00 | @ania | Rent for November |
-- > | 2026-11-04 | transport | -5.00 |  | Refund: bus ticket \| wrong zone |
--
-- 'readSettings' and 'readMonth' read them. 'appendExpense' writes one
-- more row, 'replaceRow' writes a row again with other values, and
-- 'deleteRow' takes a row out. A writer splices lines into the text, parses its result again
-- and checks it, as "Wiki.Core.Markdown.Tasks"' 'Wiki.Core.Markdown.Tasks.applyTicks'
-- does: a write that does not check is refused, and nothing is written.
-- Amounts are "Wiki.Plugin.Budget.Amount"'s.
module Wiki.Plugin.Budget.Format
  ( -- * Months
    YearMonth
  , monthName

    -- * Settings
  , Settings (..)
  , Category (..)
  , defaultSettings
  , defaultCategories
  , budgetClass
  , readSettings
  , categoryOf

    -- * A month's page
  , Month (..)
  , TablePlace (..)
  , Column (..)
  , Row (..)
  , RowKey (..)
  , rowKey
  , RowProblem (..)
  , rowProblemText
  , Expense (..)
  , Payer (..)
  , longestMonth
  , readMonth

    -- * Writing
  , WriteError (..)
  , writeErrorText
  , appendExpense
  , replaceRow
  , deleteRow
  , writtenExpense
  , headerLine
  , delimiterLine
  )
where

import Data.Char (isAsciiUpper)
import Data.IntSet qualified as IntSet
import Data.List (elemIndex, zip4)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (Day, defaultTimeLocale, formatTime, fromGregorianValid, toGregorian)
import Data.Time.Calendar (DayPeriod (..))
import Data.Time.Calendar.Month qualified as Time
import Protolude
import Wiki.Core.Markdown.Ast (Block (..), Inline (..), ListItem (..), allInlines, classes, mentionsWhole, parseMarkdown, parseWithSpans, plainText)
import Wiki.Core.Markdown.Day (dayOfTitle)
import Wiki.Plugin.Budget.Amount (Currency, largestAmount, minorDigits, readAmount, readCurrency, writeAmount)

----------------------------------------------------------------------
-- Months

-- | 'YearMonth' is a month of a year: @time@'s 'Time.Month', which
-- @time@'s pattern 'Time.YearMonth' builds and takes apart
-- (@YearMonth 2026 11@). The pattern is not exported again from here:
-- GHC 9.10, the oldest the wiki builds with, has no way to name it in a
-- list of exports that GHC 9.14 does not warn about.
type YearMonth = Time.Month

-- | A month's name in English, with its year: @November 2026@.
monthName :: YearMonth -> Text
monthName m = toS (formatTime defaultTimeLocale "%B %Y" (periodFirstDay m))

----------------------------------------------------------------------
-- Settings

-- | 'Settings' are a sheet's settings, read from its own text
-- ('readSettings').
data Settings = Settings
  { currency :: Maybe Currency
  -- ^ The currency of the sheet's amounts, if it names one. Its code may
  -- follow an amount in a cell.
  , settlement :: Bool
  -- ^ Whether the sheet shows who paid each expense. While it is off, the
  -- writer leaves the "Paid by" cell empty.
  , categories :: [Category]
  -- ^ The categories an expense is offered, in the order written.
  }
  deriving stock (Eq, Show)

-- | 'Category' is one of a sheet's categories: its name, and the names it
-- had before, written @food (was groceries)@. A row whose category is a
-- former name is read as this category, so a renamed category rewrites no
-- row.
data Category = Category
  { name :: Text
  , was :: [Text]
  -- ^ The former names, in the order written.
  }
  deriving stock (Eq, Show)

-- | The settings of a sheet that has no @{.budget}@ list: no currency,
-- settlement off, and 'defaultCategories'.
defaultSettings :: Settings
defaultSettings = Settings {currency = Nothing, settlement = False, categories = defaultCategories}

-- | The categories of a sheet that names none: those of issue #399.
defaultCategories :: [Category]
defaultCategories = [Category n [] | n <- ["home", "transport", "food", "health", "entertainment", "pets", "other"]]

-- | The class that marks a sheet's settings: @{.budget}@ on the line
-- before a list, or @[[!div]]{.budget}@ around it.
budgetClass :: Text
budgetClass = "budget"

-- | A sheet's settings, read from its text: the first list at the top of
-- the page marked @{.budget}@. Each item is a name, a colon and a value,
-- the name compared without case:
--
-- * @Currency: PLN@: three letters ('readCurrency'); anything else names
--   no currency.
-- * @Settlement: on@ or @off@; anything else is off.
-- * @Categories:@, with a list under it, one category an item: a name,
--   then any number of @(was old name)@.
--
-- The first item of each name counts, and an item of another name is
-- ignored. What is missing has its default ('defaultSettings'), and so
-- has a list of categories in which no category could be read. The
-- function is total: a text that is no Markdown has the defaults.
readSettings :: Text -> Settings
readSettings source = case parseMarkdown source of
  Left _ -> defaultSettings
  Right blocks -> maybe defaultSettings fromItems (head (mapMaybe budgetList blocks))
  where
    budgetList = \case
      Div attrs bs | budgetClass `elem` classes attrs -> head [items | List _ items <- bs]
      _ -> Nothing
    fromItems items =
      let entries = Map.fromListWith (\_ earlier -> earlier) (mapMaybe entry items)
          named key = Map.lookup key entries
       in Settings
            { currency = named "currency" >>= readCurrency . fst
            , settlement = maybe False ((== "on") . asciiLower . T.strip . fst) (named "settlement")
            , categories = case maybe [] (categoriesOf . snd) (named "categories") of
                [] -> defaultCategories
                cs -> cs
            }
    -- An item's name, without case, its value and the blocks after its
    -- first paragraph.
    entry (ListItem _ blocks) = case blocks of
      first' : rest
        | Just xs <- textOf first'
        , (key, value) <- T.breakOn ":" (plainText xs)
        , not (T.null value) ->
            Just (asciiLower (T.strip key), (T.drop 1 value, rest))
      _ -> Nothing
    categoriesOf rest = firstOfEach (\c -> T.toCaseFold c.name) [c | List _ items <- take 1 [b | b@(List _ _) <- rest], ListItem _ (first' : _) <- items, Just xs <- [textOf first'], Just c <- [readCategory (plainText xs)]]
    textOf = \case
      Para xs -> Just xs
      Plain xs -> Just xs
      _ -> Nothing

-- | Text with its ASCII letters in lower case, and no other letter
-- changed: the names the format gives (@Currency@, @Paid by@, @on@) are
-- compared so, and no letter of another script is taken for one of them
-- (@ſ@ is no @s@ here, as Unicode's case folding would make it).
asciiLower :: Text -> Text
asciiLower = T.map (\c -> if isAsciiUpper c then toLower c else c)

-- | The first element of each key, in the order given.
firstOfEach :: (Ord k) => (a -> k) -> [a] -> [a]
firstOfEach key = go mempty
  where
    go seen = \case
      x : rest
        | key x `Set.member` seen -> go seen rest
        | otherwise -> x : go (Set.insert (key x) seen) rest
      [] -> []

-- | A category written as an item: its name, then any number of
-- @(was old name)@, each old name not empty. A group's parentheses are
-- matched from its closing one, so a former name may hold parentheses of
-- its own: @Meals (was Food (was reimbursed) expenses)@ is @Meals@, once
-- @Food (was reimbursed) expenses@. A group in parentheses that does not
-- start with @was@ is part of the name (@Car (shared)@). 'Nothing' for an
-- empty name.
--
-- The groups are read from the end, over the text's characters reversed
-- once: each group is walked once, so the work grows in proportion to the
-- item, however many former names it has.
readCategory :: Text -> Maybe Category
readCategory written = go (reverse (T.unpack (T.strip written))) []
  where
    -- The text left, reversed, with the spaces at its end dropped; and
    -- the former names read so far, in the order written.
    go reversed olds = case dropWhile isSpace reversed of
      [] -> Nothing
      rest@(')' : _)
        | Just (inside, before) <- lastGroup rest
        , Just old <- T.stripPrefix "was " (T.pack inside)
        , not (T.null (T.strip old)) ->
            go before (T.strip old : olds)
      rest -> Just (Category (T.pack (reverse rest)) olds)

-- | The group in parentheses that ends a text, from the text reversed:
-- the group's inside, in reading order, and the text before the group,
-- still reversed. The group's @(@ is the one that matches the last @)@,
-- counting the parentheses between them. 'Nothing' when the text does not
-- end with @)@, or its @(@ is missing. Only the group is walked.
lastGroup :: [Char] -> Maybe ([Char], [Char])
lastGroup = \case
  ')' : rest -> matching (1 :: Int) [] rest
  _ -> Nothing
  where
    -- The depth of parentheses, the inside read so far (in reading
    -- order, since the walk goes backwards) and the text left.
    matching depth inside = \case
      '(' : rest
        | depth == 1 -> Just (inside, rest)
        | otherwise -> matching (depth - 1) ('(' : inside) rest
      ')' : rest -> matching (depth + 1) (')' : inside) rest
      c : rest -> matching depth (c : inside) rest
      [] -> Nothing

-- | The sheet's category a row's category names, compared without case:
-- the one whose name it is, or else the first whose former name it is. A
-- category's own name comes first, so a former name never hides a
-- category of the sheet that has that name now. 'Nothing' for a name
-- that is no category of the sheet, which is still read and summed under
-- its own name.
categoryOf :: Settings -> Text -> Maybe Category
categoryOf settings written =
  find (\c -> key == T.toCaseFold c.name) settings.categories
    <|> find (\c -> key `elem` map T.toCaseFold c.was) settings.categories
  where
    key = T.toCaseFold (T.strip written)

----------------------------------------------------------------------
-- A month's page

-- | 'Month' is what a month's page holds, as 'readMonth' reads it.
data Month = Month
  { table :: Maybe TablePlace
  -- ^ The expenses table, if the page has one.
  , rows :: [Row]
  -- ^ The table's rows, in the order of the source.
  , outside :: [(Int, Text)]
  -- ^ The lines that look like rows and are no rows, with their line
  -- numbers from 1: every line of the page that is cut into three cells
  -- or more ('splitCells'; a day, a category and an amount need two
  -- pipes), and is neither a line of a table at the top of the page nor
  -- a line of a fenced block there. So a row cut off from the table by a
  -- blank line, indented into code, written right under a line of text,
  -- or taken into a quotation, a list, a box, a heading or an HTML block
  -- is reported, and the sheet says so: by line, whatever block the
  -- parser made of it. The price: a line of prose with two pipes, a
  -- table inside a box or a list, and a fenced example inside a list item
  -- are reported too. On a month's page that is a notice, never a loss.
  --
  -- Every line after the delimiter row of a second expenses table, or of
  -- any later one, is reported too, whatever its cells: only the first
  -- table is read, and its rows would be lost without a word.
  }
  deriving stock (Eq, Show)

-- | 'TablePlace' is where the expenses table is in its page, and its
-- columns.
data TablePlace = TablePlace
  { firstLine :: Int
  -- ^ The line of the header, from 1.
  , lastLine :: Int
  -- ^ The table's last line: its last row's, or the delimiter row's when
  -- it has no row.
  , columns :: [Column]
  -- ^ What each column of the header is, in the order written.
  }
  deriving stock (Eq, Show)

-- | 'Column' is what a column of the expenses table holds, by its
-- header's name, compared trimmed and without case. A name the table
-- has twice is read in its first column only.
data Column
  = -- | @Day@ or @Date@.
    DayColumn
  | CategoryColumn
  | AmountColumn
  | -- | @Paid by@.
    PaidByColumn
  | NoteColumn
  | -- | Any other column, or one of the above a second time: kept as
    -- written, and ignored.
    OtherColumn
  deriving stock (Eq, Show)

-- | 'Row' is one line of the expenses table after its delimiter row.
data Row = Row
  { line :: Int
  -- ^ Its line in the page, from 1.
  , source :: Text
  -- ^ The line as written, without its line ending.
  , occurrence :: Int
  -- ^ How many lines before it in the table are the same text.
  , copies :: Int
  -- ^ How many lines of the table are the same text, this one included.
  -- The line and the two counts name a row for an edit ('RowKey').
  , reading :: Either RowProblem Expense
  -- ^ The expense, or why the row cannot be read.
  }
  deriving stock (Eq, Show)

-- | 'RowKey' names a row of the expenses table for an edit ('replaceRow',
-- 'deleteRow'): its line as written, without its line ending; how many
-- rows before it in the table are the same text; and how many rows of the
-- table are the same text in all. Two equal rows are two expenses, so the
-- line alone does not name one. A row's place in the page is not part of
-- the key: a row of another text added or taken out above it moves it, and
-- the key still names it.
--
-- The key is a locator, not an identity. A key made of values can match
-- another row after the page changed: someone deletes the row and adds an
-- identical one, and the line and both counts match again; or someone
-- swaps two headers, and the same line reads as other values. So the
-- sheet makes an edit only on the very text the key was taken from
-- ("Wiki.Plugin.Budget.Machine"'s @rowChange@ refuses any other), and
-- inside that text the key finds the line exactly. The count of equal rows
-- in all also refuses an edit on a text with another number of rows of
-- that text, for a caller that does not bind the edit so.
data RowKey = RowKey
  { source :: Text
  , occurrence :: Int
  , copies :: Int
  }
  deriving stock (Eq, Ord, Show)

-- | The key that names a row ('RowKey').
rowKey :: Row -> RowKey
rowKey r = RowKey {source = r.source, occurrence = r.occurrence, copies = r.copies}

-- | 'RowProblem' is why a row of the expenses table cannot be read. Such
-- a row is shown as written, and no write changes it.
--
-- A problem quotes its cell, or the day the cell names, only when the
-- cell is plain text ('plainCell'): a cell that holds a spoiler, raw HTML
-- or anything else the page may hide is not quoted ('Nothing'), so that
-- what the sheet says of the row shows nothing the page hides.
data RowProblem
  = -- | The day's cell is not a date of the page's month or a day's
    -- number: its text.
    NotADay (Maybe Text)
  | -- | The day's cell names a day of another month.
    NotInMonth (Maybe Day)
  | -- | The category's cell is empty.
    NoCategory
  | -- | The amount's cell is no amount ('readAmount'): its text.
    NotAnAmount (Maybe Text)
  deriving stock (Eq, Show)

-- | What the sheet says of a row that cannot be read.
rowProblemText :: YearMonth -> RowProblem -> Text
rowProblemText m = \case
  NotADay (Just t) -> "\"" <> t <> "\" is not a day of " <> monthName m <> "."
  NotADay Nothing -> "The day's cell is not a day of " <> monthName m <> "."
  NotInMonth (Just d) -> isoDay d <> " is not a day of " <> monthName m <> "."
  NotInMonth Nothing -> "The day's cell names a day of another month than " <> monthName m <> "."
  NoCategory -> "The expense has no category."
  NotAnAmount (Just t) -> "\"" <> t <> "\" is not an amount."
  NotAnAmount Nothing -> "The amount's cell is not an amount."

-- | Whether a cell is plain text, which a problem may quote: text, line
-- breaks, inline code, and emphasis, strong and strikeout of those. A
-- spoiler, raw HTML (whose tags may hide the text between them), a link,
-- an image and any other inline are not, so that a quote never shows
-- what the page hides.
plainCell :: [Inline] -> Bool
plainCell = all $ \case
  Str _ -> True
  SoftBreak -> True
  LineBreak -> True
  Code _ _ -> True
  Emph xs -> plainCell xs
  Strong xs -> plainCell xs
  Strikeout xs -> plainCell xs
  _ -> False

-- | 'Expense' is one row of the expenses table, read.
data Expense = Expense
  { day :: Day
  , category :: Text
  -- ^ The category's cell as plain text, trimmed, as written: matched
  -- against the sheet's categories by 'categoryOf'.
  , amount :: Integer
  -- ^ In minor units ("Wiki.Plugin.Budget.Amount").
  , payer :: Payer
  , note :: Text
  -- ^ The note's source: its cell's text, trimmed, with each @\\|@ read
  -- as @|@. Empty when the table has no note column.
  , noteInlines :: [Inline]
  -- ^ The note's cell as the parser reads it, to show it as Markdown. The
  -- writer does not read it: it writes 'note'.
  }
  deriving stock (Eq, Show)

-- | 'Payer' is who paid an expense, from the "Paid by" cell.
data Payer
  = -- | The cell is empty, or the table has no such column.
    Unknown
  | -- | The cell is exactly one mention, @\@login@.
    Login Text
  | -- | Any other text: a person named so, who has no account.
    Named Text
  deriving stock (Eq, Show)

-- | The longest month's page, in characters, that is read or written:
-- 64 KiB, about 1,000 rows, as a day's page for the calendar.
longestMonth :: Int
longestMonth = 64 * 1024

-- | A month's page, read: its expenses table, the table's rows and the
-- lines outside it that look like rows.
--
-- The expenses table is the first table at the top level of the page
-- whose header's names, trimmed and without case, include @Day@ (or
-- @Date@), @Category@ and @Amount@. Its columns are read by name, in any
-- order ('Column'). The parser gives the table's first and last lines;
-- the header is the first, the delimiter row the second, and each line
-- after them is one row. A row's cells are the parser's: a pipe after a
-- backslash splits no cell, a row with too few cells has empty ones. The
-- rows of a later table whose header names the same columns are not read:
-- they are in 'outside'.
--
-- A day is @YYYY-MM-DD@ within the month, or the day's number in it
-- (@7@, @07@). A category is its cell's plain text, and an empty one
-- makes the row unreadable. An amount is read by 'readAmount'. A payer is
-- 'Unknown' for an empty cell, a 'Login' for a cell that is one mention
-- and nothing else, and 'Named' otherwise.
--
-- 'Left' for a page longer than 'longestMonth', for a text that is no
-- Markdown, and for a table whose lines and rows do not agree.
readMonth :: Settings -> YearMonth -> Text -> Either Text Month
readMonth settings m source = fst <$> readMonthCells settings m source

-- | A month's page read as 'readMonth' reads it, with the cells of the
-- expenses table's rows as the parser read them in the whole page, one
-- list of cells a row. The writer's check looks at the inlines of the
-- row it added: 'Expense' keeps only a cell's plain text.
readMonthCells :: Settings -> YearMonth -> Text -> Either Text (Month, [[[Inline]]])
readMonthCells settings m source
  | T.length source > longestMonth = Left (monthName m <> "'s page is too long to read.")
  | otherwise = do
      blocks <- first (const (monthName m <> "'s page could not be read as Markdown.")) (parseWithSpans source)
      let pageLines = Seq.fromList (map fst (lineSplits source))
          lineAt n = fromMaybe "" (Seq.lookup (n - 1) pageLines)
          -- The lines of the tables and the fenced blocks at the top of
          -- the page, which hold no row-like line by mistake.
          kept =
            IntSet.fromList
              [ n
              | (Just (start, end), b) <- blocks
              , isTable b || (isFenced b && opensFence (lineAt start))
              , n <- [start .. end]
              ]
          expensesTables = [(start, end, header, body) | (Just (start, end), Table _ header body) <- blocks, isExpenses header]
          -- The lines after the delimiter row of each expenses table but
          -- the first: rows written in a table that is not read.
          laterRows = IntSet.fromList [n | (start, end, _, _) <- drop 1 expensesTables, n <- [start + 2 .. end]]
          outside =
            [ (n, l)
            | (n, l) <- zip [1 ..] (toList pageLines)
            , IntSet.member n laterRows || (not (IntSet.member n kept) && length (splitCells l) >= 3)
            ]
      case head expensesTables of
        Nothing -> Right (Month {table = Nothing, rows = [], outside}, [])
        Just (start, end, header, body) -> do
          let columns = columnsOf header
              bodyLines = [start + 2 .. end]
          unless (length bodyLines == length body) $
            Left (monthName m <> "'s table could not be read: its lines and its rows do not agree.")
          let sources = map lineAt bodyLines
              -- How many times each line came before, counted in one pass,
              -- and how many times it is in the table.
              (totals, occurrences) = mapAccumL (\seen s -> (Map.insertWith (+) s 1 seen, Map.findWithDefault 0 s seen)) (Map.empty :: Map Text Int) sources
              rows =
                [ Row {line = n, source = s, occurrence, copies = Map.findWithDefault 0 s totals, reading = readRow settings m columns cells s}
                | (n, s, occurrence, cells) <- zip4 bodyLines sources occurrences body
                ]
          Right (Month {table = Just TablePlace {firstLine = start, lastLine = end, columns}, rows, outside}, body)

-- | Whether a block is a table.
isTable :: Block -> Bool
isTable = \case
  Table {} -> True
  _ -> False

-- | Whether a block can be a fence's: code, or a fence the wiki renders.
isFenced :: Block -> Bool
isFenced = \case
  CodeBlock {} -> True
  Mermaid _ -> True
  Tikz _ -> True
  MathBlock _ -> True
  HtmlBlock _ _ -> True
  _ -> False

-- | Whether a line opens a fence: three backticks or tildes after up to
-- three spaces. An indented code block opens with none, and its lines
-- are read for rows as any other.
opensFence :: Text -> Bool
opensFence l =
  let t = T.drop (T.length (T.takeWhile (== ' ') (T.take 3 l))) l
   in "```" `T.isPrefixOf` t || "~~~" `T.isPrefixOf` t

-- | Whether a table's header names the expenses table's columns.
isExpenses :: [[Inline]] -> Bool
isExpenses header = all (`elem` columnsOf header) [DayColumn, CategoryColumn, AmountColumn]

-- | What each column of a header is: the first column of each name is
-- that column, and every other is 'OtherColumn'.
columnsOf :: [[Inline]] -> [Column]
columnsOf header = snd (mapAccumL pick [] header)
  where
    pick seen cell = case named (asciiLower (T.strip (plainText cell))) of
      Just c | c `notElem` seen -> (c : seen, c)
      _ -> (seen, OtherColumn)
    named = \case
      "day" -> Just DayColumn
      "date" -> Just DayColumn
      "category" -> Just CategoryColumn
      "amount" -> Just AmountColumn
      "paid by" -> Just PaidByColumn
      "note" -> Just NoteColumn
      _ -> Nothing

-- | One row read, from the parser's cells and the line's source, by the
-- columns of the header.
readRow :: Settings -> YearMonth -> [Column] -> [[Inline]] -> Text -> Either RowProblem Expense
readRow settings m columns cells source = do
  day <- first (quotedIf (plainCell (cellOf DayColumn))) (readDay m (T.strip (plainText (cellOf DayColumn))))
  let category = T.strip (plainText (cellOf CategoryColumn))
  when (T.null category) (Left NoCategory)
  let amountText = T.strip (plainText (cellOf AmountColumn))
  amount <- maybe (Left (quotedIf (plainCell (cellOf AmountColumn)) (NotAnAmount (Just amountText)))) Right (readAmount (minorDigits settings.currency) settings.currency amountText)
  let payer = payerOf (cellOf PaidByColumn)
      (noteSource, inlines) = case columnIndex NoteColumn of
        Just i -> (T.replace "\\|" "|" (fromMaybe "" (atMay sourceCells i)), fromMaybe [] (atMay cells i))
        Nothing -> ("", [])
  Right Expense {day, category, amount, payer, note = noteSource, noteInlines = inlines}
  where
    columnIndex c = elemIndex c columns
    cellOf c = fromMaybe [] (columnIndex c >>= atMay cells)
    -- The line cut as the parser cuts it, so that the note's source is
    -- the cell the parser read as the note.
    sourceCells = splitCells source
    -- A problem as it is, or without its quote when its cell is not
    -- plain text.
    quotedIf plain problem
      | plain = problem
      | otherwise = case problem of
          NotADay _ -> NotADay Nothing
          NotInMonth _ -> NotInMonth Nothing
          NotAnAmount _ -> NotAnAmount Nothing
          NoCategory -> NoCategory

-- | A day's cell read in a month: an ISO date of the month, or the
-- number of one of its days.
readDay :: YearMonth -> Text -> Either RowProblem Day
readDay m t
  | Just d <- dayOfTitle t = if dayPeriod d == m then Right d else Left (NotInMonth (Just d))
  | T.length t `elem` [1, 2]
  , T.all isDigit t
  , Just n <- readMaybe (T.unpack t) :: Maybe Int
  , Time.YearMonth y mo <- m
  , Just d <- fromGregorianValid y mo n =
      Right d
  | otherwise = Left (NotADay (Just t))

-- | A day as the writer writes it, @YYYY-MM-DD@: the year with four
-- digits at least (@0005-11-03@), as 'readDay' reads it.
isoDay :: Day -> Text
isoDay d =
  let (y, mo, dd) = toGregorian d
      padded n t = T.justifyRight n '0' t
   in padded 4 (show y) <> "-" <> padded 2 (show mo) <> "-" <> padded 2 (show dd)

-- | Who paid, from the "Paid by" cell.
payerOf :: [Inline] -> Payer
payerOf = \case
  [Mention login] -> Login login
  cell -> case T.strip (plainText cell) of
    "" -> Unknown
    t -> Named t

-- | The cells of a row's line as written, cut as the parser cuts a row
-- (commonmark-extensions' pipe tables) before it reads each cell's
-- Markdown: up to three spaces at the start are dropped; a @|@ right
-- after them is the row's outer pipe, and anything else (a fourth space,
-- a tab) is the start of the first cell; the rest is cut at each @|@
-- that does not follow a backslash; a last part of spaces and tabs only
-- is no cell. Each cell is trimmed of spaces and tabs, and of nothing
-- else: a no-break space is the cell's text.
splitCells :: Text -> [Text]
splitCells line =
  let indent = T.length (T.takeWhile (== ' ') (T.take 3 line))
      afterIndent = T.drop indent line
      inner = fromMaybe afterIndent (T.stripPrefix "|" afterIndent)
      parts = cutAtPipes inner
      cells = case lastMay parts of
        Just final | T.all isSpaceOrTab final -> take (length parts - 1) parts
        _ -> parts
   in map (T.dropAround isSpaceOrTab) cells

-- | Text cut at each @|@ that does not follow a backslash: the parts
-- between them, the escaped pipes kept as written.
cutAtPipes :: Text -> [Text]
cutAtPipes = go "" . T.unpack
  where
    go acc = \case
      '\\' : '|' : rest -> go ('|' : '\\' : acc) rest
      '|' : rest -> T.pack (reverse acc) : go "" rest
      c : rest -> go (c : acc) rest
      [] -> [T.pack (reverse acc)]

-- | A space or a tab: the white space commonmark trims and counts as
-- blank.
isSpaceOrTab :: Char -> Bool
isSpaceOrTab c = c == ' ' || c == '\t'

-- | The lines of a text, each with its line ending (@\\r\\n@, @\\r@ or
-- @\\n@, as commonmark counts lines), the last one with an empty ending
-- when the text does not end with one. No line for the empty text, and
-- none after a last line ending.
lineSplits :: Text -> [(Text, Text)]
lineSplits t
  | T.null t = []
  | otherwise =
      let (content, rest) = T.break (\c -> c == '\r' || c == '\n') t
          ending
            | "\r\n" `T.isPrefixOf` rest = "\r\n"
            | otherwise = T.take 1 rest
       in (content, ending) : lineSplits (T.drop (T.length ending) rest)

----------------------------------------------------------------------
-- Writing

-- | 'WriteError' is why a writer wrote nothing.
data WriteError
  = -- | The page, or the page with the row, is longer than
    -- 'longestMonth'.
    PageTooLong
  | -- | The page cannot be read ('readMonth''s reason).
    PageUnreadable Text
  | -- | The expense's day is not in the page's month.
    DayNotInMonth Day
  | -- | The amount has more digits than an amount may have.
    AmountTooLarge
  | -- | The expense's category is empty.
    CategoryMissing
  | -- | Settlement is on and the page's table has no "Paid by" column.
    NoPaidByColumn
  | -- | The expense has a note and the page's table has no "Note" column.
    NoNoteColumn
  | -- | The row would not read back as the expense: this field of it
    -- (@day@, @category@, @amount@, @payer@, @note@) would read
    -- otherwise, or not at all. A category, or a payer named by text,
    -- whose cell would hold a mention is refused so too: saving the page
    -- would tell that user, whom nobody chose.
    NotWritable Text
  | -- | The page has no expenses table, and a table written at its end
    -- would not be one: the page ends inside a block that would take it
    -- in (a fence or a box left open, a heading spoiler's section).
    NoPlaceForTable
  | -- | The text written is not the text with only the row added,
    -- replaced or taken out, as its reading shows. This is a mistake of
    -- this module, and the check keeps it from reaching a save.
    NotOnlyTheRow
  | -- | The page has no row of the key ('RowKey'): the row was changed or
    -- deleted since it was read, or a row equal to it was added or taken
    -- out (its count of equal rows is not the key's), or an equal row
    -- before it was taken out. On the text the key was read from, this
    -- cannot happen.
    RowGone
  | -- | The row of the key cannot be read now ('RowProblem'), under the
    -- settings of the write (a currency's code after its amount reads only
    -- while the sheet names that currency). Such a row is corrected on its
    -- page: a writer never changes it.
    RowUnreadable
  deriving stock (Eq, Show)

-- | What a reader is told when an expense cannot be added to a month, or
-- changed or deleted there.
writeErrorText :: YearMonth -> WriteError -> Text
writeErrorText m = \case
  PageTooLong -> monthName m <> "'s page is too long to write to."
  PageUnreadable why -> why
  DayNotInMonth _ -> "The expense's day is not in " <> monthName m <> "."
  AmountTooLarge -> "The amount is too large."
  CategoryMissing -> "The expense has no category."
  NoPaidByColumn -> monthName m <> "'s table has no Paid by column; add it in the editor."
  NoNoteColumn -> monthName m <> "'s table has no Note column; add it in the editor."
  NotWritable field -> "The expense's " <> field <> " cannot be written in the table as it is."
  NoPlaceForTable -> monthName m <> "'s page has no table of expenses, and one added at its end would not be read as one; add it in the editor."
  NotOnlyTheRow -> "The expense could not be written without changing more of " <> monthName m <> "'s page."
  RowGone -> "This expense was changed or deleted since you saw it."
  RowUnreadable -> "This expense's row cannot be read now; correct it on " <> monthName m <> "'s page."

-- | The header the writer gives a table it makes: every column, "Paid
-- by" too, whether the sheet's settlement is on or not, so that turning
-- it on later changes no page.
headerLine :: Text
headerLine = "| Day | Category | Amount | Paid by | Note |"

-- | The delimiter row under 'headerLine': the amounts aligned right.
delimiterLine :: Text
delimiterLine = "|---|---|--:|---|---|"

-- | The expense as it reads back once written: the category and the note
-- trimmed, the note's line breaks made spaces; no payer while settlement
-- is off; a login that cannot be written as a mention
-- ("Wiki.Core.Markdown.Ast"'s 'mentionsWhole') a person named by it; an
-- empty name no payer. The note's inlines are left as given: the writer
-- does not read them. A login such as @x \@ada@ becomes a name that
-- holds a mention of someone else, which 'appendExpense' refuses.
writtenExpense :: Settings -> Expense -> Expense
writtenExpense settings e =
  e
    { category = T.strip e.category
    , payer = if settlement settings then payer' else Unknown
    , note = oneLine e.note
    }
  where
    settlement s = s.settlement
    payer' = case e.payer of
      Login l | mentionsWhole l -> Login l
      Login l -> named l
      Named t -> named t
      Unknown -> Unknown
    named t = if T.null (T.strip t) then Unknown else Named (T.strip t)

-- | Text on one line, trimmed: each line ending a space.
oneLine :: Text -> Text
oneLine = T.strip . T.intercalate " " . map fst . lineSplits

-- | A note as a cell writes it: Markdown as typed, on one line,
-- trimmed, each @|@ written @\\|@ so that it cuts no cell.
cellText :: Text -> Text
cellText = T.replace "|" "\\|" . oneLine

-- | Text as a cell writes it to be read as that text and not as Markdown
-- (a category, a person's name): on one line, trimmed, a backslash
-- before each punctuation mark that Markdown or the wiki would read
-- (@*food*@ is written @\\*food\\*@), but for @[@, since @\\[@ starts
-- display math: a @]@ escaped is enough to make no link, image or wiki
-- link of it. Each @|@ is written @\\\\|@: the table's own escape, then
-- Markdown's, so that it cuts no cell and makes no inline spoiler. A
-- mention cannot be escaped: the wiki finds mentions in the parsed text,
-- where @\\\@ada@ has become @\@ada@. So a name that holds one is refused
-- by the writer's check ('appendExpense').
literalCell :: Text -> Text
literalCell = T.concatMap escape . oneLine
  where
    escape c
      | c == '|' = "\\\\|"
      | c `elem` ("\\`*_{}]<>!~$&:^" :: [Char]) = T.pack ['\\', c]
      | otherwise = T.singleton c

-- | A row's line for these columns: each cell between @ | @, an empty
-- cell for a column the writer does not fill.
rowLine :: Settings -> [Column] -> Expense -> Text
rowLine settings columns e = lineOf (map (writtenCell settings e) columns)

-- | A row's line made of these cells, as the writer writes a line: each
-- cell between @ | @, with @| @ before the first and @ |@ after the last.
lineOf :: [Text] -> Text
lineOf cells = "| " <> T.intercalate " | " cells <> " |"

-- | The cell the writer writes for a column of an expense: empty for a
-- column it does not fill ('OtherColumn').
writtenCell :: Settings -> Expense -> Column -> Text
writtenCell settings e = \case
  DayColumn -> isoDay e.day
  CategoryColumn -> literalCell e.category
  AmountColumn -> writeAmount (minorDigits settings.currency) e.amount
  PaidByColumn -> case e.payer of
    Unknown -> ""
    Login l -> "@" <> l
    Named t -> literalCell t
  NoteColumn -> cellText e.note
  OtherColumn -> ""

-- | Whether a row a writer wrote reads back as the expense wanted
-- ('writtenExpense'), and holds no mention where none may be: in the
-- category's cell, and in the payer's cell when the payer is a name. A
-- mention's plain text is its @\@login@, so the reading alone would not
-- show one, and saving the page would tell that user. Only a cell the
-- writer wrote anew is looked at for a mention (the function given says
-- which columns): a cell a correction keeps as it was holds no new
-- mention, and saving it again tells nobody. The columns are the table's,
-- and the cells are the row's, as the parser read them. Why the row does
-- not check, else nothing.
rowChecked :: Expense -> (Column -> Bool) -> [Column] -> [[Inline]] -> Row -> Either WriteError ()
rowChecked wanted writtenAnew columns cells new = case new.reading of
  Right got
    | mentionIn CategoryColumn -> Left (NotWritable "category")
    | named wanted.payer && mentionIn PaidByColumn -> Left (NotWritable "payer")
    | got {noteInlines = []} == wanted {noteInlines = []} -> Right ()
    | got.category /= wanted.category -> Left (NotWritable "category")
    | got.payer /= wanted.payer -> Left (NotWritable "payer")
    | got.note /= wanted.note -> Left (NotWritable "note")
    | otherwise -> Left NotOnlyTheRow
  Left problem -> Left . NotWritable $ case problem of
    NotADay _ -> "day"
    NotInMonth _ -> "day"
    NoCategory -> "category"
    NotAnAmount _ -> "amount"
  where
    -- Whether the row's cell of this column, written anew, holds a
    -- mention, at any depth of its inlines.
    mentionIn c = writtenAnew c && any isMention (allInlines [Plain (fromMaybe [] (elemIndex c columns >>= atMay cells))])
    isMention = \case
      Mention _ -> True
      _ -> False
    named = \case
      Named _ -> True
      _ -> False

-- | A month's page with one more expense, last in its table: the text to
-- save. The arguments are the sheet's settings, the month, the expense
-- and the page's text, 'Nothing' for a month that has no page yet.
--
-- On a page with an expenses table, the row is one line after the
-- table's last line, with that line's ending, and nothing else changes:
-- after a last line that has no line ending, the page's line ending comes
-- first. The row follows the table's columns, with empty cells for the
-- columns it does not fill. On a page without one, a new table is written
-- at the end of the page, after a blank line ('headerLine'), with the row
-- in it; for 'Nothing', that table is the whole text.
--
-- The expense is written as 'writtenExpense' says. A table without a
-- "Paid by" column refuses an expense while settlement is on, and one
-- without a "Note" column refuses an expense with a note, so that no
-- payer and no note is lost. The result is read again ('readMonth') and
-- checked: the same rows, each line where it was, and the new row last,
-- read as the expense, with no mention where none may be ('rowChecked');
-- the same lines outside the table. Anything that does not fit is an
-- error, and nothing is written.
appendExpense :: Settings -> YearMonth -> Expense -> Maybe Text -> Either WriteError Text
appendExpense settings m expense page = do
  let wanted = writtenExpense settings expense
      text = fromMaybe "" page
  checkExpense m wanted
  when (T.length text > longestMonth) (Left PageTooLong)
  before <- first PageUnreadable (readMonth settings m text)
  let splits = lineSplits text
      pageEnding = fromMaybe "\n" (head [e | (_, e) <- splits, not (T.null e)])
  (written, newLine) <- case before.table of
    Just place -> do
      when (settings.settlement && PaidByColumn `notElem` place.columns) (Left NoPaidByColumn)
      when (not (T.null wanted.note) && NoteColumn `notElem` place.columns) (Left NoNoteColumn)
      let row = rowLine settings place.columns wanted
          (upTo, after) = splitAt place.lastLine splits
          joined = T.concat . map (\(c, e) -> c <> e)
      pure $ case lastMay upTo of
        Just (_, "") -> (joined upTo <> pageEnding <> row, place.lastLine + 1)
        Just (_, ending) -> (joined upTo <> row <> ending <> joined after, place.lastLine + 1)
        Nothing -> (text, 0)
    Nothing -> do
      let row = rowLine settings [DayColumn, CategoryColumn, AmountColumn, PaidByColumn, NoteColumn] wanted
          newTable = T.intercalate pageEnding [headerLine, delimiterLine, row] <> pageEnding
          lastEnding = maybe "" snd (lastMay splits)
          lastBlank = maybe True (T.all isSpaceOrTab . fst) (lastMay splits)
          -- The blank line takes the last line's own ending: after a
          -- lone carriage return, a line feed would make one line ending
          -- of the two, and no blank line.
          lead
            | null splits = ""
            | T.null lastEnding = pageEnding <> (if lastBlank then "" else pageEnding)
            | otherwise = if lastBlank then "" else lastEnding
          firstNew = length splits + (if lastBlank then 1 else 2)
      pure (text <> lead <> newTable, firstNew + 2)
  when (T.length written > longestMonth) (Left PageTooLong)
  (after, cells) <- first (const NotOnlyTheRow) (readMonthCells settings m written)
  when (isNothing before.table && fmap (\p -> p.firstLine) after.table /= Just (newLine - 2)) (Left NoPlaceForTable)
  let (kept, added) = splitAt (length before.rows) after.rows
      newColumns = maybe [] (\p -> p.columns) after.table
      newSource = rowLine settings newColumns wanted
  case added of
    [new]
      | sameRows kept before.rows
      , map (\r -> r.occurrence) kept == map (\r -> r.occurrence) before.rows
      , map snd after.outside == map snd before.outside
      , maybe True (\p -> Just p.firstLine == fmap (\q -> q.firstLine) after.table) before.table
      , new.line == newLine
      , new.source == newSource
      , new.occurrence == length (filter (\r -> r.source == new.source) kept) ->
          written <$ rowChecked wanted (const True) newColumns (fromMaybe [] (lastMay cells)) new
    _ -> Left NotOnlyTheRow

-- | The checks of an expense, as written, that need no page: its day in
-- the month, its amount within bounds, a category.
checkExpense :: YearMonth -> Expense -> Either WriteError ()
checkExpense m wanted = do
  when (dayPeriod wanted.day /= m) (Left (DayNotInMonth wanted.day))
  when (abs wanted.amount > largestAmount) (Left AmountTooLarge)
  when (T.null wanted.category) (Left CategoryMissing)

-- | A month's page with the row the key names written again as this
-- expense: the text to save. The arguments are the sheet's settings, the
-- month, the key ('RowKey'), the expense and the page's text. The sheet
-- passes the text the key was read from, under the settings it was read
-- under, and refuses the write when the page's text is another
-- ("Wiki.Plugin.Budget.Machine"'s @rowChange@): equal values are not
-- identity.
--
-- The row is the key's: the row of the expenses table whose line is the
-- key's, that has as many equal rows before it as the key says, in a
-- table that has as many equal rows in all as the key says. A page with no
-- such row refuses the write ('RowGone'), and so does a row that cannot be
-- read under these settings ('RowUnreadable'): such a row is corrected on
-- its page. The expense's day must be in the month: moving an expense to
-- another month is a delete and an add, not an edit.
--
-- A correction changes only what the reader changed. The new line is
-- made cell by cell from the row's line. The expense is taken as
-- 'writtenExpense' takes it, with one difference: the payer is kept
-- whatever the settlement. The sheet gives the row's own payer when it
-- asks for none, and a correction must not drop who paid. The row's
-- reading is taken so too. Then each field is compared between the two:
-- the day, the category, the amount, the payer and the note, each with
-- '=='. A column whose field is the same keeps the row's cell, its text as
-- written, trimmed of the spaces and tabs around it, so inline code,
-- formatting or a link in it stays. A column whose field changed gets the
-- cell 'appendExpense' would write. A column the writer does not fill
-- ('OtherColumn') keeps its cell, and so does every cell after the
-- header's columns. A cell the row's line lacks (a row with too few
-- cells) and that stays the same is written empty. The cells are joined
-- as the writer joins any row (@| @, @ | @, @ |@), so the spaces between
-- them, and before the line's first pipe, may change; a cell's reading
-- does not.
--
-- When every field is kept, the page's text is given back as it is: a
-- Save that changes nothing writes nothing, and a row written compactly
-- (@| 2|food|12.30|@) is not joined again.
--
-- The new line takes the row's place, with the row's line ending, and no
-- other byte of the page changes. A table without a "Paid by" column
-- refuses a payer, and one without a "Note" column a note. The result is
-- read again and checked: the table where it was, every other row on its
-- line with its text and its reading (its counts of equal rows may
-- change), the new row on the old one's line; read as the expense, the
-- fields kept with the row's values; each cell kept, and each cell after
-- the header's columns, as it was; no mention where none may be in a cell
-- written anew ('rowChecked'); the same lines outside the table. Anything
-- that does not fit is an error, and nothing is written.
replaceRow :: Settings -> YearMonth -> RowKey -> Expense -> Text -> Either WriteError Text
replaceRow settings m key expense text = do
  let anyPayer = settings {settlement = True}
      wanted = writtenExpense anyPayer expense
  checkExpense m wanted
  when (T.length text > longestMonth) (Left PageTooLong)
  (before, place, target, index) <- keyedRow settings m key text
  was <- first (const RowUnreadable) target.reading
  when (wanted.payer /= Unknown && PaidByColumn `notElem` place.columns) (Left NoPaidByColumn)
  when (not (T.null wanted.note) && NoteColumn `notElem` place.columns) (Left NoNoteColumn)
  let same = writtenExpense anyPayer was
      kept = \case
        DayColumn -> wanted.day == same.day
        CategoryColumn -> wanted.category == same.category
        AmountColumn -> wanted.amount == same.amount
        PaidByColumn -> wanted.payer == same.payer
        NoteColumn -> wanted.note == same.note
        OtherColumn -> True
      -- The expense the new row reads as: the row's own value for each
      -- field kept, the new one for each field changed.
      expected =
        wanted
          { day = if kept DayColumn then was.day else wanted.day
          , category = if kept CategoryColumn then was.category else wanted.category
          , amount = if kept AmountColumn then was.amount else wanted.amount
          , payer = if kept PaidByColumn then was.payer else wanted.payer
          , note = if kept NoteColumn then was.note else wanted.note
          }
      width = length place.columns
      oldCells = splitCells target.source
      oldCell i = fromMaybe "" (atMay oldCells i)
      cell i c = if kept c then oldCell i else writtenCell settings wanted c
      newSource = lineOf (zipWith cell [0 ..] place.columns <> drop width oldCells)
      written = spliced (lineSplits text) target.line (Just newSource)
      -- Each cell kept, and each cell after the header's columns, as it
      -- was. The reader ignores the cells after the header's columns, so
      -- only this sees one lost.
      cellsKept new =
        let newCells = splitCells new.source
         in and [fromMaybe "" (atMay newCells i) == oldCell i | (i, c) <- zip [0 ..] place.columns, kept c]
              && drop width newCells == drop width oldCells
  -- Every field kept: nothing to correct, and the page stays as it is,
  -- however its row is written.
  if all kept [DayColumn, CategoryColumn, AmountColumn, PaidByColumn, NoteColumn]
    then Right text
    else do
      when (T.length written > longestMonth) (Left PageTooLong)
      (after, cells) <- first (const NotOnlyTheRow) (readMonthCells settings m written)
      case splitAt index after.rows of
        (others, new : rest)
          | after.table == Just place
          , sameRows others (take index before.rows)
          , sameRows rest (drop (index + 1) before.rows)
          , after.outside == before.outside
          , new.line == target.line
          , new.source == newSource
          , cellsKept new ->
              written <$ rowChecked expected (not . kept) place.columns (fromMaybe [] (atMay cells index)) new
        _ -> Left NotOnlyTheRow

-- | A month's page with the row the key names taken out, its line and its
-- line ending with it: the text to save. The arguments are the sheet's
-- settings, the month, the key ('RowKey') and the page's text, the text
-- the key was read from ('replaceRow'). The row is found as 'replaceRow'
-- finds it, and refused as it refuses one. No other byte of the page changes. The
-- result is read again and checked: the table where it was, one line
-- shorter; every other row with its text and its reading, those after it
-- one line up; the same lines outside the table, those after it one line
-- up. Anything that does not fit is an error, and nothing is written. A
-- delete is not undone from the sheet: the page's history holds the
-- version before it.
deleteRow :: Settings -> YearMonth -> RowKey -> Text -> Either WriteError Text
deleteRow settings m key text = do
  when (T.length text > longestMonth) (Left PageTooLong)
  (before, place, target, index) <- keyedRow settings m key text
  let written = spliced (lineSplits text) target.line Nothing
      up n = if n > target.line then n - 1 else n
  (after, _) <- first (const NotOnlyTheRow) (readMonthCells settings m written)
  if after.table == Just place {lastLine = place.lastLine - 1}
    && sameRows after.rows [r {line = up r.line} | (i, r) <- zip [0 :: Int ..] before.rows, i /= index]
    && after.outside == [(up n, l) | (n, l) <- before.outside]
    then Right written
    else Left NotOnlyTheRow

-- | The page read, its expenses table, and the row the key names with its
-- place among the table's rows, from 0; or why there is no row to change.
-- The row is the key's when its line, its count of equal rows before it
-- and its count of equal rows in all are the key's ('RowKey').
keyedRow :: Settings -> YearMonth -> RowKey -> Text -> Either WriteError (Month, TablePlace, Row, Int)
keyedRow settings m key text = do
  before <- first PageUnreadable (readMonth settings m text)
  place <- maybe (Left RowGone) Right before.table
  case find (\(_, r) -> rowKey r == key) (zip [0 ..] before.rows) of
    Nothing -> Left RowGone
    Just (index, r)
      | isLeft r.reading -> Left RowUnreadable
      | otherwise -> Right (before, place, r, index)

-- | Whether two lists of rows are the same rows, each on the same line
-- with the same text and reading. The counts of equal rows are left out:
-- a row replaced or taken out changes them.
sameRows :: [Row] -> [Row] -> Bool
sameRows a b = length a == length b && and (zipWith (\r q -> (r.line, r.source, r.reading) == (q.line, q.source, q.reading)) a b)

-- | A text's lines ('lineSplits') joined again, with the line of this
-- number, from 1, written as the text given, before its own ending; or
-- left out with its ending, for 'Nothing'.
spliced :: [(Text, Text)] -> Int -> Maybe Text -> Text
spliced splits n new = T.concat (zipWith piece [1 ..] splits)
  where
    piece i (c, e)
      | i == n = maybe "" (<> e) new
      | otherwise = c <> e
