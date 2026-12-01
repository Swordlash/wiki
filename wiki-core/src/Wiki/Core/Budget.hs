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
-- more row. A writer splices lines into the text, parses its result again
-- and checks it, as "Wiki.Core.Markdown.Tasks"' 'Wiki.Core.Markdown.Tasks.applyTicks'
-- does: a write that does not check is refused, and nothing is written.
-- Amounts are "Wiki.Core.Budget.Amount"'s.
module Wiki.Core.Budget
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
import Wiki.Core.Budget.Amount (Currency, largestAmount, minorDigits, readAmount, readCurrency, writeAmount)
import Wiki.Core.Markdown.Ast (Block (..), Inline (..), ListItem (..), allInlines, classes, mentionsWhole, parseMarkdown, parseWithSpans, plainText)
import Wiki.Core.Markdown.Day (dayOfTitle)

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
  -- ^ How many lines before it in the table are the same text. A line
  -- and this number name a row for an edit.
  , reading :: Either RowProblem Expense
  -- ^ The expense, or why the row cannot be read.
  }
  deriving stock (Eq, Show)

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
  -- ^ In minor units ("Wiki.Core.Budget.Amount").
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
              -- How many times each line came before, counted in one pass.
              occurrences = snd (mapAccumL (\seen s -> (Map.insertWith (+) s 1 seen, Map.findWithDefault 0 s seen)) (Map.empty :: Map Text Int) sources)
              rows =
                [ Row {line = n, source = s, occurrence, reading = readRow settings m columns cells s}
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
  | -- | The text written is not the text with only the row added, as its
    -- reading shows. This is a mistake of this module, and the check
    -- keeps it from reaching a save.
    NotOnlyTheRow
  deriving stock (Eq, Show)

-- | What a reader is told when an expense cannot be added to a month.
writeErrorText :: YearMonth -> WriteError -> Text
writeErrorText m = \case
  PageTooLong -> monthName m <> "'s page is too long to add to."
  PageUnreadable why -> why
  DayNotInMonth _ -> "The expense's day is not in " <> monthName m <> "."
  AmountTooLarge -> "The amount is too large."
  CategoryMissing -> "The expense has no category."
  NoPaidByColumn -> monthName m <> "'s table has no Paid by column; add it in the editor."
  NoNoteColumn -> monthName m <> "'s table has no Note column; add it in the editor."
  NotWritable field -> "The expense's " <> field <> " cannot be written in the table as it is."
  NoPlaceForTable -> monthName m <> "'s page has no table of expenses, and one added at its end would not be read as one; add it in the editor."
  NotOnlyTheRow -> "The expense could not be added without changing more of " <> monthName m <> "'s page."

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
rowLine settings columns e = "| " <> T.intercalate " | " (map cell columns) <> " |"
  where
    cell = \case
      DayColumn -> isoDay e.day
      CategoryColumn -> literalCell e.category
      AmountColumn -> writeAmount (minorDigits settings.currency) e.amount
      PaidByColumn -> case e.payer of
        Unknown -> ""
        Login l -> "@" <> l
        Named t -> literalCell t
      NoteColumn -> cellText e.note
      OtherColumn -> ""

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
-- read as the expense; the same lines outside the table. The new row's
-- category cell, and its payer's cell when the payer is a name, must
-- hold no mention: a mention's plain text is its @\@login@, so the
-- reading alone would not show one, and saving the page would tell that
-- user. Anything that does not fit is an error, and nothing is written.
appendExpense :: Settings -> YearMonth -> Expense -> Maybe Text -> Either WriteError Text
appendExpense settings m expense page = do
  let wanted = writtenExpense settings expense
      text = fromMaybe "" page
  when (dayPeriod wanted.day /= m) (Left (DayNotInMonth wanted.day))
  when (abs wanted.amount > largestAmount) (Left AmountTooLarge)
  when (T.null wanted.category) (Left CategoryMissing)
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
      -- Whether the new row's cell of this column holds a mention, at
      -- any depth of its inlines.
      mentionIn c = any isMention (allInlines [Plain (fromMaybe [] (elemIndex c newColumns >>= \i -> lastMay cells >>= (`atMay` i)))])
      isMention = \case
        Mention _ -> True
        _ -> False
      named = \case
        Named _ -> True
        _ -> False
  case added of
    [new]
      | kept == before.rows
      , map snd after.outside == map snd before.outside
      , maybe True (\p -> Just p.firstLine == fmap (\q -> q.firstLine) after.table) before.table
      , new.line == newLine
      , new.source == newSource
      , new.occurrence == length (filter (\r -> r.source == new.source) kept) -> case new.reading of
          Right got
            | mentionIn CategoryColumn -> Left (NotWritable "category")
            | named wanted.payer && mentionIn PaidByColumn -> Left (NotWritable "payer")
            | got {noteInlines = []} == wanted {noteInlines = []} -> Right written
            | got.category /= wanted.category -> Left (NotWritable "category")
            | got.payer /= wanted.payer -> Left (NotWritable "payer")
            | got.note /= wanted.note -> Left (NotWritable "note")
            | otherwise -> Left NotOnlyTheRow
          Left problem -> Left . NotWritable $ case problem of
            NotADay _ -> "day"
            NotInMonth _ -> "day"
            NoCategory -> "category"
            NotAnAmount _ -> "amount"
    _ -> Left NotOnlyTheRow
