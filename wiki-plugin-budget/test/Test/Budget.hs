-- | A budget's written format ("Wiki.Plugin.Budget.Format", "Wiki.Plugin.Budget.Amount"):
-- the parser as the format relies on it, the two pages of the design,
-- amounts, the settings, the month's reader and the append. The pages are
-- parsed by the real parser. These run on both backends: the browser
-- reads and writes the pages.
module Test.Budget (spec) where

import Data.List (elemIndex, lookup)
import Data.Text qualified as T
import Data.Time (Day, addDays, fromGregorian)
import Data.Time.Calendar.Month qualified as Time
import Protolude
import System.Mem (getAllocationCounter, setAllocationCounter)
import Test.Cases (coverage)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck hiding (label)
import Wiki.Core.Markdown.Ast
import Wiki.Plugin.Budget.Amount
import Wiki.Plugin.Budget.Format

-- | The month of the examples.
november :: YearMonth
november = Time.YearMonth 2026 11

-- | A day of November 2026.
nov :: Int -> Day
nov = fromGregorian 2026 11

-- | The design's month page: six rows, two of them equal, a refund with
-- a pipe in its note and no payer, a payer without an account, and a row
-- written by hand.
designMonth :: Text
designMonth =
  T.unlines
    [ "| Day | Category | Amount | Paid by | Note |"
    , "|---|---|--:|---|---|"
    , "| 2026-11-01 | home | 2100.00 | @ania | Rent for [November](https://example.org/rent) |"
    , "| 2026-11-03 | food | 42.50 | @bartek | Groceries at the market |"
    , "| 2026-11-03 | food | 42.50 | @bartek | Groceries at the market |"
    , "| 2026-11-04 | transport | -5.00 |  | Refund: bus ticket \\| wrong zone |"
    , "| 2026-11-07 | pets | 180.00 | Mama | Vet: vaccination for **Burek** |"
    , "| 11 | food | 12,30 | @ania | written by hand |"
    ]

-- | The design's sheet: the author's text and the settings.
designSheet :: Text
designSheet =
  T.unlines
    [ "Our household's expenses. Rent is paid on the first."
    , ""
    , "{.budget}"
    , "- Currency: PLN"
    , "- Settlement: on"
    , "- Categories:"
    , "  - home"
    , "  - transport"
    , "  - food (was groceries)"
    , "  - health"
    , "  - entertainment"
    , "  - pets"
    , "  - other"
    ]

-- | A page's blocks with their lines, which must parse.
spans :: Text -> [(Maybe (Int, Int), Block)]
spans = either (panic . show) identity . parseWithSpans

-- | A month read with the defaults, which must succeed.
monthOf :: Settings -> Text -> Month
monthOf settings = either (panic . ("not read: " <>)) identity . readMonth settings november

-- | The lines of a text, split another way than the module splits them.
textLines :: Text -> [Text]
textLines = T.splitOn "\n" . T.replace "\r" "\n" . T.replace "\r\n" "\n"

-- | An expense without its note's inlines, which the writer does not
-- read.
plain :: Expense -> Expense
plain e = e {noteInlines = []}

pln :: Maybe Currency
pln = readCurrency "PLN"

-- | What a piece of work answers for a text, and the bytes it allocates
-- to answer: its cost, counted rather than timed, the same on a busy
-- machine. The text is made before the count starts, and the work forces
-- its answer as far as it needs to be counted.
allocated :: (Text -> a) -> Text -> IO (a, Int64)
allocated work input = do
  _ <- evaluate (T.length input)
  setAllocationCounter 0
  answer <- evaluate (work input)
  left <- getAllocationCounter
  pure (answer, negate left)

----------------------------------------------------------------------
-- Generators

-- | Settings: maybe a currency, settlement on or off, and one to five
-- categories, some with former names.
genSettings :: Gen Settings
genSettings = do
  currency <- elements [Nothing, readCurrency "PLN", readCurrency "EUR", readCurrency "JPY"]
  settlement <- arbitrary
  names <- take 5 <$> shuffle ["home", "transport", "food", "health", "pets", "żywność", "dom i ogród", "Car (shared)"]
  count <- choose (1, 5)
  categories <- for (take count names) $ \n -> Category n <$> resize 2 (sublistOf ["groceries", "meals", "Food (was reimbursed) expenses", "Travel (abroad)"])
  pure Settings {currency, settlement, categories}

-- | A note as a person types it: text, pipes, backslashes, Markdown, a
-- mention, line breaks and spaces around it.
genNote :: Gen Text
genNote =
  T.concat
    <$> resize
      4
      ( listOf
          ( elements
              [ "Groceries"
              , " at the market"
              , " | "
              , "|"
              , "\\"
              , "\\|"
              , "**bold**"
              , "[link](https://example.org/x)"
              , " @ania "
              , "\n"
              , "\r\n"
              , "  "
              , "`a|b`"
              , "<b>x</b>"
              , "$x$"
              , ":tada:"
              ]
          )
      )

-- | An expense: a day of November, any amount within bounds, a category
-- of the sheet or another, a payer of each kind (a login that cannot be
-- mentioned too), and a note. It can be written and read back, but for a
-- category or a payer's name that would hold a mention ('atNames').
genExpense :: Settings -> Gen Expense
genExpense settings = do
  day <- (`addDays` nov 1) <$> choose (0, 29)
  category <- frequency [(5, elements (map (\c -> c.name) settings.categories <> ["Gifts", "  padded  "])), (5, elements punctuated), (1, elements (map fst atNames))]
  amount <- oneof [choose (-largestAmount, largestAmount), choose (-100000, 100000), elements [0, -1, 1, largestAmount, -largestAmount]]
  payer <-
    frequency
      [ (10, elements ([Unknown, Login "ania", Login "bartek", Login "jan.kowalski", Login "github:123 Ann", Login "ann@example.org", Named "Mama", Named " Jan Kowalski ", Named ""] <> map Named punctuated))
      , (1, elements ([Login "@ada", Login "x @ada"] <> map (Named . fst) atNames))
      ]
  noteText <- genNote
  pure Expense {day, category, amount, payer, note = noteText, noteInlines = []}

-- | Names with the punctuation Markdown and the wiki read: emphasis, a
-- link, an image, a wiki link, code, an emoji, an entity, HTML, a
-- backslash, math, attributes, a pipe and an inline spoiler. Written as a
-- category or a person's name, each reads back as itself.
punctuated :: [Text]
punctuated =
  [ "*food*"
  , "_x_"
  , "a|b"
  , "||h||"
  , "[x](y)"
  , "![i](j)"
  , "[[w]]"
  , "[^f]"
  , "`c`"
  , ":tada:"
  , "&amp;"
  , "<b>"
  , "a\\b"
  , "\\(x\\)"
  , "\\[x\\]"
  , "~~s~~"
  , "$x$"
  , "{.a}"
  , "x^2"
  , "Jan K."
  , "50% off"
  , "www.example.org"
  ]

-- | Names with an at-sign, and whether the parser reads a mention in
-- them: an at-sign that starts a word and a login after it. A name that
-- holds one cannot be written as a category or a person's name; one that
-- holds none reads back as itself.
atNames :: [(Text, Bool)]
atNames =
  [ ("Gifts for @ada", True)
  , ("Ada (@ada)", True)
  , ("@ada", True)
  , ("x @ada", True)
  , ("@ada.", True)
  , ("*@ada*", True)
  , ("ann@example.org", False)
  , ("a/@b", False)
  , ("x@y @", False)
  ]

-- | Whether a category, trimmed, holds a mention ('atNames').
mentioning :: Text -> Bool
mentioning t = fromMaybe False (lookup t atNames)

-- | Whether a payer is a name that holds a mention ('atNames').
mentioningPayer :: Payer -> Bool
mentioningPayer = \case
  Named t -> mentioning t
  _ -> False

-- | An amount as a person may spell it: a sign, groups of digits cut by a
-- separator or none, leading zeros, a decimal part of one to three
-- digits, a code after a space or a no-break space, and as many digits
-- as make it too large.
genSpelling :: Gen Text
genSpelling = do
  sign <- elements ["", "-", "\x2212", "+"]
  zeros <- frequency [(4, pure ""), (1, pure "000")]
  firstGroup <- digits =<< choose (1, 3)
  groups <- resize 6 (listOf (digits 3))
  separator <- elements ["", " ", "\x00A0", "'", ",", "."]
  fraction <- elements ["", ".5", ",50", ".505", ",5", ".05"]
  code <- elements ["", " PLN", "\x00A0PLN", "\x202Fpln", " EUR"]
  pure (sign <> zeros <> T.intercalate separator (firstGroup : groups) <> fraction <> code)
  where
    digits n = T.pack <$> vectorOf n (elements ['0' .. '9'])

-- | 'PageShape' is a generated page and what it holds, for the
-- properties to know what an append must do.
data PageShape = PageShape
  { text :: Text
  , hasTable :: Bool
  , paidBy :: Bool
  , noteColumn :: Bool
  , trap :: Bool
  -- ^ The page ends inside something that would hold a new table: an
  -- unclosed fence or box, or a heading spoiler's section.
  }
  deriving stock (Show)

-- | A month's page: paragraphs, lists, other tables, a fence holding a
-- table, lines of a table cut off by a blank line, a table under a line
-- of text, and an expenses table or none, maybe with a second expenses
-- table after it, with readable and unreadable
-- rows, equal rows, rows with too few or too many cells. Its line ends
-- are @\\n@, @\\r\\n@ or @\\r@, and its last line may have none.
genPage :: Gen PageShape
genPage = do
  ending <- frequency [(3, pure "\n"), (2, pure "\r\n"), (1, pure "\r")]
  partsBefore <- resize 3 (listOf genOther)
  table <- frequency [(3, Just <$> genTable), (1, pure Nothing)]
  -- A second expenses table, after the first: its rows are no rows.
  secondTable <- frequency [(3, pure []), (1, (\(ls, _, _) -> [ls]) <$> genTable)]
  partsAfter <- resize 2 (listOf genOther)
  trapped <- frequency [(3, pure Nothing), (1, Just <$> elements [["```", "open fence"], ["[[!div]]{.box}", "inside a box"], ["## [[!spoiler]] Hidden"]])]
  final <- frequency [(3, pure ending), (1, pure ""), (1, pure "\r")]
  let parts = partsBefore <> maybe [] (\(ls, _, _) -> ls : secondTable) table <> partsAfter <> maybe [] pure trapped
      body = T.intercalate (ending <> ending) (map (T.intercalate ending) parts)
      text = if T.null body then body else body <> final
  pure
    PageShape
      { text
      , hasTable = isJust table
      , paidBy = maybe False (\(_, p, _) -> p) table
      , noteColumn = maybe False (\(_, _, n) -> n) table
      , trap = isJust trapped
      }

-- | A part of a page that is not the expenses table.
genOther :: Gen [Text]
genOther =
  elements
    [ ["Some text.", "More of it."]
    , ["Text", "| a | b |", "|---|---|", "| 1 | 2 |"]
    , ["- one", "- two"]
    , ["| Name | Value |", "|---|---|", "| x | 1 |"]
    , ["```", "| Day | Category | Amount |", "|---|---|---|", "| 1 | food | 2 |", "```"]
    , ["| x $$a$$ y"]
    , ["| cut | off | 1.00 |"]
    , ["2 | food | 3.00"]
    , ["    2 | food | 3.00"]
    , ["> q", "3 | food | 4.00"]
    , ["- i", "4 | food | 5.00"]
    , ["# 5 | food | 6.00"]
    , ["<div>", "6 | food | 7.00", "</div>"]
    , ["~~~", "7 | food | 8.00", "~~~"]
    , ["Two | pipes | here."]
    , ["Prose with a pipe | in it.", "And an escaped \\| one."]
    , ["> quoted", "> | Day | Category | Amount |", "> |---|---|---|"]
    ]

-- | An expenses table, and whether it has a "Paid by" and a "Note"
-- column. The header's names are in any order and case; a paragraph may
-- follow its last row directly.
genTable :: Gen ([Text], Bool, Bool)
genTable = do
  paidBy <- frequency [(3, pure True), (1, pure False)]
  noteColumn <- frequency [(3, pure True), (1, pure False)]
  extra <- frequency [(4, pure False), (1, pure True)]
  dayName <- elements ["Day", "Date", "day", " DAY "]
  let named =
        [(dayName, "d"), ("Category", "c"), ("Amount", "a")]
          <> [("Paid by", "p") | paidBy]
          <> [("Note", "n") | noteColumn]
          <> [("Extra", "x") | extra]
  columns <- shuffle named
  classLine <- frequency [(4, pure []), (1, pure ["{.expenses}"])]
  rows <- resize 6 (listOf (genRow (map snd columns)))
  withCopies <- concat <$> for rows (\r -> frequency [(4, pure [r]), (1, pure [r, r])])
  trailer <- frequency [(4, pure []), (1, pure ["A paragraph right after the rows."])]
  let header = "| " <> T.intercalate " | " (map fst columns) <> " |"
      delimiter = "|" <> T.concat ["---|" | _ <- columns]
  pure (classLine <> [header, delimiter] <> withCopies <> trailer, paidBy, noteColumn)

-- | A row for these columns: readable or not, its cells written in the
-- spellings people use, sometimes with too few or too many cells.
genRow :: [Text] -> Gen Text
genRow columns = do
  cells <- for columns $ \case
    "d" -> elements ["2026-11-01", "2026-11-30", "7", "07", "2026-12-01", "Monday", ""]
    "c" -> elements ["food", "Food", "home", "Gifts", "**pets**", ""]
    "a" -> elements ["42.50", "42,50", "1 234,50", "1,234.50", "−5", "+5", "-0.01", "4,2,1", "abc", "42,50 PLN", ""]
    "p" -> elements ["@ania", "@bartek", "Mama", "", "@ania and @bartek"]
    "n" -> frequency [(3, elements ["Refund \\| wrong zone", "a \\\\| b"]), (5, elements ["Groceries", "**Burek**", "[rent](https://example.org)", "`x`", "@ania", "", "{#tag}"])]
    _ -> elements ["kept", "", "{#x}"]
  shape <- frequency [(6, pure identity), (1, pure (take 2)), (1, pure (<> ["more"]))]
  indent <- frequency [(6, pure ""), (1, elements [" ", "   ", "    ", "      ", "\t", " \t", "\x00A0"])]
  (open, close) <- frequency [(6, pure ("| ", " |")), (1, elements [("", " |"), ("| ", ""), ("", ""), ("|", "|   ")])]
  pure (indent <> open <> T.intercalate " | " (shape cells) <> close)

----------------------------------------------------------------------
-- What the tests check against the parser

-- | The first table at the top of a page whose header names the
-- expenses table's columns: its lines, its header's names and its rows'
-- cells.
parserTable :: Text -> Maybe ((Int, Int), [Text], [[[Inline]]])
parserTable page = head (parserTables page)

-- | Every table at the top of a page whose header names the expenses
-- table's columns, in the order of the page.
parserTables :: Text -> [((Int, Int), [Text], [[[Inline]]])]
parserTables page =
  [ ((a, b), names, body)
  | (Just (a, b), Table _ header body) <- spans page
  , let names = map (T.toCaseFold . T.strip . plainText) header
  , ("day" `elem` names || "date" `elem` names) && "category" `elem` names && "amount" `elem` names
  ]

-- | The lines that look like rows and are no rows, by the rule stated
-- apart from the module's: every line of the page cut into three cells or
-- more as the parser cuts a row, but the lines of the page's top-level
-- tables and of its top-level blocks that open with a fence; and every
-- line after the delimiter row of each top-level table that names the
-- expenses table's columns, after the first such table, whatever its
-- cells.
rowLikeLines :: Text -> [(Int, Text)]
rowLikeLines page = [(n, l) | (n, l) <- zip [1 ..] lines', (n `notElem` covered && cellCount l >= 3) || n `elem` laterRows]
  where
    laterRows = concat [[a + 2 .. b] | ((a, b), _, _) <- drop 1 (parserTables page)]
    lines' = case textLines page of
      -- A text that ends with a line ending has no line after it.
      ls | Just (front, "") <- unsnoc' ls -> front
      ls -> ls
    unsnoc' ls = (\l -> (take (length ls - 1) ls, l)) <$> lastMay ls
    covered = concat [[a .. b] | (Just (a, b), blk) <- spans page, tableOrFence a blk]
    tableOrFence a = \case
      Table {} -> True
      CodeBlock {} -> fenceAt a
      Mermaid _ -> fenceAt a
      Tikz _ -> fenceAt a
      MathBlock _ -> fenceAt a
      HtmlBlock _ _ -> fenceAt a
      _ -> False
    fenceAt a = case atMay lines' (a - 1) of
      Just l ->
        let spaces = T.length (T.takeWhile (== ' ') l)
         in spaces <= 3 && any (`T.isPrefixOf` T.drop spaces l) ["```", "~~~"]
      Nothing -> False

-- | How many cells the parser cuts a line into as a row of a table: up to
-- three spaces and then a pipe start it, each pipe without a backslash
-- before it ends a cell, and what is after the last one is a cell unless
-- it is only spaces and tabs.
cellCount :: Text -> Int
cellCount l =
  let spaces = min 3 (T.length (T.takeWhile (== ' ') l))
      afterSpaces = T.drop spaces l
      t = fromMaybe afterSpaces (T.stripPrefix "|" afterSpaces)
      pipes = [i | (i, (previous, c)) <- zip [0 :: Int ..] (zip (' ' : T.unpack t) (T.unpack t)), c == '|', previous /= '\\']
      final = maybe t (\i -> T.drop (i + 1) t) (lastMay pipes)
   in length pipes + (if T.all (`elem` [' ', '\t']) final then 0 else 1)

-- | Property 6: the reader agrees with the parser. The rows are the
-- table's lines after its delimiter row; a readable row's category, payer
-- and note are its parser's cells; a note's source, written in a cell of
-- its own, reads as the same inlines; the lines outside are the
-- row-like lines outside the tables and fences, and the rows of every
-- later expenses table ('rowLikeLines').
agreesWithParser :: Settings -> Text -> Property
agreesWithParser settings page = case readMonth settings november page of
  Left e -> counterexample (toS e) False
  Right m ->
    let tableRows = case parserTable page of
          Nothing -> property (null m.rows && isNothing m.table)
          Just ((a, b), names, body) ->
            let column n = elemIndex n names
                cellAt n cells = maybe [] (\i -> fromMaybe [] (atMay cells i)) (column n)
             in map (\r -> (r.line, r.source)) m.rows
                  === [(n, fromMaybe "" (atMay (textLines page) (n - 1))) | n <- [a + 2 .. b]]
                  .&&. conjoin
                    [ case r.reading of
                        Left _ -> property True
                        Right e ->
                          e.category === T.strip (plainText (cellAt "category" cells))
                            .&&. e.noteInlines === cellAt "note" cells
                            .&&. (if isJust (column "note") then noteAlone e.note === e.noteInlines else e.note === "")
                            .&&. e.payer === payerIn (cellAt "paid by" cells)
                    | (r, cells) <- zip m.rows body
                    ]
     in tableRows .&&. m.outside === rowLikeLines page
  where
    noteAlone n = case spans ("| x |\n|---|\n| " <> T.replace "|" "\\|" n <> " |\n") of
      [(_, Table _ _ [[cell]])] -> cell
      _ -> []
    payerIn = \case
      [Mention l] -> Login l
      cell -> case T.strip (plainText cell) of
        "" -> Unknown
        t -> Named t

-- | Properties 2, 3 and 5: an append changes no byte of the page but
-- adds its row or its table, and the rows after are the rows before, each
-- on its line and read as before (an unreadable one too), and the new one
-- last, read as the expense written.
appendChecks :: Settings -> Expense -> Text -> Text -> Property
appendChecks settings expense page written =
  let old = monthOf settings page
      new = monthOf settings written
      wanted = plain (writtenExpense settings expense)
      ending = fromMaybe "\n" (head [e | e <- ["\r\n", "\n", "\r"], e `T.isInfixOf` page])
      unended = not (T.null page) && not (any (`T.isSuffixOf` page) ["\n", "\r"])
      -- The page as it is, or, the one exception, with a line ending
      -- after a last line that had none, the text added after it.
      base
        | isNothing (insertion page written), unended, (page <> ending) `T.isPrefixOf` written = page <> ending
        | otherwise = page
      inserted = fromMaybe "" (insertion base written)
      newRow = lastMay new.rows
   in counterexample (toS written) $
        counterexample "one insertion" (isJust (insertion base written))
          .&&. ( if isNothing old.table
                   then counterexample "a new table" (T.isInfixOf (headerLine <> ending <> delimiterLine <> ending) (ending <> inserted <> ending))
                   else counterexample ("one line: " <> show inserted) (maybe False (\r -> inserted `elem` ([r.source <> e | e <- ["\r\n", "\n", "\r"], base == page] <> [ending <> r.source | unended] <> [r.source | base /= page])) newRow)
               )
          .&&. map withoutCopies (take (length old.rows) new.rows) === map withoutCopies old.rows
          .&&. length new.rows === length old.rows + 1
          .&&. fmap (fmap plain . (\r -> r.reading)) newRow === Just (Right wanted)
          .&&. map snd new.outside === map snd old.outside
          .&&. conjoin [counterexample ("unreadable row " <> show r.line) (atMay (textLines written) (r.line - 1) === Just r.source) | r <- old.rows, isLeft r.reading]

-- | Whether the last row of a written page's expenses table, as the
-- parser reads it, holds no mention at any depth in its category's cell,
-- nor in its payer's cell when the payer is a name. Such a mention would
-- tell its user.
noMentionWritten :: Payer -> Text -> Property
noMentionWritten payer written = case parserTable written of
  Nothing -> counterexample "no expenses table" False
  Just (_, names, body) ->
    let cell n = fromMaybe [] (elemIndex n names >>= \i -> lastMay body >>= (`atMay` i))
        mentionsIn n = [l | Mention l <- allInlines [Plain (cell n)]]
     in counterexample "a mention in the category" (mentionsIn "category" === [])
          .&&. counterexample "a mention in the payer's name" (if isNamedPayer payer then mentionsIn "paid by" === [] else property True)
  where
    isNamedPayer = \case
      Named _ -> True
      _ -> False

-- | The lines of a text with their endings (@\\r\\n@, @\\r@, @\\n@, or
-- none for a last line without one), as the writers keep them.
withEndings :: Text -> [(Text, Text)]
withEndings t
  | T.null t = []
  | otherwise =
      let (content, rest) = T.break (`elem` ['\r', '\n']) t
          ending = if "\r\n" `T.isPrefixOf` rest then "\r\n" else T.take 1 rest
       in (content, ending) : withEndings (T.drop (T.length ending) rest)

-- | A key for a correction or a delete, from a page's rows: the key of a
-- row, most often, with the row, a row that can be read more often than
-- one that cannot; or a key no row has, 'Nothing': a line not on the
-- page, a row's line with as many equal rows before it as the page has
-- of that line, or a row's line and place among equal rows with another
-- count of equal rows in all (the page as another reader saw it before a
-- row of that text was added or taken out).
genKeyed :: Month -> Gen (Maybe Row, RowKey)
genKeyed m = case m.rows of
  [] -> pure (Nothing, absent)
  rs ->
    frequency
      [ (if any (isRight . (\r -> r.reading)) rs then 8 else 0, (\r -> (Just r, rowKey r)) <$> elements (filter (isRight . (\r -> r.reading)) rs))
      , (1, (\r -> (Just r, rowKey r)) <$> elements rs)
      , (1, pure (Nothing, absent))
      , (1, (\r -> (Nothing, RowKey {source = r.source, occurrence = r.copies, copies = r.copies + 1})) <$> elements rs)
      , (1, (\(r, more) -> (Nothing, RowKey {source = r.source, occurrence = r.occurrence, copies = if more then r.copies + 1 else r.copies - 1})) <$> ((,) <$> elements rs <*> arbitrary))
      ]
  where
    absent = RowKey {source = "| 2026-11-09 | nowhere | 1.00 |  |  |", occurrence = 0, copies = 1}

-- | A row without its count of equal rows in all, which an added equal row
-- changes.
withoutCopies :: Row -> Row
withoutCopies r = Row {line = r.line, source = r.source, occurrence = r.occurrence, copies = 0, reading = r.reading}

-- | Whether a written page's row at this place among the expenses
-- table's rows, as the parser reads it, holds no mention in its
-- category's cell when that cell was written anew (the 'Bool'), nor in
-- its payer's cell when the payer written anew is a name.
noMentionAt :: Int -> Bool -> Payer -> Text -> Property
noMentionAt index categoryWritten payer written = case parserTable written of
  Nothing -> counterexample "no expenses table" False
  Just (_, names, body) ->
    let cell n = fromMaybe [] (elemIndex n names >>= \i -> atMay body index >>= (`atMay` i))
        mentionsIn n = [l | Mention l <- allInlines [Plain (cell n)]]
     in counterexample "a mention in the category" (if categoryWritten then mentionsIn "category" === [] else property True)
          .&&. counterexample "a mention in the payer's name" (case payer of Named _ -> mentionsIn "paid by" === []; _ -> property True)

-- | A row's line cut into its cells as written, by the rule stated apart
-- from the module's: up to three spaces and then a pipe start the row,
-- each pipe without a backslash before it ends a cell, and what is after
-- the last one is a cell unless it is only spaces and tabs. Each cell is
-- trimmed of spaces and tabs.
sourceCells :: Text -> [Text]
sourceCells l =
  let spaces = min 3 (T.length (T.takeWhile (== ' ') l))
      afterSpaces = T.drop spaces l
      t = fromMaybe afterSpaces (T.stripPrefix "|" afterSpaces)
      pipes = [i | (i, (previous, c)) <- zip [0 :: Int ..] (zip (' ' : T.unpack t) (T.unpack t)), c == '|', previous /= '\\']
      bounds = zip (0 : map (+ 1) pipes) (pipes <> [T.length t])
      parts = [T.take (b - a) (T.drop a t) | (a, b) <- bounds]
      cells = case lastMay parts of
        Just final | T.all (`elem` [' ', '\t']) final -> take (length parts - 1) parts
        _ -> parts
   in map (T.dropAround (`elem` [' ', '\t'])) cells

-- | Which fields of a row a correction keeps: those whose value the
-- expense written ('writtenExpense', with the payer whatever the
-- settlement) has as the row's reading written so has. The fields are
-- named by their columns.
keptBy :: Settings -> Expense -> Expense -> Column -> Bool
keptBy s e was =
  let w = writtenExpense s {settlement = True} e
      same = writtenExpense s {settlement = True} was
   in \case
        DayColumn -> w.day == same.day
        CategoryColumn -> w.category == same.category
        AmountColumn -> w.amount == same.amount
        PaidByColumn -> w.payer == same.payer
        NoteColumn -> w.note == same.note
        OtherColumn -> True

-- | A correction of a row as a reader makes it: the row's reading, with
-- each field kept or taken from another expense, and the note's inlines
-- left out, as the form gives them.
genCorrection :: Settings -> Expense -> Gen Expense
genCorrection s was = do
  other <- genExpense s
  d <- kept
  c <- kept
  a <- kept
  p <- kept
  n <- kept
  pure
    Expense
      { day = if d then was.day else other.day
      , category = if c then was.category else other.category
      , amount = if a then was.amount else other.amount
      , payer = if p then was.payer else other.payer
      , note = if n then was.note else other.note
      , noteInlines = []
      }
  where
    kept = frequency [(3, pure True), (1, pure False)]

-- | Whether a correction may refuse with this error: a payer or a note
-- the table has no column for, or a category or a payer's name written
-- anew that would hold a mention.
correctionMayRefuse :: Settings -> [Column] -> Expense -> Expense -> WriteError -> Bool
correctionMayRefuse s columns e was = \case
  NoPaidByColumn -> wanted.payer /= Unknown && PaidByColumn `notElem` columns
  NoNoteColumn -> not (T.null wanted.note) && NoteColumn `notElem` columns
  NotWritable "category" -> not (kept CategoryColumn) && mentioning wanted.category
  NotWritable "payer" -> not (kept PaidByColumn) && mentioningPayer wanted.payer
  _ -> False
  where
    wanted = writtenExpense s {settlement = True} e
    kept = keptBy s e was

-- | Whether a page's expenses table has a row that can be read under these
-- settings.
withRows :: Settings -> PageShape -> Bool
withRows s shape = any (isRight . (\r -> r.reading)) (monthOf s shape.text).rows

-- | The checks of a correction: each line of the page but the row's the
-- same, with its ending, and the row's line one line still, with the
-- row's ending; the rows after the rows before, each on its line with its
-- text and reading, but the row, read as the expense written for each
-- field changed and as before for each field kept ('keptBy'); each cell
-- of a field kept, of a column not filled, and after the header's
-- columns the same as before ('sourceCells'); the same lines outside the
-- table; no mention where none may be in a cell written anew.
replaceChecks :: Settings -> Expense -> Text -> Row -> Text -> Property
replaceChecks s e page target written =
  let old = monthOf s page
      new = monthOf s written
      was = either (panic . show) plain target.reading
      w = plain (writtenExpense s {settlement = True} e)
      kept = keptBy s e was
      wanted =
        Expense
          { day = if kept DayColumn then was.day else w.day
          , category = if kept CategoryColumn then was.category else w.category
          , amount = if kept AmountColumn then was.amount else w.amount
          , payer = if kept PaidByColumn then was.payer else w.payer
          , note = if kept NoteColumn then was.note else w.note
          , noteInlines = []
          }
      columns = maybe [] (\p -> p.columns) old.table
      width = length columns
      index = length (takeWhile (\r -> r.line /= target.line) old.rows)
      linesBefore = withEndings page
      linesAfter = withEndings written
      others xs = [x | (n, x) <- zip [1 :: Int ..] xs, n /= target.line]
      triple r = (r.line, r.source, r.reading)
      newRow = atMay new.rows index
      oldCells = sourceCells target.source
      newCells = maybe [] (sourceCells . (\r -> r.source)) newRow
      cellAt cs i = fromMaybe "" (atMay cs i)
      extraOf t = case parserTable t of
        Just (_, names, body) -> (\i -> atMay body index >>= (`atMay` i)) <$> elemIndex "extra" names
        Nothing -> Nothing
   in counterexample (toS written) $
        counterexample "the other lines, byte for byte" (others linesAfter === others linesBefore)
          .&&. counterexample "the row's line, with its ending" (fmap snd (atMay linesAfter (target.line - 1)) === fmap snd (atMay linesBefore (target.line - 1)) .&&. length linesAfter === length linesBefore)
          .&&. counterexample "the other rows" (map triple (take index new.rows <> drop (index + 1) new.rows) === map triple (take index old.rows <> drop (index + 1) old.rows))
          .&&. counterexample "the row, read as the expense" (fmap (\r -> (r.line, fmap plain r.reading)) newRow === Just (target.line, Right wanted))
          .&&. counterexample "the cell of a column not filled" (extraOf written === extraOf page)
          .&&. counterexample "the cells kept" (conjoin [counterexample (show c) (cellAt newCells i === cellAt oldCells i) | (i, c) <- zip [0 ..] columns, kept c])
          .&&. counterexample "the cells after the header's columns" (drop width newCells === drop width oldCells)
          .&&. map snd new.outside === map snd old.outside
          .&&. noMentionAt index (not (kept CategoryColumn)) (if kept PaidByColumn then Unknown else w.payer) written

-- | The checks of a delete: the page's lines but the row's, each with its
-- ending; the rows after the rows before but the row, those after it one
-- line up, each with its text and reading; the same lines outside the
-- table.
deleteChecks :: Settings -> Text -> Row -> Text -> Property
deleteChecks s page target written =
  let old = monthOf s page
      new = monthOf s written
      up n = if n > target.line then n - 1 else n
      kept = [(up r.line, r.source, r.reading) | r <- old.rows, r.line /= target.line]
   in counterexample (toS written) $
        counterexample "the other lines, byte for byte" (withEndings written === [x | (n, x) <- zip [1 ..] (withEndings page), n /= target.line])
          .&&. counterexample "the other rows" (map (\r -> (r.line, r.source, r.reading)) new.rows === kept)
          .&&. map snd new.outside === map snd old.outside

-- | The text a longer text holds in one place more than a shorter one:
-- 'Just' when the longer is the shorter with one run of text put in.
insertion :: Text -> Text -> Maybe Text
insertion short long = do
  let prefix = maybe 0 (\(p, _, _) -> T.length p) (T.commonPrefixes short long)
      rest = T.drop prefix short
      suffix = maybe 0 (\(p, _, _) -> T.length p) (T.commonPrefixes (T.reverse rest) (T.reverse (T.drop prefix long)))
  guard (T.length long >= T.length short && prefix + suffix >= T.length short)
  Just (T.take (T.length long - T.length short) (T.drop prefix long))

----------------------------------------------------------------------

spec :: Spec
spec = describe "Wiki.Plugin.Budget.Format" $ do
  describe "the parser, as the format relies on it" $ do
    it "drops a {.class} line before a table: the table starts after it and has no attributes" $
      spans "{.expenses}\n| Day | Amount |\n|---|---|\n| 1 | 2 |\n"
        `shouldBe` [(Just (2, 4), Table [AlignDefault, AlignDefault] [[Str "Day"], [Str "Amount"]] [[[Str "1"], [Str "2"]]])]
    it "ends a table at a line without a pipe, which is a paragraph" $
      map fst (spans "| a | b |\n|---|---|\n| 1 | 2 |\nnext line\n") `shouldBe` [Just (1, 3), Just (4, 4)]
    it "reads no table right under a line of text: a table cannot interrupt a paragraph" $
      spans "Text\n| a | b |\n|---|---|\n" `shouldBe` [(Just (1, 3), Para [Str "Text", SoftBreak, Str "| a | b |", SoftBreak, Str "|---|---|"])]
    it "splits no cell at a pipe after a backslash, whatever is before the backslash; splits one in code" $
      spans "| a | b |\n|---|---|\n| x \\| y | z |\n| x \\\\| y | z |\n| `c|d` | e |\n"
        `shouldBe` [(Just (1, 5), Table [AlignDefault, AlignDefault] [[Str "a"], [Str "b"]] [[[Str "x | y"], [Str "z"]], [[Str "x | y"], [Str "z"]], [[Str "`c"], [Str "d`"]]])]
    it "drops a row's extra cells and gives a short row empty ones" $
      spans "| a | b |\n|---|---|\n| 1 | 2 | 3 |\n| only |\n"
        `shouldBe` [(Just (1, 4), Table [AlignDefault, AlignDefault] [[Str "a"], [Str "b"]] [[[Str "1"], [Str "2"]], [[Str "only"], []]])]
    it "reads a mention in a cell, a table in a fence as code, and the rows after a blank line as a paragraph" $
      map snd (spans "| a | b |\n|---|---|\n| @ania | x |\n\n| cut | off |\n\n```\n| a | b |\n|---|---|\n```\n")
        `shouldBe` [ Table [AlignDefault, AlignDefault] [[Str "a"], [Str "b"]] [[[Mention "ania"], [Str "x"]]]
                   , Para [Str "| cut | off |"]
                   , CodeBlock [] Nothing "| a | b |\n|---|---|\n"
                   ]
    it "reads a mention after a backslash in a cell: an escaped at-sign is still a mention" $
      map snd (spans "| a |\n|---|\n| Gifts for \\@ada |\n")
        `shouldBe` [Table [AlignDefault] [[Str "a"]] [[[Str "Gifts for ", Mention "ada"]]]]
    it "gives a table's lines without the blank lines after it" $
      map fst (spans "| a | b |\r\n|---|---|\r\n| 1 | 2 |\r\n\r\n\r\nText") `shouldBe` [Just (1, 3), Just (6, 6)]
    it "reads a list marked {.budget} as a box of that class around the list" $
      spans "{.budget}\n- Currency: PLN\n- Categories:\n  - home\n"
        `shouldBe` [
                     ( Just (2, 4)
                     , Div [("class", "budget")] [List BulletList [ListItem Nothing [Plain [Str "Currency: PLN"]], ListItem Nothing [Plain [Str "Categories:"], List BulletList [ListItem Nothing [Plain [Str "home"]]]]]]
                     )
                   ]

  describe "amounts (Wiki.Plugin.Budget.Amount)" $ do
    let readTwo = readAmount 2 pln
    it "reads the spellings people type" $
      map
        readTwo
        ["42,50", "42.5", "1 234,50", "1.234,50", "1,234.50", "−5", "+5", "42,50 PLN", "42,50 pln", "1,234", "0", "-0", "1\x00A0\&234", "1\x202F\&234.5", "1'234", " 7 ", "1 234 PLN"]
        `shouldBe` map Just [4250, 4250, 123450, 123450, 123450, -500, 500, 4250, 4250, 123400, 0, 0, 123400, 123450, 123400, 700, 123400]
    it "refuses what is not an amount" $
      map
        readTwo
        ["4,2,1", "42.505", "1e3", "abc", "", "1.234", "- 5", "5.", ".5", "42,50 EUR", "1,23,456", "1 234,567", "١٢", "1,234 567", "1234567890123456", "PLN"]
        `shouldBe` replicate 16 Nothing
    it "reads no code when the sheet has no currency" $
      readAmount 2 Nothing "42,50 PLN" `shouldBe` Nothing
    it "reads a comma or a point as the mark only when as many digits as the currency has follow" $ do
      readAmount 0 Nothing "1,234" `shouldBe` Just 1234
      readAmount 0 Nothing "42,5" `shouldBe` Nothing
      readAmount 3 Nothing "1,234" `shouldBe` Just 1234
      readAmount 3 Nothing "42.505" `shouldBe` Just 42505
    it "reads up to the largest amount in minor units, whatever the spelling" $ do
      readTwo "9999999999999.99" `shouldBe` Just largestAmount
      readTwo "99999999999999.99" `shouldBe` Nothing
      readTwo "10000000000000" `shouldBe` Nothing
      readTwo "0000000000000001.00" `shouldBe` Just 100
      readAmount 0 Nothing "999999999999999" `shouldBe` Just largestAmount
    it "takes a code of three ASCII letters as written, before its case is changed" $ do
      readCurrency "uſd" `shouldBe` Nothing
      readAmount 2 (readCurrency "USD") "42 UſD" `shouldBe` Nothing
      readAmount 2 (readCurrency "USD") "42 usd" `shouldBe` Just 4200
    it "reads the code after a no-break space, as a group's separator" $
      map readTwo ["42,50\x00A0PLN", "42,50\x202FPLN", "1 234,50\x00A0PLN"] `shouldBe` map Just [4250, 4250, 123450]
    it "writes an ASCII minus, the point and the minor digits, no groups and no code" $ do
      map (writeAmount 2) [-123450, 5, 0, 4250] `shouldBe` ["-1234.50", "0.05", "0.00", "42.50"]
      writeAmount 0 1234 `shouldBe` "1234"
      writeAmount 3 (-1) `shouldBe` "-0.001"
    it "has two minor digits for every currency" $
      map minorDigits [Nothing, readCurrency "JPY", readCurrency "KWD"] `shouldBe` [2, 2, 2]
    prop "reads back as the same amount what it read, written again, within bounds" $
      coverage . forAll (elements [0, 2, 3]) $ \m -> forAll genSpelling $ \written ->
        let got = readAmount m pln written
         in cover 15 (isJust got) "read"
              . cover 10 (isNothing got) "refused"
              $ case got of
                Nothing -> property True
                Just v -> counterexample (toS (writeAmount m v)) (abs v <= largestAmount .&&. readAmount m pln (writeAmount m v) === Just v)
    prop "reads back what it writes, within bounds, with or without the code (property 8)" $
      forAll (elements [0, 2, 3]) $ \m -> forAll (oneof [choose (-largestAmount, largestAmount), choose (-1000, 1000)]) $ \n ->
        readAmount m pln (writeAmount m n) === Just n .&&. readAmount m pln (writeAmount m n <> " PLN") === Just n

  describe "the settings (readSettings)" $ do
    it "reads the design's sheet" $
      readSettings designSheet
        `shouldBe` Settings
          { currency = readCurrency "PLN"
          , settlement = True
          , categories = [Category "home" [], Category "transport" [], Category "food" ["groceries"], Category "health" [], Category "entertainment" [], Category "pets" [], Category "other" []]
          }
    it "has the defaults without a {.budget} list, and for a list that is not marked" $ do
      readSettings "Just text.\n" `shouldBe` defaultSettings
      readSettings "- Currency: PLN\n- Settlement: on\n" `shouldBe` defaultSettings
      map (\c -> c.name) defaultSettings.categories `shouldBe` ["home", "transport", "food", "health", "entertainment", "pets", "other"]
    it "reads a [[!div]]{.budget} around the list, and a loose list" $
      readSettings "[[!div]]{.budget}\n- Currency: eur\n\n- Settlement: ON\n[[/div]]\n"
        `shouldBe` defaultSettings {currency = readCurrency "EUR", settlement = True}
    it "takes the first item of each name, ignores others, and keeps the defaults for what it cannot read" $
      readSettings "{.budget}\n- Currency: euro\n- Settlement: maybe\n- Colour: red\n- Categories:\n  - (was x)\n- Currency: PLN\n"
        `shouldBe` defaultSettings
    it "reads a former name with parentheses of its own" $ do
      (readSettings "{.budget}\n- Categories:\n  - Meals (was Food (was reimbursed) expenses)\n").categories
        `shouldBe` [Category "Meals" ["Food (was reimbursed) expenses"]]
      (readSettings "{.budget}\n- Categories:\n  - Car (shared)\n  - Trips (was Travel (abroad)) (was Holidays)\n  - Odd (was x\n").categories
        `shouldBe` [Category "Car (shared)" [], Category "Trips" ["Travel (abroad)", "Holidays"], Category "Odd (was x" []]
    it "reads the names of the settings in ASCII's case only" $
      do
        readSettings "{.budget}\n- ſettlement: on\n" `shouldBe` defaultSettings
        readSettings "{.budget}\n- SETTLEMENT: ON\n" `shouldBe` defaultSettings {settlement = True}
    it "finds a category by its own name before another's former name" $ do
      let s = readSettings "{.budget}\n- Categories:\n  - food (was groceries)\n  - groceries\n"
      fmap (\c -> c.name) (categoryOf s "groceries") `shouldBe` Just "groceries"
      fmap (\c -> c.name) (categoryOf s "Food") `shouldBe` Just "food"
    prop "finds each category by its own name, whatever the order of the list" $
      forAll genSettings $ \settings -> forAll (shuffle settings.categories) $ \cs ->
        let shuffled = settings {categories = cs <> [Category w [] | c <- cs, w <- c.was]}
         in conjoin [fmap (\x -> x.name) (categoryOf shuffled c.name) === Just c.name | c <- shuffled.categories]
    -- A category with thousands of former names. Each @(was …)@ group
    -- found by a walk over the whole text before it made the work grow
    -- with the square of the item: these 4,000 groups, about 64 KB,
    -- allocated about 13 GB natively. The cost is counted, not timed
    -- ('allocated'), against the cost of parsing the same page, which
    -- grows in proportion to it. Reading the settings parses the page and
    -- then reads the groups: in one pass, it allocates about as much as
    -- the parse alone (881 and 871 MiB natively on 2026-12-01); walked
    -- from the end once a group, fifteen times as much.
    it "reads a category with thousands of former names at a cost in proportion to the item" $ do
      let groups = 4000 :: Int
          page = "{.budget}\n- Categories:\n  - Meals" <> T.concat [" (was name " <> show k <> ")" | k <- [1 .. groups]] <> "\n"
      (named, reading) <- allocated (\p -> let s = readSettings p in length (show s :: [Char]) `seq` map (\c -> (c.name, c.was)) s.categories) page
      (_, parsing) <- allocated (\p -> either (const 0) (\bs -> length (show bs :: [Char])) (parseMarkdown p)) page
      putStrLn ("parsing allocates " <> show (parsing `div` (1024 * 1024)) <> " MiB, reading the settings " <> show (reading `div` (1024 * 1024)) <> " MiB" :: Text)
      named `shouldBe` [("Meals", ["name " <> show k | k <- [1 .. groups]])]
      reading `shouldSatisfy` (< 3 * parsing)
    it "reads several former names, and finds a category by any of its names without case" $ do
      let s = readSettings "{.budget}\n- Categories:\n  - meals (was food) (was Groceries)\n  - home\n"
      s.categories `shouldBe` [Category "meals" ["food", "Groceries"], Category "home" []]
      fmap (\c -> c.name) (categoryOf s "groceries") `shouldBe` Just "meals"
      fmap (\c -> c.name) (categoryOf s " MEALS ") `shouldBe` Just "meals"
      categoryOf s "pets" `shouldBe` Nothing
    prop "is total" $ \s -> let settings = readSettings (T.pack s) in length (show settings :: [Char]) > 0
    prop "is total on settings lists cut and mangled" $
      forAll (genSettings >>= settingsPage >>= mangled) $
        \page -> length (show (readSettings page) :: [Char]) > 0
    prop "reads each item as written, in a page with other lists (property 10)" $
      forAll genSettings $ \settings -> forAll (settingsPage settings) $ \page ->
        readSettings page === settings

  describe "a month's page (readMonth)" $ do
    let month = monthOf defaultSettings {currency = pln, settlement = True} designMonth
        rowAt i = fromMaybe (panic "no row") (atMay month.rows i)
    it "reads the design's page: six rows, the third equal to the second" $ do
      map (\r -> (r.line, r.occurrence, r.copies)) month.rows `shouldBe` [(3, 0, 1), (4, 0, 2), (5, 1, 2), (6, 0, 1), (7, 0, 1), (8, 0, 1)]
      map (fmap plain . (\r -> r.reading)) month.rows
        `shouldBe` map
          Right
          [ Expense (nov 1) "home" 210000 (Login "ania") "Rent for [November](https://example.org/rent)" []
          , Expense (nov 3) "food" 4250 (Login "bartek") "Groceries at the market" []
          , Expense (nov 3) "food" 4250 (Login "bartek") "Groceries at the market" []
          , Expense (nov 4) "transport" (-500) Unknown "Refund: bus ticket | wrong zone" []
          , Expense (nov 7) "pets" 18000 (Named "Mama") "Vet: vaccination for **Burek**" []
          , Expense (nov 11) "food" 1230 (Login "ania") "written by hand" []
          ]
      month.table `shouldBe` Just TablePlace {firstLine = 1, lastLine = 8, columns = [DayColumn, CategoryColumn, AmountColumn, PaidByColumn, NoteColumn]}
      month.outside `shouldBe` []
    it "keeps the note's Markdown as the parser reads it" $
      fmap (\e -> e.noteInlines) (rowAt 4).reading `shouldBe` Right [Str "Vet: vaccination for ", Strong [Str "Burek"]]
    it "says why a row cannot be read, and reads a row of another category" $ do
      let rowsOf t = map (\r -> r.reading) (monthOf defaultSettings ("| Date | Amount | Category |\n|---|---|---|\n" <> t)).rows
      rowsOf "| 2026-12-01 | 1 | food |\n| Monday | 1 | food |\n| 31 | 1 | food |\n| 2 | 1 |  |\n| 2 | 1,2,3 | food |\n"
        `shouldBe` [Left (NotInMonth (Just (fromGregorian 2026 12 1))), Left (NotADay (Just "Monday")), Left (NotADay (Just "31")), Left NoCategory, Left (NotAnAmount (Just "1,2,3"))]
      fmap (\e -> (e.category, e.payer, e.note)) <$> rowsOf "| 2 | 1 | Gifts |\n" `shouldBe` [Right ("Gifts", Unknown, "")]
      rowProblemText november (NotADay (Just "Monday")) `shouldBe` "\"Monday\" is not a day of November 2026."
    it "quotes a cell in why a row cannot be read only when the cell is plain text" $ do
      let rowsOf t = map (\r -> r.reading) (monthOf defaultSettings ("| Date | Amount | Category |\n|---|---|---|\n" <> t)).rows
      rowsOf "| **Monday** | 1 | food |\n| \\|\\|Monday\\|\\| | 1 | food |\n| <template>x</template>2 | 1 | food |\n| \\|\\|2026-12-01\\|\\| | 1 | food |\n| 2 | `abc` | food |\n| 2 | \\|\\|abc\\|\\| | food |\n"
        `shouldBe` [Left (NotADay (Just "Monday")), Left (NotADay Nothing), Left (NotADay Nothing), Left (NotInMonth Nothing), Left (NotAnAmount (Just "abc")), Left (NotAnAmount Nothing)]
      map (rowProblemText november) [NotADay Nothing, NotInMonth Nothing, NotAnAmount Nothing]
        `shouldBe` ["The day's cell is not a day of November 2026.", "The day's cell names a day of another month than November 2026.", "The amount's cell is not an amount."]
    it "reports the lines of a table cut off by a blank line, and finds the table after another table" $ do
      let page = "| Name | Value |\n|---|---|\n| x | 1 |\n\n| Day | Category | Amount |\n|---|---|---|\n| 1 | food | 2 |\n\n| 2 | food | 3 |\n| 3 | food | 4 |\n"
          m = monthOf defaultSettings page
      map (\r -> r.line) m.rows `shouldBe` [7]
      m.outside `shouldBe` [(9, "| 2 | food | 3 |"), (10, "| 3 | food | 4 |")]
    it "reads the first expenses table, and reports each body line of a later one, whatever its cells" $ do
      let page =
            T.unlines
              [ "| Day | Category | Amount |"
              , "|---|---|---|"
              , "| 1 | food | 2 |"
              , ""
              , "| Date | Amount | Category | Note |"
              , "|---|---|---|---|"
              , "| 2 | 3 | food | x |"
              , "| 4 |"
              , ""
              , "| Name | Value | More |"
              , "|---|---|---|"
              , "| x | 1 | 2 |"
              , ""
              , "| day | AMOUNT | category |"
              , "|---|---|---|"
              ]
          m = monthOf defaultSettings page
      map (\r -> r.line) m.rows `shouldBe` [3]
      fmap (\p -> (p.firstLine, p.lastLine)) m.table `shouldBe` Just (1, 3)
      m.outside `shouldBe` [(7, "| 2 | 3 | food | x |"), (8, "| 4 |")]
      appendExpense defaultSettings november (Expense (nov 5) "food" 100 Unknown "" []) (Just page)
        `shouldBe` Right (T.unlines (take 3 (T.lines page) <> ["| 2026-11-05 | food | 1.00 |"] <> drop 3 (T.lines page)))
    it "reports a line cut off from the table that has a cell's pipe, though it does not start with one" $
      (monthOf defaultSettings "| Day | Category | Amount |\n|---|---|---|\n| 1 | food | 2 |\n\n2 | food | 3\nNo pipe here, or an escaped \\| one.\n").outside
        `shouldBe` [(5, "2 | food | 3")]
    it "reports every line cut into three cells or more outside the tables and the fences, in any block" $ do
      let page =
            T.unlines
              [ "| Day | Category | Amount |"
              , "|---|---|---|"
              , "| 1 | food | 2 |"
              , ""
              , "    2 | food | 3"
              , ""
              , "> q"
              , "3 | food | 4"
              , ""
              , "- i"
              , "4 | food | 5"
              , ""
              , "# 5 | food | 6"
              , ""
              , "<div>"
              , "6 | food | 7"
              , "</div>"
              , ""
              , "```"
              , "7 | food | 8"
              , "```"
              , ""
              , "| Name | Value | More |"
              , "|---|---|---|"
              , "| x | 1 | 2 |"
              , ""
              , "One | pipe."
              , "Two | pipes | here."
              ]
      map fst (monthOf defaultSettings page).outside `shouldBe` [5, 8, 11, 13, 16, 28]
    it "reads a cell that Markdown reads as nothing, as a note or in another column" $ do
      let rowsOf t = map (fmap plain . (\r -> r.reading)) (monthOf defaultSettings ("| Day | Category | Amount | Note | Extra |\n|---|---|---|---|---|\n" <> t)).rows
      rowsOf "| 1 | food | 2 | {#tag} | {#x} |\n" `shouldBe` [Right (Expense (nov 1) "food" 200 Unknown "{#tag}" [])]
    it "cuts a row's note where the parser cuts the row: four spaces before its first pipe make an empty first cell" $ do
      let rowsOf t = map (fmap plain . (\r -> r.reading)) (monthOf defaultSettings ("| Extra | Day | Category | Amount | Note |\n|---|---|---|---|---|\n" <> t)).rows
      rowsOf "    | 1 | food | 2 | memo |\n" `shouldBe` [Right (Expense (nov 1) "food" 200 Unknown "memo" [])]
      rowsOf "\t| 1 | food | 2 | memo |\n" `shouldBe` [Right (Expense (nov 1) "food" 200 Unknown "memo" [])]
      rowsOf "   | x | 1 | food | 2 | memo |\n" `shouldBe` [Right (Expense (nov 1) "food" 200 Unknown "memo" [])]
      rowsOf "x | 1 | food | 2 | memo\n" `shouldBe` [Right (Expense (nov 1) "food" 200 Unknown "memo" [])]
      rowsOf "| x | 1 | food | 2 | \x00A0memo\x00A0 |\n" `shouldBe` [Right (Expense (nov 1) "food" 200 Unknown "\x00A0memo\x00A0" [])]
    it "reads no table in a fence, and refuses a page over the cap" $ do
      (monthOf defaultSettings "```\n| Day | Category | Amount |\n|---|---|---|\n```\n").table `shouldBe` Nothing
      readMonth defaultSettings november (T.replicate (longestMonth + 1) "x") `shouldSatisfy` isLeft
    prop "agrees with the parser (property 6)" $
      coverage . forAll genPage $ \shape ->
        let m = readMonth defaultSettings november shape.text
            got f = either (const False) f m
            columnCount = maybe 0 (\(_, names, _) -> length names) (parserTable shape.text)
            tablesBefore = case parserTable shape.text of
              Just ((a, _), _, _) -> length [() | (Just (b, _), Table {}) <- spans shape.text, b < a]
              Nothing -> 0
         in cover 50 (got (\x -> isJust x.table)) "a table"
              . cover 10 (got (\x -> isNothing x.table)) "no table"
              . cover 3 (tablesBefore > 0) "another table before the expenses table"
              . cover 5 (length (parserTables shape.text) > 1) "a second expenses table"
              . cover 5 ("| 1 | food | 2 |" `T.isInfixOf` shape.text) "a fence holding a table"
              . cover 10 (not (T.null shape.text) && not (any (`T.isSuffixOf` shape.text) ["\n", "\r"])) "a last line without an ending"
              . cover 5 (got (any (\r -> length (T.splitOn " | " r.source) /= columnCount) . (\x -> x.rows))) "a row with too few or too many cells"
              . cover 10 (got (any (\r -> not ("| " `T.isPrefixOf` r.source && " |" `T.isSuffixOf` r.source)) . (\x -> x.rows))) "a row indented, or without its outer pipes"
              . cover 2 (got (any (\r -> either (const False) (\e -> not (T.null e.note)) r.reading && not ("| " `T.isPrefixOf` r.source)) . (\x -> x.rows))) "a note in such a row"
              . cover 20 (got (any (isLeft . (\r -> r.reading)) . (\x -> x.rows))) "an unreadable row"
              . cover 20 (got (any (\r -> r.occurrence > 0) . (\x -> x.rows))) "equal rows"
              . cover 5 (got (any (\r -> either (const False) (\e -> "|" `T.isInfixOf` e.note) r.reading) . (\x -> x.rows))) "a pipe in a note"
              . cover 20 (got (not . null . (\x -> x.outside))) "lines outside the table"
              . cover 10 ("\r" `T.isInfixOf` shape.text) "carriage returns"
              $ agreesWithParser defaultSettings shape.text

  describe "an append (appendExpense)" $ do
    let settings = readSettings designSheet
        expense = Expense (nov 20) "food" 1999 (Login "ania") "Bread | butter" []
    it "adds one line after the table's last row" $
      appendExpense settings november expense (Just designMonth)
        `shouldBe` Right (designMonth <> "| 2026-11-20 | food | 19.99 | @ania | Bread \\| butter |\n")
    it "adds the row before a paragraph right after the table, with the line's own ending" $
      appendExpense settings november expense (Just "| Day | Category | Amount | Paid by | Note |\r\n|---|---|--:|---|---|\r\nAfter.\r\n")
        `shouldBe` Right "| Day | Category | Amount | Paid by | Note |\r\n|---|---|--:|---|---|\r\n| 2026-11-20 | food | 19.99 | @ania | Bread \\| butter |\r\nAfter.\r\n"
    it "makes the whole text for a month with no page, the Paid by column empty while settlement is off" $
      appendExpense defaultSettings november expense Nothing
        `shouldBe` Right "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2026-11-20 | food | 19.99 |  | Bread \\| butter |\n"
    it "makes a table at the end of a page without one, after a blank line" $
      appendExpense settings november expense (Just "Intro")
        `shouldBe` Right "Intro\n\n| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2026-11-20 | food | 19.99 | @ania | Bread \\| butter |\n"
    it "follows a table's own columns, with empty cells for those it does not fill" $
      appendExpense defaultSettings november expense {payer = Unknown} (Just "| Amount | Extra | Note | Date | Category |\n|---|---|---|---|---|\n")
        `shouldBe` Right "| Amount | Extra | Note | Date | Category |\n|---|---|---|---|---|\n| 19.99 |  | Bread \\| butter | 2026-11-20 | food |\n"
    it "refuses rather than lose a payer or a note, or guess" $ do
      let bare = Just "| Day | Category | Amount |\n|---|---|---|\n"
      appendExpense settings november expense bare `shouldBe` Left NoPaidByColumn
      appendExpense defaultSettings november expense bare `shouldBe` Left NoNoteColumn
      appendExpense defaultSettings november expense {note = ""} bare `shouldBe` Right "| Day | Category | Amount |\n|---|---|---|\n| 2026-11-20 | food | 19.99 |\n"
      appendExpense settings november expense {day = fromGregorian 2026 12 1} Nothing `shouldBe` Left (DayNotInMonth (fromGregorian 2026 12 1))
      appendExpense settings november expense {amount = largestAmount + 1} Nothing `shouldBe` Left AmountTooLarge
      appendExpense settings november expense {category = " "} Nothing `shouldBe` Left CategoryMissing
      appendExpense settings november expense {payer = Named "@ania"} Nothing `shouldBe` Left (NotWritable "payer")
      -- The parser reads text in Unicode's composed form.
      appendExpense settings november expense {category = "cafe\x301"} Nothing `shouldBe` Left (NotWritable "category")
      appendExpense settings november expense (Just "Intro\n\n```\nopen fence\n") `shouldBe` Left NoPlaceForTable
      appendExpense settings november expense (Just "## [[!spoiler]] Hidden\n") `shouldBe` Left NoPlaceForTable
      appendExpense settings november expense (Just (T.replicate longestMonth "x")) `shouldBe` Left PageTooLong
    it "writes a category and a name with Markdown's punctuation as their text" $ do
      let starred = readSettings "{.budget}\n- Settlement: on\n- Categories:\n  - \\*food\\*\n"
      map (\c -> c.name) starred.categories `shouldBe` ["*food*"]
      let written = appendExpense starred november expense {category = "*food*", payer = Named "Jan_K [x](y) `c` :tada:"} Nothing
      fmap (\t -> map (fmap (\e -> (e.category, e.payer)) . (\r -> r.reading)) (monthOf starred t).rows) written
        `shouldBe` Right [Right ("*food*", Named "Jan_K [x](y) `c` :tada:")]
    it "refuses a category or a name that would hold a mention, which would tell that user" $ do
      appendExpense settings november expense {category = "Gifts for @ada"} Nothing `shouldBe` Left (NotWritable "category")
      appendExpense settings november expense {payer = Named "Ada (@ada)"} Nothing `shouldBe` Left (NotWritable "payer")
      -- Logins that cannot be mentioned, which the writer writes as names.
      appendExpense settings november expense {payer = Login "x @ada"} Nothing `shouldBe` Left (NotWritable "payer")
      appendExpense settings november expense {payer = Login "@ada"} Nothing `shouldBe` Left (NotWritable "payer")
    it "writes an at-sign that mentions nobody as text" $
      fmap (\t -> map (fmap (\e -> (e.category, e.payer)) . (\r -> r.reading)) (monthOf settings t).rows) (appendExpense settings november expense {category = "ann@example.org", payer = Login "ann@example.org"} Nothing)
        `shouldBe` Right [Right ("ann@example.org", Named "ann@example.org")]
    it "keeps a blank line before a new table after a last line that ends in a carriage return" $
      fmap (\t -> (T.take 12 t, map (\r -> r.line) (monthOf settings t).rows)) (appendExpense settings november expense (Just "Intro\nLast\r"))
        `shouldBe` Right ("Intro\nLast\r\r", [6])
    it "takes a line of no-break spaces for no blank line, as Markdown does" $
      fmap (\t -> map (\r -> r.line) (monthOf settings t).rows) (appendExpense settings november expense (Just "Intro\n\x00A0\n"))
        `shouldBe` Right [6]
    it "writes a year of fewer than four digits with four" $ do
      let early = Time.YearMonth 5 11
          written = appendExpense settings early expense {day = fromGregorian 5 11 3} Nothing
      written `shouldSatisfy` either (const False) ("| 0005-11-03 |" `T.isInfixOf`)
      fmap (\t -> map (fmap (\e -> e.day) . (\r -> r.reading)) (either (panic . toS) identity (readMonth settings early t)).rows) written
        `shouldBe` Right [Right (fromGregorian 5 11 3)]
    it "writes a login that cannot be mentioned as plain text, read back as a name" $
      fmap (\t -> map (fmap (\e -> e.payer) . (\r -> r.reading)) (monthOf settings t).rows) (appendExpense settings november expense {payer = Login "github:12 Ann"} Nothing)
        `shouldBe` Right [Right (Named "github:12 Ann")]
    prop "reads back as the expense written (property 1)" $
      coverage . forAll genSettings $ \s -> forAll (genExpense s) $ \e ->
        let wanted = plain (writtenExpense s e)
            result = appendExpense s november e Nothing
         in cover 10 ("|" `T.isInfixOf` e.note) "a pipe in the note"
              . cover 10 ("\\" `T.isInfixOf` e.note) "a backslash in the note"
              . cover 1 (s.settlement && isLogin e.payer && isNamed wanted.payer) "a login written as a name"
              . cover 20 (e.amount < 0) "a refund"
              . cover 2 (mentioning wanted.category || mentioningPayer wanted.payer) "a name that holds a mention"
              $ case result of
                Left (NotWritable "category") | mentioning wanted.category -> property True
                Left (NotWritable "payer") | mentioningPayer wanted.payer -> property True
                Left err -> counterexample (show err) False
                Right t ->
                  map (fmap plain . (\r -> r.reading)) (monthOf s t).rows === [Right wanted]
                    .&&. noMentionWritten wanted.payer t
    prop "changes no byte but its own, reads back, and keeps the unreadable rows (properties 2, 3, 5, 7)" $
      coverage . forAll genSettings $ \s -> forAll genPage $ \shape -> forAll (genExpense s) $ \e ->
        let result = appendExpense s november e (Just shape.text)
            wanted = writtenExpense s e
            mustWrite =
              not (shape.hasTable && s.settlement && not shape.paidBy)
                && not (shape.hasTable && not (T.null wanted.note) && not shape.noteColumn)
                && not (not shape.hasTable && shape.trap)
                && not (mentioning wanted.category || mentioningPayer wanted.payer)
            unreadable = either (const False) (any (isLeft . (\r -> r.reading)) . (\m -> m.rows)) (readMonth s november shape.text)
         in cover 50 (isRight result) "written"
              . cover 5 (isLeft result) "refused"
              . cover 10 (isRight result && unreadable) "written beside an unreadable row"
              . cover 10 (isRight result && not shape.hasTable) "a new table"
              . cover 2 (shape.trap && not shape.hasTable) "a page that would hold a new table"
              $ case result of
                Left err -> counterexample ("refused: " <> show err) (not mustWrite && err /= NotOnlyTheRow)
                Right written -> appendChecks s e shape.text written .&&. noMentionWritten wanted.payer written

  describe "a correction (replaceRow) and a delete (deleteRow)" $ do
    let settings = readSettings designSheet
        expense = Expense (nov 20) "food" 1999 (Login "ania") "Bread | butter" []
        designLines = T.lines designMonth
        withLine n l = T.unlines (take (n - 1) designLines <> maybe [] pure l <> drop n designLines)
        twin = RowKey {source = "| 2026-11-03 | food | 42.50 | @bartek | Groceries at the market |", occurrence = 1, copies = 2}
    it "replaces the second of two equal rows, and no other line" $
      replaceRow settings november twin expense designMonth
        `shouldBe` Right (withLine 5 (Just "| 2026-11-20 | food | 19.99 | @ania | Bread \\| butter |"))
    it "deletes the first of two equal rows, and no other line" $
      deleteRow settings november (RowKey twin.source 0 twin.copies) designMonth `shouldBe` Right (withLine 4 Nothing)
    it "refuses a key whose line is gone, or has fewer equal rows than it says, and a row that cannot be read" $ do
      replaceRow settings november (RowKey twin.source 2 twin.copies) expense designMonth `shouldBe` Left RowGone
      deleteRow settings november (RowKey "| 2026-11-03 | food | 42.50 | @bartek | Groceries |" 1 2) designMonth `shouldBe` Left RowGone
      deleteRow settings november twin "Notes, and no table.\n" `shouldBe` Left RowGone
      -- Read under no currency, a code after the amount is no amount.
      let coded = "| Day | Category | Amount |\n|---|---|---|\n| 2 | food | 42,50 PLN |\n"
      deleteRow defaultSettings november (RowKey "| 2 | food | 42,50 PLN |" 0 1) coded `shouldBe` Left RowUnreadable
      replaceRow defaultSettings november (RowKey "| 2 | food | 42,50 PLN |" 0 1) expense {payer = Unknown, note = ""} coded `shouldBe` Left RowUnreadable
      deleteRow (readSettings designSheet) november (RowKey "| 2 | food | 42,50 PLN |" 0 1) coded `shouldBe` Right "| Day | Category | Amount |\n|---|---|---|\n"
    it "refuses a day of another month: that is a delete and an add" $
      replaceRow settings november twin expense {day = fromGregorian 2026 12 1} designMonth `shouldBe` Left (DayNotInMonth (fromGregorian 2026 12 1))
    it "keeps a line's own ending, a last line without one, and carriage returns elsewhere" $ do
      let page = "| Day | Category | Amount | Note |\r\n|---|---|---|---|\r\n| 1 | food | 2 | a |\r\n| 1 | food | 2 | a |"
          key = RowKey "| 1 | food | 2 | a |" 1 2
      replaceRow defaultSettings november key expense {payer = Unknown} page
        `shouldBe` Right "| Day | Category | Amount | Note |\r\n|---|---|---|---|\r\n| 1 | food | 2 | a |\r\n| 2026-11-20 | food | 19.99 | Bread \\| butter |"
      deleteRow defaultSettings november key page `shouldBe` Right "| Day | Category | Amount | Note |\r\n|---|---|---|---|\r\n| 1 | food | 2 | a |\r\n"
      deleteRow defaultSettings november (RowKey key.source 0 key.copies) page `shouldBe` Right "| Day | Category | Amount | Note |\r\n|---|---|---|---|\r\n| 1 | food | 2 | a |"
    it "keeps the cells of a column it does not fill, and writes the payer given while settlement is off" $
      replaceRow defaultSettings november (RowKey "| 3 | kept \\| text | food | 1 | @ania |" 0 1) expense {note = ""} "| Day | Extra | Category | Amount | Paid by |\n|---|---|---|---|---|\n| 3 | kept \\| text | food | 1 | @ania |\n"
        `shouldBe` Right "| Day | Extra | Category | Amount | Paid by |\n|---|---|---|---|---|\n| 2026-11-20 | kept \\| text | food | 19.99 | @ania |\n"
    it "refuses rather than lose a payer or a note, or write a mention" $ do
      let bare = "| Day | Category | Amount |\n|---|---|---|\n| 3 | food | 1 |\n"
          key = RowKey "| 3 | food | 1 |" 0 1
      replaceRow settings november key expense bare `shouldBe` Left NoPaidByColumn
      replaceRow settings november key expense {payer = Unknown} bare `shouldBe` Left NoNoteColumn
      replaceRow settings november key expense {payer = Unknown, note = ""} bare `shouldBe` Right "| Day | Category | Amount |\n|---|---|---|\n| 2026-11-20 | food | 19.99 |\n"
      replaceRow settings november twin expense {category = "Gifts for @ada"} designMonth `shouldBe` Left (NotWritable "category")
      replaceRow settings november twin expense {payer = Named "Ada (@ada)"} designMonth `shouldBe` Left (NotWritable "payer")
    it "refuses the second of two readers who each delete or correct the first of two equal rows, and keeps the row left" $ do
      let first' = (RowKey twin.source 0 twin.copies)
          deleted = either (panic . show) identity (deleteRow settings november first' designMonth)
          corrected = either (panic . show) identity (replaceRow settings november first' expense designMonth)
      deleteRow settings november first' deleted `shouldBe` Left RowGone
      replaceRow settings november first' expense deleted `shouldBe` Left RowGone
      deleteRow settings november first' corrected `shouldBe` Left RowGone
      replaceRow settings november first' expense corrected `shouldBe` Left RowGone
      -- The row left is named by a key from a read of the page as it is.
      deleteRow settings november (RowKey twin.source 0 1) deleted `shouldBe` Right (T.unlines (take 3 designLines <> drop 5 designLines))
      -- An equal row added since the read refuses the key too.
      let added = either (panic . show) identity (appendExpense settings november (Expense (nov 3) "food" 4250 (Login "bartek") "Groceries at the market" []) (Just designMonth))
      deleteRow settings november first' added `shouldBe` Left RowGone
    it "adds a row equal to rows the table has, though their count of equal rows changes" $
      appendExpense settings november (Expense (nov 3) "food" 4250 (Login "bartek") "Groceries at the market" []) (Just designMonth)
        `shouldBe` Right (designMonth <> "| 2026-11-03 | food | 42.50 | @bartek | Groceries at the market |\n")
    it "gives the page back as it is when no field changed, a row written compactly included, and joins the row again when one did" $ do
      let compact = "| Day | Category | Amount |\n|---|---|---|\n| 2|food|12.30|\n"
          key = RowKey "| 2|food|12.30|" 0 1
          kept = Expense (nov 2) "food" 1230 Unknown "" []
      replaceRow defaultSettings november key kept compact `shouldBe` Right compact
      replaceRow defaultSettings november key kept {amount = 1240} compact `shouldBe` Right "| Day | Category | Amount |\n|---|---|---|\n| 2 | food | 12.40 |\n"
    it "changes only the amount's cell when only the amount changed: code, formatting, a link and a cell after the header's columns stay" $ do
      let page =
            T.unlines
              [ "| Day | Category | Amount | Paid by | Note |"
              , "|---|---|--:|---|---|"
              , "| 3 | *food* | 12,30 | `@ada` | **Bread** from [the market](https://example.org/m) | receipt 17 |"
              ]
          row = fromMaybe (panic "no row") (head (monthOf settings page).rows)
          was = either (panic . show) identity row.reading
      was.payer `shouldBe` Named "@ada"
      replaceRow settings november (rowKey row) was {amount = 1500} page
        `shouldBe` Right (T.replace "| 12,30 |" "| 15.00 |" page)
      -- The payer written anew as the name it reads as would be a
      -- mention, which is refused.
      replaceRow settings november (rowKey row) was {amount = 1500, payer = Named "@ada "} page `shouldBe` Right (T.replace "| 12,30 |" "| 15.00 |" page)
      replaceRow settings november (rowKey row) was {payer = Named "@ana"} page `shouldBe` Left (NotWritable "payer")
    prop "replaces its own row only, and reads back (the key's row, every other line byte for byte)" $
      coverage . forAll genSettings $ \s -> forAll (genPage `suchThat` withRows s) $ \shape -> forAll (genExpense s) $ \e -> forAll (genKeyed (monthOf s shape.text)) $ \(target, key) ->
        let result = replaceRow s november key e shape.text
            columns = maybe [] (\p -> p.columns) (monthOf s shape.text).table
            mayRefuse err = maybe False (\r -> either (const False) (\was -> correctionMayRefuse s columns e was err) r.reading) target
            unreadableBeside = any (\r -> isLeft r.reading && Just r /= target) (monthOf s shape.text).rows
         in cover 30 (isRight result) "written"
              . cover 5 (isNothing target) "a key no row has"
              . cover 1 (isNothing target && any (\r -> r.source == key.source && r.occurrence == key.occurrence) (monthOf s shape.text).rows) "a row's line and place with another count of equal rows"
              . cover 2 (maybe False (isLeft . (\r -> r.reading)) target) "a row that cannot be read"
              . cover 2 (isRight result && maybe False (\r -> r.occurrence > 0) target) "the second or a later of equal rows"
              . cover 5 (isRight result && any (\r -> r.occurrence > 0 && Just r /= target) (monthOf s shape.text).rows) "beside equal rows"
              . cover 10 (isRight result && unreadableBeside) "beside a row that cannot be read"
              . cover 10 (isRight result && "\r" `T.isInfixOf` shape.text) "carriage returns"
              . cover 3 (isRight result && "Extra" `T.isInfixOf` shape.text) "a column not filled"
              $ case (target, result) of
                (Nothing, _) -> result === Left RowGone
                (Just r, _) | isLeft r.reading -> result === Left RowUnreadable
                (Just _, Left err) -> counterexample ("refused: " <> show err) (mayRefuse err)
                (Just r, Right written) -> replaceChecks s e shape.text r written
    prop "deletes its own row only (the key's row, every other line byte for byte)" $
      coverage . forAll genSettings $ \s -> forAll (genPage `suchThat` withRows s) $ \shape -> forAll (genKeyed (monthOf s shape.text)) $ \(target, key) ->
        let result = deleteRow s november key shape.text
         in cover 30 (isRight result) "deleted"
              . cover 5 (isNothing target) "a key no row has"
              . cover 2 (maybe False (isLeft . (\r -> r.reading)) target) "a row that cannot be read"
              . cover 2 (isRight result && maybe False (\r -> r.occurrence > 0) target) "the second or a later of equal rows"
              . cover 2 (isRight result && maybe False (\r -> any (\q -> q.source == r.source && q.occurrence > r.occurrence) (monthOf s shape.text).rows) target) "the first of equal rows"
              . cover 10 (isRight result && "\r" `T.isInfixOf` shape.text) "carriage returns"
              $ case (target, result) of
                (Nothing, _) -> result === Left RowGone
                (Just r, _) | isLeft r.reading -> result === Left RowUnreadable
                (Just _, Left err) -> counterexample ("refused: " <> show err) False
                (Just r, Right written) -> deleteChecks s shape.text r written
    prop "keeps each cell whose field a correction leaves, as written, and the cells after the header's columns" $
      coverage . forAll genSettings $ \s -> forAll (genPage `suchThat` withRows s) $ \shape ->
        let m = monthOf s shape.text
            columns = maybe [] (\p -> p.columns) m.table
         in forAll (elements [(r, was) | r <- m.rows, Right was <- [r.reading]]) $ \(r, was) -> forAll (genCorrection s was) $ \e ->
              let result = replaceRow s november (rowKey r) e shape.text
                  kept = keptBy s e was
               in cover 30 (isRight result) "written"
                    . cover 10 (isRight result && all kept columns) "nothing changed"
                    . cover 10 (isRight result && length (filter (not . kept) columns) == 1) "one field changed"
                    . cover 5 (isRight result && length (sourceCells r.source) > length columns) "cells after the header's columns"
                    . cover 5 (isRight result && kept PaidByColumn && PaidByColumn `elem` columns && was.payer /= Unknown) "a payer kept"
                    $ case result of
                      Left err -> counterexample ("refused: " <> show err) (correctionMayRefuse s columns e was err)
                      Right written -> replaceChecks s e shape.text r written
  where
    isLogin = \case
      Login _ -> True
      _ -> False
    isNamed = \case
      Named _ -> True
      _ -> False

-- | A text with a few cuts and insertions of the characters a settings
-- list is made of.
mangled :: Text -> Gen Text
mangled text = foldM (\t _ -> change t) text [1 .. 4 :: Int]
  where
    change t = do
      at <- choose (0, T.length t)
      oneof
        [ (\n -> T.take at t <> T.drop (at + n) t) <$> choose (1, 6)
        , (\c -> T.take at t <> T.singleton c <> T.drop at t) <$> elements ":()-\n {}.[]!/budgetwas"
        ]

-- | A page that holds these settings as a {.budget} list, its items in
-- any order and the names in any case, tight or loose, among other text
-- and other lists.
settingsPage :: Settings -> Gen Text
settingsPage settings = do
  currencyItem <- case settings.currency of
    Just c -> pure [currencyCode c]
    Nothing -> elements [[], ["none"]]
  settlementItem <- if settings.settlement then elements [["on"], ["On"]] else elements [[], ["off"]]
  let categoryLine c = T.unwords (c.name : ["(was " <> w <> ")" | w <- c.was])
      items =
        [("Currency", v) | v <- currencyItem]
          <> [("Settlement", v) | v <- settlementItem]
  keyCase <- elements [identity, T.toLower, T.toUpper]
  loose <- arbitrary
  ordered <- shuffle (Left () : map Right items)
  mark <- elements [["{.budget}"], ["[[!div]]{.budget}"]]
  let gap = if loose then [""] else []
      itemLines = \case
        Right (k, v) -> ["- " <> keyCase k <> ": " <> v]
        Left () -> ("- " <> keyCase "Categories" <> ":") : gap <> ["  - " <> categoryLine c | c <- settings.categories]
      listLines = intercalate gap (map itemLines ordered)
      close = if mark == ["{.budget}"] then [] else ["[[/div]]"]
  pure (T.unlines (["Our expenses.", "", "- Currency: XYZ", "- Settlement: on", ""] <> mark <> listLines <> close <> ["", "{.day}", "- Settlement: off"]))
