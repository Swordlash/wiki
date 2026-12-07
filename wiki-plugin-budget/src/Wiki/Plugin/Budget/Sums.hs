-- | What a budget's sheet shows of its months (WP5.142 of docs/PLAN.md):
-- the period a view covers and the months in it, the sums of the
-- expenses read in that period, and the order the expenses are listed in.
--
-- A sheet is a page of the kind "budget", and its months are the pages
-- directly under it titled with a month ('monthOfTitle'), each holding a
-- table of expenses ("Wiki.Plugin.Budget.Format"). The sheet shows one period at a
-- time: the week, the month or the year of a day ('periodOf'). It reads
-- the pages of the months the period covers ('monthsOf'), so a week from
-- Monday 28 December 2026 to Sunday 3 January 2027 reads two months.
--
-- Everything here is pure: the sheet's surface
-- ("Wiki.Plugin.Budget.Surface") calls it as it renders.
module Wiki.Plugin.Budget.Sums
  ( -- * Periods
    View (..)
  , Period (..)
  , periodOf
  , inPeriod
  , monthsOf
  , monthOfTitle
  , monthTitle

    -- * Sums
  , Stretch (..)
  , stretchesOf
  , stretchOf
  , Sums (..)
  , CategorySum (..)
  , sums

    -- * Order
  , SortBy (..)
  , sortedBy
  )
where

import Data.List (findIndex)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (Day, DayOfWeek (..), addDays, fromGregorian, toGregorian)
import Data.Time.Calendar (DayPeriod (..), weekFirstDay)
import Data.Time.Calendar.Month qualified as Time
import Protolude
import Wiki.Plugin.Budget.Format (Category (..), Expense (..), RowProblem, Settings (..), YearMonth, categoryOf)

----------------------------------------------------------------------
-- Periods

-- | 'View' is how much of the calendar the sheet shows at once: a week,
-- from Monday to Sunday; a month; or a year, from January to December.
data View = WeekView | MonthView | YearView
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 'Period' is the stretch of days a view shows: its view, its first day
-- and its last day, both shown.
data Period = Period
  { view :: View
  , firstDay :: Day
  , lastDay :: Day
  }
  deriving stock (Eq, Show)

-- | The period a view shows around a day: the week from the Monday on or
-- before the day to the Sunday after it, the whole month of the day, or
-- the whole year of the day. A view always shows the whole of its period,
-- so an expense dated later in it (rent written ahead) is shown too.
periodOf :: View -> Day -> Period
periodOf view d = case view of
  WeekView -> let monday = weekFirstDay Monday d in Period {view, firstDay = monday, lastDay = addDays 6 monday}
  MonthView -> let m = dayPeriod d :: YearMonth in Period {view, firstDay = periodFirstDay m, lastDay = periodLastDay m}
  YearView -> let (y, _, _) = toGregorian d in Period {view, firstDay = fromGregorian y 1 1, lastDay = fromGregorian y 12 31}

-- | Whether a day is in a period.
inPeriod :: Period -> Day -> Bool
inPeriod p d = p.firstDay <= d && d <= p.lastDay

-- | The months a period has days of, in order: one or two for a week,
-- one for a month, twelve for a year. The sheet reads the pages of these
-- months, and no other.
monthsOf :: Period -> [YearMonth]
monthsOf p = [dayPeriod p.firstDay .. dayPeriod p.lastDay]

-- | The month a page's title names, when the title is exactly a month,
-- @2026-11@, with white space around it allowed: four digits, a hyphen
-- and two digits from 01 to 12. A title with any other text in it names
-- no month, so a day's page (@2026-11-27@) is not a month's.
monthOfTitle :: Text -> Maybe YearMonth
monthOfTitle title = do
  let t = T.strip title
  guard (T.length t == 7 && T.index t 4 == '-')
  let (y, m) = (T.take 4 t, T.drop 5 t)
  guard (T.all isDigit y && T.all isDigit m)
  year <- readMaybe y
  month <- readMaybe m
  guard (month >= 1 && month <= 12)
  pure (Time.YearMonth year month)

-- | The title of a month's page, as 'monthOfTitle' reads it: @2026-11@.
-- The year has four digits, with zeros in front below 1000 (@0999-12@),
-- since 'monthOfTitle' reads only four. A year after 9999 has five, and
-- names no month.
monthTitle :: YearMonth -> Text
monthTitle (Time.YearMonth y m) = T.justifyRight 4 '0' (show y) <> "-" <> T.justifyRight 2 '0' (show m)

----------------------------------------------------------------------
-- Sums

-- | 'Stretch' is a part of a period that the summary sums apart: a day of
-- a week, a week of a month (Monday to Sunday, cut at the month's ends),
-- or a month of a year. Its first and last day are both in it.
data Stretch = Stretch
  { firstDay :: Day
  , lastDay :: Day
  }
  deriving stock (Eq, Ord, Show)

-- | The stretches of a period, in order: they follow each other with no
-- day between them, and together they are the period.
stretchesOf :: Period -> [Stretch]
stretchesOf p = go p.firstDay
  where
    go d
      | d > p.lastDay = []
      | otherwise = let s = stretchOf p d in s : go (addDays 1 s.lastDay)

-- | The stretch of a period a day of it is in.
stretchOf :: Period -> Day -> Stretch
stretchOf p d = case p.view of
  WeekView -> Stretch d d
  MonthView -> let monday = weekFirstDay Monday d in Stretch (max p.firstDay monday) (min p.lastDay (addDays 6 monday))
  YearView -> let m = dayPeriod d :: YearMonth in Stretch (periodFirstDay m) (periodLastDay m)

-- | 'CategorySum' is the sum of the expenses of one category in a period:
-- the category's name, whether the sheet has it ('False' for a name no
-- category of the sheet has, which is summed under its own name), and the
-- sum, in minor units.
data CategorySum = CategorySum
  { name :: Text
  , ofSheet :: Bool
  , amount :: Integer
  }
  deriving stock (Eq, Show)

-- | 'Sums' is what the summary shows of a period: the sum of each
-- category that has an expense in it, the sum of each of its stretches,
-- and the total, all in minor units.
data Sums = Sums
  { byCategory :: [CategorySum]
  -- ^ The sheet's categories in the order written, then the names that
  -- are no category of the sheet, in the order they first come.
  , byStretch :: [(Stretch, Integer)]
  -- ^ Every stretch of the period ('stretchesOf'), with no expense or not.
  , total :: Integer
  }
  deriving stock (Eq, Show)

-- | The sums of the expenses of a period, from rows read from the pages
-- of its months. A row that cannot be read adds nothing, and nor does an
-- expense dated outside the period (a week reads the whole of its
-- months).
--
-- An expense counts under the sheet's category it names, by its name or
-- a former one ('categoryOf'): a row written @groceries@ counts under
-- @food (was groceries)@. A name no category of the sheet has counts under
-- itself, compared without case, and is shown as written first.
sums :: Settings -> Period -> [Either RowProblem Expense] -> Sums
sums settings p readings =
  Sums
    { byCategory =
        [CategorySum {name = c.name, ofSheet = True, amount = a} | (i, c) <- zip [0 ..] settings.categories, Just a <- [Map.lookup i ofSheet']]
          <> [CategorySum {name = n, ofSheet = False, amount = a} | (n, a) <- foreign']
    , byStretch = [(s, Map.findWithDefault 0 s ofStretch) | s <- stretchesOf p]
    , total = sum [e.amount | e <- expenses]
    }
  where
    expenses = [e | Right e <- readings, inPeriod p e.day]
    -- The sheet's categories by their place in the sheet.
    ofSheet' = Map.fromListWith (+) [(i, e.amount) | e <- expenses, Just i <- [placeOf settings e.category]]
    -- The other names, by their case-folded form, in the order they first
    -- come, each with its first spelling.
    foreign' =
      let others = [(T.toCaseFold (T.strip e.category), (T.strip e.category, e.amount)) | e <- expenses, isNothing (placeOf settings e.category)]
          firsts = ordNub (map fst others)
          summed = Map.fromListWith (\(_, a) (n, b) -> (n, a + b)) others
       in [v | k <- firsts, Just v <- [Map.lookup k summed]]
    ofStretch = Map.fromListWith (+) [(stretchOf p e.day, e.amount) | e <- expenses]

-- | The place of the sheet's category a written name is ('categoryOf'),
-- among the sheet's categories.
placeOf :: Settings -> Text -> Maybe Int
placeOf settings written = categoryOf settings written >>= \c -> findIndex (\x -> x.name == c.name) settings.categories

----------------------------------------------------------------------
-- Order

-- | 'SortBy' is the order the sheet lists expenses in: by day, or by
-- category (the sheet's categories in the order written, then other names
-- by name without case), and by day within a category.
data SortBy = ByDate | ByCategory
  deriving stock (Eq, Show, Enum, Bounded)

-- | Things that hold a row's reading, in the order asked for. The order
-- is stable: things of equal keys keep the order they are given in, which
-- is the order of the months' pages and of the rows on each. A row that
-- cannot be read has no key, and comes last.
sortedBy :: Settings -> SortBy -> (a -> Either RowProblem Expense) -> [a] -> [a]
sortedBy settings by reading = sortOn (keyOf . reading)
  where
    keyOf :: Either RowProblem Expense -> Either (Int, Text, Day) ()
    keyOf = \case
      Left _ -> Right ()
      Right e -> Left $ case by of
        ByDate -> (0, "", e.day)
        ByCategory -> case placeOf settings e.category of
          Just i -> (i, "", e.day)
          Nothing -> (length settings.categories, T.toCaseFold (T.strip e.category), e.day)
