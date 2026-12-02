-- | What a budget's sheet shows of its months ("Wiki.Plugin.Budget.Sums"):
-- the period of a view and the months it covers, the stretches the
-- summary sums apart, the sums themselves (the design's property 9: the
-- total is the sum of the per-category sums, of the per-stretch sums and
-- of the readable rows in the period, and a row that cannot be read adds
-- nothing), and the order of the expenses listed.
module Test.BudgetSums (spec) where

import Data.List (nub)
import Data.Text qualified as T
import Data.Time (Day, DayOfWeek (..), addDays, dayOfWeek, fromGregorian)
import Data.Time.Calendar (DayPeriod (..))
import Data.Time.Calendar.Month qualified as Time
import Protolude
import Test.Cases (coverage)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck hiding (label)
import Wiki.Plugin.Budget.Format (Category (..), Expense (..), Payer (..), RowProblem (..), Settings (..), YearMonth, categoryOf, defaultSettings)
import Wiki.Plugin.Budget.Sums

-- | The categories a generated sheet takes some of: names, and former
-- names, one of them the name of another category's past.
categoryPool :: [Category]
categoryPool =
  [ Category "home" []
  , Category "food" ["groceries"]
  , Category "transport" ["travel", "bus"]
  , Category "pets" []
  , Category "health" ["doctor"]
  ]

-- | A sheet's settings: some of the pool's categories, in some order.
genSettings :: Gen Settings
genSettings = do
  cats <- sublistOf categoryPool >>= shuffle
  settlement <- arbitrary
  pure defaultSettings {settlement, categories = cats}

-- | A view and a day, from October 2026 to February 2027; and, one time in
-- five, a week over the end of a month or of the year.
genPeriod :: Gen Period
genPeriod =
  frequency
    [ (4, periodOf <$> elements [minBound .. maxBound] <*> genDayIn (fromGregorian 2026 10 1) (fromGregorian 2027 2 28))
    , (1, periodOf WeekView <$> elements [fromGregorian 2026 10 29, fromGregorian 2026 11 30, fromGregorian 2026 12 31])
    ]

genDayIn :: Day -> Day -> Gen Day
genDayIn a b = (`addDays` a) <$> choose (0, fromIntegral (b `diffDays'` a))
  where
    diffDays' x y = fromEnum x - fromEnum y

-- | A row's reading, near a period: an expense dated in it or up to ten
-- days around it, of a category of the pool by its name or a former one,
-- in any case, or of a name no category has; or a row that cannot be
-- read.
genReading :: Period -> Gen (Either RowProblem Expense)
genReading p =
  frequency
    [ (1, Left <$> elements [NotADay (Just "32"), NoCategory, NotAnAmount (Just "abc")])
    ,
      ( 6
      , do
          day <- genDayIn (addDays (-10) p.firstDay) (addDays 10 p.lastDay)
          category <- elements (concat [[c.name, T.toUpper c.name, " " <> c.name] <> c.was | c <- categoryPool] <> ["Gifts", "gifts", "taxes"])
          amount <- frequency [(5, choose (0, 500000)), (1, choose (-20000, -1))]
          pure (Right Expense {day, category, amount, payer = Unknown, note = "", noteInlines = []})
      )
    ]

-- | A sheet, a period and rows near it.
data Case = Case
  { settings :: Settings
  , period :: Period
  , readings :: [Either RowProblem Expense]
  }
  deriving stock (Show)

genCase :: Gen Case
genCase = do
  settings <- genSettings
  period <- genPeriod
  readings <- listOf (genReading period)
  pure Case {settings, period, readings}

-- | The expenses of the rows dated in the period.
inThe :: Case -> [Expense]
inThe c = [e | Right e <- c.readings, inPeriod c.period e.day]

spec :: Spec
spec = describe "Wiki.Plugin.Budget.Sums" $ do
  describe "periods" $ do
    it "are the week from Monday to Sunday, the whole month and the whole year of a day" $ do
      let d = fromGregorian 2026 12 1
      periodOf WeekView d `shouldBe` Period WeekView (fromGregorian 2026 11 30) (fromGregorian 2026 12 6)
      periodOf MonthView d `shouldBe` Period MonthView (fromGregorian 2026 12 1) (fromGregorian 2026 12 31)
      periodOf YearView d `shouldBe` Period YearView (fromGregorian 2026 1 1) (fromGregorian 2026 12 31)
    it "of a week over the year's end read the months of both years" $
      monthsOf (periodOf WeekView (fromGregorian 2027 1 2)) `shouldBe` [Time.YearMonth 2026 12, Time.YearMonth 2027 1]
    it "of a year read its twelve months" $
      monthsOf (periodOf YearView (fromGregorian 2026 6 15)) `shouldBe` [Time.YearMonth 2026 m | m <- [1 .. 12]]
    prop "hold their day, and every day of each month they cover is the month's" $
      forAll ((,) <$> elements [minBound .. maxBound] <*> genDayIn (fromGregorian 2024 1 1) (fromGregorian 2028 12 31)) $ \(view, d) ->
        let p = periodOf view d
            ms = monthsOf p
         in counterexample (show p) $
              inPeriod p d
                .&&. (ms === nub [dayPeriod x | x <- [p.firstDay .. p.lastDay]])
                .&&. case view of
                  WeekView -> (dayOfWeek p.firstDay, dayOfWeek p.lastDay, length [p.firstDay .. p.lastDay]) === (Monday, Sunday, 7)
                  MonthView -> (ms, periodFirstDay (dayPeriod d :: YearMonth), periodLastDay (dayPeriod d :: YearMonth)) === ([dayPeriod d], p.firstDay, p.lastDay)
                  YearView -> (length ms, dayOfYear' p.firstDay, addDays 1 p.lastDay) === (12, 1, fromGregorian (yearOf d + 1) 1 1)

  describe "a month's title" $ do
    it "is four digits, a hyphen and the month's two" $ do
      monthOfTitle "2026-11" `shouldBe` Just (Time.YearMonth 2026 11)
      monthOfTitle " 2026-01 " `shouldBe` Just (Time.YearMonth 2026 1)
      monthTitle (Time.YearMonth 2026 1) `shouldBe` "2026-01"
      -- A year below 1000 has its four digits too.
      monthTitle (Time.YearMonth 999 12) `shouldBe` "0999-12"
    it "names no month with anything else in it" $
      for_ ["2026-13", "2026-00", "2026-1", "2026-11-01", "November 2026", "2026/11", "26-11", "2026-11 rent", ""] $ \t ->
        (t, monthOfTitle t) `shouldBe` (t, Nothing)
    prop "reads back the title written" $
      forAll ((,) <$> oneof [choose (0, 999), choose (1000, 9999)] <*> choose (1, 12)) $ \(y, m) ->
        monthOfTitle (monthTitle (Time.YearMonth y m)) === Just (Time.YearMonth y m)

  describe "stretches" $ do
    it "of a month are its weeks from Monday, cut at its ends" $
      stretchesOf (periodOf MonthView (fromGregorian 2026 11 15))
        `shouldBe` [ Stretch (fromGregorian 2026 11 1) (fromGregorian 2026 11 1)
                   , Stretch (fromGregorian 2026 11 2) (fromGregorian 2026 11 8)
                   , Stretch (fromGregorian 2026 11 9) (fromGregorian 2026 11 15)
                   , Stretch (fromGregorian 2026 11 16) (fromGregorian 2026 11 22)
                   , Stretch (fromGregorian 2026 11 23) (fromGregorian 2026 11 29)
                   , Stretch (fromGregorian 2026 11 30) (fromGregorian 2026 11 30)
                   ]
    prop "follow each other, are the period, and hold each of its days" $
      forAll genPeriod $ \p ->
        let ss = stretchesOf p
         in counterexample (show ss) $
              ((\s -> s.firstDay) <$> head ss) === Just p.firstDay
                .&&. ((\s -> s.lastDay) <$> lastMay ss) === Just p.lastDay
                .&&. conjoin [addDays 1 a.lastDay === b.firstDay | (a, b) <- zip ss (drop 1 ss)]
                .&&. conjoin [counterexample (show d) (stretchOf p d `elem` ss && (stretchOf p d).firstDay <= d && d <= (stretchOf p d).lastDay) | d <- [p.firstDay .. p.lastDay]]
                .&&. case p.view of
                  WeekView -> length ss === 7
                  MonthView -> property (length ss >= 4 && length ss <= 6)
                  YearView -> length ss === 12

  describe "sums" $ do
    it "count a former name under the category it is now, and a name the sheet lacks under its own" $ do
      let settings = defaultSettings {categories = [Category "food" ["groceries"], Category "home" []]}
          p = periodOf MonthView (fromGregorian 2026 11 1)
          e d c a = Right Expense {day = fromGregorian 2026 11 d, category = c, amount = a, payer = Unknown, note = "", noteInlines = []}
          got = sums settings p [e 3 "groceries" 4250, e 4 "Food" 1000, e 5 "gifts" 300, e 6 "Gifts" 200, Left NoCategory, e 30 "home" 210000]
      got.byCategory `shouldBe` [CategorySum "food" True 5250, CategorySum "home" True 210000, CategorySum "gifts" False 500]
      got.total `shouldBe` 215750
      [(s.firstDay, a) | (s, a) <- got.byStretch, a /= 0] `shouldBe` [(fromGregorian 2026 11 2, 5750), (fromGregorian 2026 11 30, 210000)]
    it "of a week over two months take the rows of both" $ do
      let p = periodOf WeekView (fromGregorian 2026 12 1)
          e d a = Right Expense {day = d, category = "food", amount = a, payer = Unknown, note = "", noteInlines = []}
      (sums defaultSettings p [e (fromGregorian 2026 11 30) 100, e (fromGregorian 2026 12 6) 20, e (fromGregorian 2026 11 29) 5, e (fromGregorian 2026 12 7) 1]).total `shouldBe` 120
    prop "total the per-category sums, the per-stretch sums and the readable rows in the period" $
      coverage . forAll genCase $ \c ->
        let s = sums c.settings c.period c.readings
            spansTwo = length (monthsOf c.period) == 2
            monthsHit = nub [dayPeriod e.day :: YearMonth | e <- inThe c]
         in cover 6 (c.period.view == WeekView && spansTwo && length monthsHit == 2) "a week over two months, with rows of both"
              . cover 20 (any (\e -> isFormer c.settings e.category) (inThe c)) "a former category's name"
              . cover 20 (any isLeft c.readings) "a row that cannot be read"
              . cover 5 (null (inThe c)) "no expense in the period"
              . cover 20 (any (\e -> isNothing (categoryOf c.settings e.category)) (inThe c)) "a name no category of the sheet has"
              . cover 20 (any (\r -> either (const False) (\e -> not (inPeriod c.period e.day)) r) c.readings) "an expense outside the period"
              $ (s.total === sum [x.amount | x <- s.byCategory])
                .&&. (s.total === sum (map snd s.byStretch))
                .&&. (s.total === sum [e.amount | e <- inThe c])
                .&&. (map fst s.byStretch === stretchesOf c.period)
    prop "are the same without the rows that cannot be read" $
      forAll genCase $
        \c -> sums c.settings c.period c.readings === sums c.settings c.period (filter isRight c.readings)
    prop "count each expense under its category, by a name or a former one, and other names under themselves, each name once" $
      forAll genCase $ \c ->
        let s = sums c.settings c.period c.readings
            sheetNames = [x.name | x <- s.byCategory, x.ofSheet]
            otherNames = [T.toCaseFold x.name | x <- s.byCategory, not x.ofSheet]
         in counterexample (show s) $
              conjoin
                [ counterexample (show x) $
                    if x.ofSheet
                      then x.amount === sum [e.amount | e <- inThe c, ((\k -> k.name) <$> categoryOf c.settings e.category) == Just x.name]
                      else x.amount === sum [e.amount | e <- inThe c, isNothing (categoryOf c.settings e.category), T.toCaseFold (T.strip e.category) == T.toCaseFold x.name]
                | x <- s.byCategory
                ]
                .&&. (sheetNames === [k.name | k <- c.settings.categories, k.name `elem` sheetNames])
                .&&. (otherNames === nub otherNames)
                .&&. (sort (sheetNames <> otherNames) === sort (nub ([k.name | e <- inThe c, Just k <- [categoryOf c.settings e.category]] <> [T.toCaseFold (T.strip e.category) | e <- inThe c, isNothing (categoryOf c.settings e.category)])))

  describe "the order of the expenses" $ do
    it "is by day, or by the sheet's categories then other names, and equal keys keep the order given" $ do
      let settings = defaultSettings {categories = [Category "home" [], Category "food" ["groceries"]]}
          e d c = Right Expense {day = fromGregorian 2026 11 d, category = c, amount = 1, payer = Unknown, note = "", noteInlines = []}
          rows = zip [0 :: Int ..] [e 5 "food", Left NoCategory, e 3 "zoo", e 3 "groceries", e 1 "home", e 3 "Apples"]
      map fst (sortedBy settings ByDate snd rows) `shouldBe` [4, 2, 3, 5, 0, 1]
      map fst (sortedBy settings ByCategory snd rows) `shouldBe` [4, 3, 0, 5, 2, 1]
    prop "is a stable order of every row, by its key, with the rows that cannot be read last" $
      forAll genCase $ \c -> forAll (elements [minBound .. maxBound]) $ \by ->
        let indexed = zip [0 :: Int ..] c.readings
            out = sortedBy c.settings by snd indexed
            key (_, r) = case r of
              Left _ -> Right ()
              Right e -> Left (rank c.settings by e, e.day)
            pairs = zip out (drop 1 out)
         in counterexample (show out) $
              (sort (map fst out) === map fst indexed)
                .&&. conjoin [counterexample (show (a, b)) (key a < key b || (key a == key b && fst a < fst b)) | (a, b) <- pairs]
  where
    dayOfYear' d = fromEnum d - fromEnum (fromGregorian (yearOf d) 1 1) + 1
    yearOf d = let Time.YearMonth y _ = dayPeriod d in y

-- | Whether a written name is a former name of a category of the sheet.
isFormer :: Settings -> Text -> Bool
isFormer settings written = maybe False (\k -> T.toCaseFold (T.strip written) /= T.toCaseFold k.name) (categoryOf settings written)

-- | Where an expense's category sorts: the sheet's category's place, or
-- after them all by its name without case; nothing for a sort by day.
rank :: Settings -> SortBy -> Expense -> (Int, Text)
rank settings by e = case by of
  ByDate -> (0, "")
  ByCategory -> case categoryOf settings e.category of
    Just k -> (length (takeWhile (\x -> x.name /= k.name) settings.categories), "")
    Nothing -> (length settings.categories, T.toCaseFold (T.strip e.category))
