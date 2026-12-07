-- | The calendar's days ("Wiki.Plugin.Calendar.Surface"'s 'days' and
-- 'dayName'): the pages under a calendar titled with a date, newest first,
-- and a day named in words. The days marked in the month, which need the
-- host's links, are checked in wiki-app-test's "Test.Plugins".
module Test.CalendarDays (spec) where

import Data.Time (UTCTime (..), fromGregorian)
import Protolude
import Test.Hspec
import Wiki.Core.Id (PageId (..), SpaceId (..))
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.PageKind (PageKind (..))
import Wiki.Core.Slug (mkSlug)
import Wiki.Plugin.Calendar.Surface (dayName, days)

-- | A page under a calendar, as 'days' reads it: its summary alone.
newtype Under = Under {page :: PageSummary}

spec :: Spec
spec = describe "the calendar's days" $ do
  let summary title template position =
        PageSummary
          { id = PageId ("p" <> show (position :: Int))
          , space = SpaceId "s"
          , parent = Just (PageId "calendar")
          , title
          , slug = either (panic . show) identity (mkSlug ("p" <> show position))
          , createdAt = UTCTime (fromGregorian 2026 11 1) 0
          , updatedAt = UTCTime (fromGregorian 2026 11 1) 0
          , position
          , template
          , kind = Document
          }
      -- The pages under a calendar, by title and whether each is a
      -- template, in the space's order.
      under titles = [Under {page = summary title template position} | (position, (title, template)) <- zip [0 ..] titles]
      listed titles = [(d, c.page.title) | (d, c) <- days (under titles)]
  it "are the pages titled with a date, newest first" $
    listed [("2026-11-02", False), ("2026-11-27", False), (" 2025-12-31 ", False)]
      `shouldBe` [(fromGregorian 2026 11 27, "2026-11-27"), (fromGregorian 2026 11 2, "2026-11-02"), (fromGregorian 2025 12 31, " 2025-12-31 ")]
  it "leave out a page whose title is no date, and a template" $
    listed [("Notes", False), ("2026-11-27 planning", False), ("2026-02-30", False), ("2026-11-26", True), ("2026-11-25", False)]
      `shouldBe` [(fromGregorian 2026 11 25, "2026-11-25")]
  it "keep the space's order for two pages of one date" $
    [c.page.position | (_, c) <- days (under [("2026-11-27", False), ("2026-11-27", False)])] `shouldBe` [0, 1]
  it "name a day in words" $
    dayName (fromGregorian 2026 11 27) `shouldBe` "Friday, 27 November 2026"
