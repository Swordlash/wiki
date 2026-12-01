-- | Templates' placeholders and the built-in templates (WP4.15 of
-- docs/PLAN.md).
module Test.Template (spec) where

import Data.Text qualified as T
import Data.Time (fromGregorian)
import Protolude
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (elements, forAll, listOf, (===), (==>))
import Wiki.Core.Budget (Settings (..), defaultSettings, readSettings)
import Wiki.Core.Budget.Amount (currencyCode)
import Wiki.Core.Markdown.Ast (Block (..), parseMarkdown)
import Wiki.Core.PageKind (PageKind (..), budgetKind)
import Wiki.Core.Template

values :: Placeholders
values = Placeholders {title = "Weekly sync", date = fromGregorian 2026 10 26, author = "Ada Lovelace"}

spec :: Spec
spec = describe "Template" $ do
  describe "fillTemplate" $ do
    it "fills the title, the date (ISO 8601) and the author" $
      fillTemplate values "# {{title}}\n\n{{date}}, {{author}}"
        `shouldBe` "# Weekly sync\n\n2026-10-26, Ada Lovelace"
    it "fills every occurrence" $
      fillTemplate values "{{title}} {{title}}" `shouldBe` "Weekly sync Weekly sync"
    it "leaves other braces as they are" $
      fillTemplate values "{{name}} {{ title }} {title} {{title} {{{title}}}"
        `shouldBe` "{{name}} {{ title }} {title} {{title} {Weekly sync}"
    it "does not read what it filled in again" $
      fillTemplate Placeholders {title = "{{date}} and {{author}}", date = values.date, author = values.author} "# {{title}}" `shouldBe` "# {{date}} and {{author}}"
    it "leaves a text without placeholders alone" $
      fillTemplate values "No placeholders, {{, }} and {{title" `shouldBe` "No placeholders, {{, }} and {{title"
    prop "changes nothing without a {{" $
      forAll (T.pack <$> listOf (elements "ab{} \ntle")) $ \t ->
        not ("{{" `T.isInfixOf` t) ==> fillTemplate values t === t

  describe "builtinTemplates" $ do
    it "are meeting notes, a decision record, a how-to guide and a day, then a starter deck, then two budgets" $
      map (\t -> t.key) builtinTemplates `shouldBe` ["meeting-notes", "decision-record", "how-to", "day", "starter-deck", "budget", "budget-settlement"]
    it "are documents but the starter deck, a presentation, and the budgets, of the budget's kind" $
      map (\t -> (t.key, t.kind)) builtinTemplates
        `shouldBe` [("meeting-notes", Document), ("decision-record", Document), ("how-to", Document), ("day", Document), ("starter-deck", Presentation), ("budget", budgetKind), ("budget-settlement", budgetKind)]
    it "make a budget's sheet that names no currency until the reader writes one, with settlement as chosen and the default categories" $
      for_ [("budget", False), ("budget-settlement", True)] $ \(key, settlement) -> do
        body <- maybe (panic ("no template " <> key)) (\t -> pure (fillTemplate values t.body)) (find (\t -> t.key == key) builtinTemplates)
        readSettings body `shouldBe` defaultSettings {settlement}
        -- The check can fail: the code written after "Currency:" is read.
        (\s -> currencyCode <$> s.currency) (readSettings (T.replace "- Currency:\n" "- Currency: PLN\n" body)) `shouldBe` Just "PLN"
    it "each start with its title as a heading and use every placeholder, but the day" $
      -- A day's page is titled with the day it is about, which its author
      -- writes: the day the page is made and who made it are no part of it.
      for_ builtinTemplates $ \t -> do
        (t.key, "# {{title}}\n" `T.isPrefixOf` t.body) `shouldBe` (t.key, True)
        for_ (if t.key == "day" then ["title"] else placeholderNames) $ \name ->
          (t.key, name, ("{{" <> name <> "}}") `T.isInfixOf` t.body) `shouldBe` (t.key, name, True)
    it "parse, filled, as Markdown with headings" $
      for_ builtinTemplates $ \t ->
        case parseMarkdown (fillTemplate values t.body) of
          Right (Heading 1 _ _ : _) -> pass
          other -> expectationFailure (toS t.key <> ": " <> show other)
