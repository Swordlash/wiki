-- | The budget's two built-in templates, as the budget reads them. The
-- templates are wiki-core's ("Wiki.Core.Template"); their settings are
-- read with this package's "Wiki.Plugin.Budget.Format", so the check is
-- here (WP5.143 of docs/PLAN.md).
module Test.Templates (spec) where

import Data.Text qualified as T
import Data.Time (fromGregorian)
import Protolude
import Test.Hspec
import Wiki.Core.Template
import Wiki.Plugin.Budget.Amount (currencyCode)
import Wiki.Plugin.Budget.Format (Settings (..), defaultSettings, readSettings)

values :: Placeholders
values = Placeholders {title = "Weekly sync", date = fromGregorian 2026 10 26, author = "Ada Lovelace"}

spec :: Spec
spec = describe "Template" $
  describe "builtinTemplates" $
    it "make a budget's sheet that names no currency until the reader writes one, with settlement as chosen and the default categories" $
      for_ [("budget", False), ("budget-settlement", True)] $ \(key, settlement) -> do
        body <- maybe (panic ("no template " <> key)) (\t -> pure (fillTemplate values t.body)) (find (\t -> t.key == key) builtinTemplates)
        readSettings body `shouldBe` defaultSettings {settlement}
        -- The check can fail: the code written after "Currency:" is read.
        (\s -> currencyCode <$> s.currency) (readSettings (T.replace "- Currency:\n" "- Currency: PLN\n" body)) `shouldBe` Just "PLN"
