-- | The writing assistant's buttons ("Wiki.Plugin.Assistant.Agent"), as
-- the editor drew them before the plugins. That the editor gets the
-- agent through the registry while the plugin is on is checked in
-- wiki-app-test's "Test.Plugins", which has the registry.
module Test.Buttons (spec) where

import Protolude
import Test.Hspec
import Wiki.Core.Assistant (Provider (..), Settings, chooseProvider, defaultSettings, serviceName, settingsOf, withBaseUrl, withKey, withReached)
import Wiki.Plugin (AgentButton (..), Face (..))
import Wiki.Plugin.Assistant.Agent (buttonsOf)

spec :: Spec
spec =
  describe "the writing assistant's buttons" $ do
    let neutral = AgentButton {key = "assistant", label = "Assistant", title = "Assistant", ariaLabel = "Assistant", selected = True, unreachable = False, face = ChatGlyph}
        claude = withKey Anthropic (Just "a-key") defaultSettings
        shown :: Settings -> [(Text, Text, Text, Bool, Bool)]
        shown s = [(b.key, b.title, b.ariaLabel, b.selected, b.unreachable) | b <- buttonsOf False (Just (Right s))]
    it "are none before the settings are read" $
      buttonsOf False Nothing `shouldBe` []
    it "are one button, \"Assistant\", without settings or without a key" $ do
      buttonsOf False (Just (Left "Sign in to use the assistant.")) `shouldBe` [neutral]
      buttonsOf False (Just (Right defaultSettings)) `shouldBe` [neutral]
    it "are one per provider with a key, the provider in use selected" $ do
      shown claude `shouldBe` [("anthropic", "Chat with Claude", "Chat with Claude", True, False)]
      let both = withKey OpenAI (Just "o-key") claude
      shown both `shouldBe` [("anthropic", "Chat with Claude", "Chat with Claude", True, False), ("openai", "Chat with ChatGPT", "Chat with ChatGPT", False, False)]
      shown (chooseProvider OpenAI both) `shouldBe` [("anthropic", "Chat with Claude", "Chat with Claude", False, False), ("openai", "Chat with ChatGPT", "Chat with ChatGPT", True, False)]
    it "say why a provider that could not be reached is dimmed" $ do
      let blocked = withReached Anthropic False claude
          cannot = "Cannot reach " <> serviceName Anthropic (settingsOf Anthropic blocked) <> " from this network"
      shown blocked `shouldBe` [("anthropic", cannot, "Chat with Claude (" <> cannot <> ")", True, True)]
    it "show each provider's face" $ do
      [b.face | b <- buttonsOf False (Just (Right claude))] `shouldSatisfy` \case
        [Logo _ (Just _)] -> True
        _ -> False
      [b.face | b <- buttonsOf False (Just (Right (withKey OpenAI (Just "o-key") defaultSettings)))] `shouldSatisfy` \case
        [Logo _ Nothing] -> True
        _ -> False
      let gateway = withBaseUrl OpenAI "http://localhost:1234/v1" defaultSettings
      [(b.key, b.label, b.face) | b <- buttonsOf False (Just (Right gateway))] `shouldBe` [("openai", "Chat through " <> serviceName OpenAI (settingsOf OpenAI gateway), ChatGlyph)]
      [(b.key, b.label, b.face) | b <- buttonsOf True (Just (Right defaultSettings))] `shouldBe` [("scripted", "Chat with the scripted provider", Letter "S")]
