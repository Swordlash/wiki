-- | The machine of the assistant's settings as a surface holds them
-- ("Wiki.Plugin.Assistant.Settings"). The shell's runs of the move of the
-- legacy settings, and the options a move finds, are checked in
-- wiki-app-test's "Test.AssistantSettings", which has the shell's
-- machines.
module Test.Settings (spec) where

import Data.Aeson (Value)
import Data.Map.Strict qualified as Map
import Protolude
import Test.Hspec
import Test.QuickCheck (Gen, chooseInt, counterexample, forAll, frequency, listOf, (.&&.), (===))
import Wiki.Core.Assistant (Mode (..), Provider (..), Settings (..), chooseProvider, defaultSettings, withMode, withReached)
import Wiki.Core.Assistant.Split (optionsValue)
import Wiki.Core.Id (UserId (..))
import Wiki.Plugin (SecretName (..), Unavailable (..))
import Wiki.Plugin.Assistant.Settings qualified as S

spec :: Spec
spec = settingsMachine

alice, bob :: UserId
alice = UserId "user-alice"
bob = UserId "user-bob"

-- | What a run of the settings' machine meets: the keys as the secrets
-- hold them now, which change; the asks out, in the order made.
data Sim = Sim
  { model :: S.Model
  , keys :: Map SecretName Text
  , cache :: Maybe Value
  , out :: [S.Effect]
  , raised :: [Maybe Value]
  }

-- | A move of the run.
data Move = Change Int | KeysChanged Int | Changed' Int | Answer Int
  deriving stock (Show)

genMove :: Gen Move
genMove =
  frequency
    [ (2, KeysChanged <$> chooseInt (0, 3))
    , (2, Changed' <$> chooseInt (0, 3))
    , (5, Answer <$> chooseInt (0, 3))
    , (1, Change <$> chooseInt (0, 3))
    ]

keysNumbered :: Int -> Map SecretName Text
keysNumbered n = Map.fromList [(SecretName "anthropic", "sk-" <> show n) | n > 0]

-- | A change of the settings, by number: options, or what was learnt.
changeOf :: Int -> Settings -> Settings
changeOf = \case
  0 -> chooseProvider OpenAI
  1 -> withMode Ask
  2 -> withReached Anthropic False
  _ -> withReached OpenAI False

-- | Step the machine, and note its asks.
stepSim :: S.Event -> Sim -> Sim
stepSim e s =
  let (m, effects) = S.step e s.model
   in s {model = m, out = s.out <> [x | x <- effects, isAsk x], raised = s.raised <> [o | S.SetOptions o <- effects]}
  where
    isAsk = \case
      S.ReadKeys _ -> True
      S.ReadCache _ -> True
      S.SaveCache _ _ -> True
      _ -> False

-- | Answer the ask out at this place, as the host would now.
answer :: Int -> Sim -> Sim
answer i s = case splitAt (i `mod` max 1 (length s.out)) s.out of
  (earlier, x : later) ->
    let s' = s {out = earlier <> later}
     in case x of
          S.ReadKeys n -> stepSim (S.KeysRead n (Right s.keys)) s'
          S.ReadCache n -> stepSim (S.CacheRead n s.cache) s'
          S.SaveCache n v -> stepSim (S.CacheSaved n (Right ())) s' {cache = Just v}
          _ -> s'
  _ -> s

runMoves :: [Move] -> Sim
runMoves = foldl' moveOn start
  where
    start = stepSim (S.Opened (1, Just alice) (Just (optionsValue defaultSettings)) Nothing) Sim {model = S.initial (1, Just alice) Nothing, keys = keysNumbered 1, cache = Nothing, out = [], raised = []}
    moveOn s = \case
      KeysChanged n -> stepSim S.SecretsChanged s {keys = keysNumbered n}
      Changed' n -> stepSim (S.Changed (changeOf n)) s
      Change n -> stepSim (S.Changed (changeOf n)) s
      Answer i -> answer i s

-- | Answer every ask, oldest first, until none is out.
drain :: Sim -> Sim
drain s = if null s.out then s else drain (answer 0 s)

settingsMachine :: Spec
settingsMachine = describe "Wiki.Plugin.Assistant.Settings" $ do
  it "keeps one read of the keys, one of the cache and one write of the cache out at a time, and ends with the keys the secrets hold and the cache last written" $
    forAll (listOf genMove) $ \moves ->
      let s = runMoves moves
          end = drain s
          kinds = map kindOf s.out
       in counterexample (show moves) $
            (length (filter (== "keys") kinds) <= 1)
              .&&. (length (filter (== "cache") kinds) <= 1)
              .&&. (length (filter (== "save") kinds) <= 1)
              .&&. (end.model.keys === Just (Right end.keys))
              .&&. (join end.model.learnt === end.cache)

  it "gives the host the options a change makes, and keeps them until the host gives others" $ do
    let s0 = drain (runMoves [])
        s1 = stepSim (S.Changed (chooseProvider OpenAI)) s0
    s1.raised `shouldBe` [Just (optionsValue (chooseProvider OpenAI defaultSettings))]
    (\x -> x.provider) <$> S.settings s1.model `shouldBe` Just OpenAI

  it "reads again for another reader, and drops an answer asked for the former one" $ do
    let s0 = runMoves []
        -- Bob signs in while Alice's reads are out.
        (m1, e1) = S.step (S.Given (2, Just bob) Nothing) s0.model
        (m2, _) = S.step (S.KeysRead 0 (Right (keysNumbered 3))) m1
    e1 `shouldBe` []
    m2.keys `shouldBe` Nothing
    m2.keysOut `shouldSatisfy` isJust

  it "says the keys are locked, and has no key, while the vault is locked" $ do
    let s0 = runMoves []
        (m1, _) = S.step (S.KeysRead 0 (Left Locked)) s0.model
        (m2, _) = S.step (S.CacheRead 1 Nothing) m1
    S.lockedKeys m2 `shouldBe` Just Locked
    S.settings m2 `shouldBe` Just defaultSettings
  where
    kindOf = \case
      S.ReadKeys _ -> "keys" :: Text
      S.ReadCache _ -> "cache"
      _ -> "save"
