-- | An edit of a plugin's options ("Wiki.App.View.Plugins.Machine"'s
-- @OptionsEdited@), as the calendar's "Subscribe" makes one, over any
-- order of the tab's clicks, the server's handling, and another device's
-- changes to the same options: the edit is made on the options the server
-- keeps when its turn comes, so nothing another device wrote since the tab
-- read its options is lost, and each of the tab's clicks has its effect.
module Test.PluginsEdits (spec) where

import Data.Aeson (Value)
import Data.Map.Strict qualified as Map
import Protolude
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
import Wiki.Api.Plugins (PluginChoice (..), PluginId (..), PluginState (..), Plugins (..))
import Wiki.App.Backend (WikiError (..))
import Wiki.App.Plugin.Calendar.Options (Subscription (..), isSubscribed, subscribe, subscriptions, unsubscribe)
import Wiki.App.View.Plugins.Machine
import Wiki.Core.Id (PageId (..), SpaceId (..))

calendarId :: PluginId
calendarId = PluginId "calendar"

-- | One thing that happens in a run.
data Step
  = -- | The tab's button for the calendar of this number is clicked: it
    -- subscribes, or unsubscribes when the options the tab holds have it.
    Click Int
  | -- | Another device subscribes to its calendar of this number, on the
    -- server.
    Device Int
  | -- | The server handles the ask out, and its answer comes back.
    Handle
  | -- | The shell loads the session again: a read, in turn.
    Reload
  deriving stock (Eq, Show)

genSteps :: Gen [Step]
genSteps = scale (* 2) . listOf $ frequency [(4, Click <$> chooseInt (1, 4)), (2, Device <$> chooseInt (1, 4)), (6, pure Handle), (1, pure Reload)]

-- | A run: the machine, the server's options for the calendar, the edits
-- the shell keeps by number, the next number, the ask out with its effect,
-- what each of the tab's clicks wanted for its calendar, and the other
-- device's calendars.
data Run = Run
  { model :: Model
  , server :: Maybe Value
  , edits :: Map Int (Maybe Value -> Either Text (Maybe Value))
  , nextEdit :: Int
  , pending :: [Effect]
  , wanted :: Map Int Bool
  , device :: [Int]
  }

tabPage, devicePage :: Int -> PageId
tabPage k = PageId ("tab-" <> show k)
devicePage k = PageId ("device-" <> show k)

pluginsOf :: Maybe Value -> Plugins
pluginsOf o = Plugins {offForWiki = mempty, mine = maybe mempty (\v -> Map.singleton calendarId PluginChoice {state = PluginDefault, options = Just v}) o}

-- | The machine's step, with the effects it asks for kept as the ask out,
-- and the edits it drops forgotten at once, as the shell forgets them.
stepped :: Event -> Run -> Run
stepped e r =
  let (m, effects) = step e r.model
      dropped = concat [ns | EditsDropped ns <- effects]
   in r {model = m, pending = r.pending <> [x | x <- effects, not (isDropped x)], edits = foldr Map.delete r.edits dropped}
  where
    isDropped = \case
      EditsDropped _ -> True
      _ -> False

-- | One step of a run. The shell applies an edit to the server's options
-- when its turn comes ('fresh'), or, as a fault put in to show the
-- property able to fail, to the options the tab held when it was clicked.
play :: Bool -> Run -> Step -> Run
play fresh r = \case
  Click k ->
    let page = tabPage k
        heldNow = shownOptions r.model calendarId
        want = not (isSubscribed page heldNow)
        edit = if want then subscribe Subscription {page, space = SpaceId "s"} else Right . unsubscribe page
        -- The fault: the edit's result decided from the tab's options.
        edit' = if fresh then edit else const (edit heldNow)
        given' = either (const heldNow) identity (edit heldNow)
     in stepped (OptionsEdited calendarId r.nextEdit given') r {edits = Map.insert r.nextEdit edit' r.edits, nextEdit = r.nextEdit + 1, wanted = Map.insert k want r.wanted}
  Device k ->
    r {server = either (const r.server) identity (subscribe Subscription {page = devicePage k, space = SpaceId "s"} r.server), device = r.device <> [k]}
  Reload -> stepped Refresh r
  Handle -> case r.pending of
    [] -> r
    e : rest -> case e of
      Load a -> stepped (Loaded a (Right (pluginsOf r.server))) r {pending = rest}
      LoadInstalled a -> stepped (LoadedInstalled a (Left (Invalid "not in these runs"))) r {pending = rest}
      EditOptions a p n -> case Map.lookup n r.edits >>= \edit -> Just (edit r.server) of
        Just (Right o) -> stepped (OptionsWritten a p (Right PluginChoice {state = PluginDefault, options = o})) r {pending = rest, server = o, edits = Map.delete n r.edits}
        Just (Left why) -> stepped (OptionsWritten a p (Left (Invalid why))) r {pending = rest, edits = Map.delete n r.edits}
        Nothing -> panic "an edit the shell does not keep"
      other -> panic ("an ask these runs make none of: " <> show other)

-- | Every ask handled, until none is out.
drain :: Bool -> Run -> Run
drain fresh r = if null r.pending then r else drain fresh (play fresh r Handle)

-- | A run of the steps, from a tab that read the server's options (none)
-- as it started.
runOf :: Bool -> [Step] -> Run
runOf fresh steps =
  drain fresh $
    foldl'
      (play fresh)
      Run {model = initialRead (Just (pluginsOf Nothing)) Nothing 0, server = Nothing, edits = mempty, nextEdit = 0, pending = [], wanted = mempty, device = []}
      (steps <> [Reload])

-- | What the run must end with: the other device's calendars all on the
-- server, each of the tab's as its last click wanted, and the tab holding
-- what the server keeps.
holds :: Run -> Property
holds r =
  let onServer = map (\s -> s.page) (subscriptions r.server)
   in counterexample ("server: " <> show r.server <> "\ntab: " <> show (shownOptions r.model calendarId)) $
        conjoin
          [ conjoin [counterexample ("the other device's " <> show k <> " lost") (devicePage k `elem` onServer) | k <- r.device]
          , conjoin [counterexample ("the tab's " <> show k) ((tabPage k `elem` onServer) === want) | (k, want) <- Map.toList r.wanted]
          , shownOptions r.model calendarId === r.server
          ]

spec :: Spec
spec = describe "Wiki.App.View.Plugins.Machine, an edit of a plugin's options" $ do
  modifyMaxSuccess (const 2000) . prop "keeps what another device wrote, and makes each click's change" $
    forAll genSteps $ \steps ->
      let devicesBetween = any isClick (drop 1 (dropWhile (not . isDevice) steps))
       in cover 30 devicesBetween "another device wrote before a click"
            $ cover 20 (length [() | Click _ <- steps] >= 3) "three clicks or more"
            $ holds (runOf True steps)

  it "drops an edit that waits when another reader signs in: the shell forgets it, and no write goes for it" $ do
    let start = Run {model = initialRead (Just (pluginsOf Nothing)) Nothing 0, server = Nothing, edits = mempty, nextEdit = 0, pending = [], wanted = mempty, device = []}
        -- A read out, and the edit waiting behind it.
        waiting = play True (stepped Refresh start) (Click 1)
        signedIn = stepped (Given 1) waiting
    Map.keys waiting.edits `shouldBe` [0]
    Map.keys signedIn.edits `shouldBe` []
    -- The read of the reader before answers: nothing is sent for the edit.
    let answered = drain True signedIn
    answered.server `shouldBe` Nothing
    [() | EditOptions {} <- answered.pending] `shouldBe` []

  prop "fails when the edit is made on the options the tab held (the rule shown able to fail)" $
    expectFailure (holds (runOf False [Device 1, Click 2]))
  where
    isClick = \case
      Click _ -> True
      _ -> False
    isDevice = \case
      Device _ -> True
      _ -> False
