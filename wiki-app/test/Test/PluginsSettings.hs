-- | Which plugins are on, as the settings change it: the in-memory
-- backend's rules ("Wiki.App.Backend.Mem.State"'s 'setPluginStateIn',
-- 'setPluginOptionsIn' and 'setWikiPluginsIn', the demo's and the native
-- tests' server), and the
-- plugins' state ("Wiki.App.View.Plugins.Machine"), the one machine the
-- shell keeps for the settings' section "Plugins", the administration's
-- switch and the context's plugins, on generated runs.
--
-- = The model of the server
--
-- The runs' server is the in-memory state itself, with two readers, the
-- demo's editor and its administrator. Its rules are @wiki-server@'s
-- ("Wiki.Server.Storage.Plugins", "Wiki.Server.Plugins"): the id's form,
-- a first choice refused once a user has choices kept for 100 plugins, a
-- plugin given back to its default with no options no longer kept, a
-- plugin's options set apart from its state, @null@ refused as options,
-- the plugins off for the wiki kept apart from the users' choices, and the
-- administrator's set set by an administrator only. The first group of
-- this spec checks each against the server's words. Besides the machine's
-- asks, the wiki changes elsewhere: another administrator turns a plugin
-- off or on for everyone ('WikiOff'), another tab of the reader sets a
-- state ('OtherTab') or a plugin's options ('OtherOptions'), or fills the
-- reader's choices up to the bound
-- ('Fill'), so that a write is refused. An answer can be lost on the way
-- after the server handled the ask ('Lose'): the machine hears
-- 'Unreachable'.
--
-- The reader flips switches in the section ('Click') and boxes in the
-- administration ('Tick'), a plugin's surface sets the plugin's options
-- ('SetOptions'), the shell loads the session again ('Reload'),
-- a view opens ('OpenView'), and another reader signs in ('SwitchUser');
-- the server refuses the editor's saves of the wiki's set.
--
-- External plugins: the reader sets who may add them ('Policy'), picks a
-- plugin's files to add one or to replace one of the rows shown
-- ('Pick', 'PickReplace'), confirms the pick after the warning, as the
-- view draws it ('Confirm'), or with what an older pick or another
-- warning showed ('ConfirmStale'), drops it ('Drop'), and removes a row
-- ('RemoveRow'), or a plugin with a hash no row shows ('RemoveStale').
-- Elsewhere, another administrator replaces the wiki's plugin
-- ('OtherReplace') or sets the policy ('OtherPolicy'). The server's rules
-- are the in-memory backend's ('installExternalIn', 'removeExternalIn',
-- 'setExternalPolicyIn'), which the backend's contract holds equal to the
-- server's: the policy, the ids, @replaces@, the bounds.
--
-- A read is two asks, one after the other: what is on, then the external
-- plugins installed ("Wiki.Api.Plugins.External"), each handled by the
-- server apart, so that a change elsewhere can come between them. The
-- runs' server has external plugins installed under the policy that lets
-- users add theirs, one of the wiki's and one of the editor's own, so that
-- the two readers are answered different lists.
--
-- Each ask has three moments: the shell sends it, the server handles it
-- (a read takes what is on then; a write changes it and answers), and the
-- answer comes back. The server handles asks in the order sent, and the
-- answers come back in any order ('Handle', 'Deliver').
--
-- = The HTTP backend's cache
--
-- The runs go once over the in-memory backend, which caches nothing, and
-- once over the HTTP backend's cache ("Wiki.App.Backend.Http.Cache"),
-- with its own functions: the first load's read is in it, as the page the
-- server prerendered carries it; a read is answered from it at once when
-- it holds what is on, and otherwise stores its answer if the cache did
-- not change since the read was sent; a write's answer, failed or not,
-- and a sign-in empty it. Changes elsewhere do not reach it.
--
-- = The rules
--
-- One ask out at a time, across reads (each of its two requests), writes
-- and saves, and across sessions; the second request of a read sent as
-- soon as the first answers; no write that was not asked for in the session it goes out
-- in; no answer of an earlier session changes what the views show; no
-- read anew when a view opens on what is read. Once nothing is out, waits
-- or is wanted: a read was sent after every load of the session and every
-- answer of a write or a save; if a read handled after every change
-- elsewhere was taken, the value is the server's; no switch or box shows
-- a change that is not out, and no plugin is given options that are not
-- out. A refusal is not shown once the last answer about its plugin, or
-- the last save's, is a success. A plugin is given the options last chosen
-- for it while their write is out or waits, and a write of options sent
-- carries the options last chosen. An upload goes once for each pick the
-- reader confirmed in this session, and never for a confirmation of
-- another pick; a removal only of a plugin a row showed; a pick never
-- outlives its session; an upload's or a removal's answer is in what the
-- editor is given in the step it comes; nothing shown changes or waits
-- once nothing is out, and a refusal of a plugin's upload or removal is
-- not shown once its last answer is a success. Each rule is shown able to
-- fail, with a fault put in the step.
module Test.PluginsSettings (spec) where

import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Protolude
import Test.Hspec
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAllShrinkShow, frequency, listOf, shrinkList, withNumTests)
import Test.QuickCheck qualified as QC
import Wiki.Api.Plugins (PluginChoice (..), PluginId (..), PluginState (..), Plugins (..), WikiPlugins (..), maxPluginsPerUser, optionsNull, pluginIdRule)
import Wiki.Api.Plugins.External (Contribution (..), ExternalManifest (..), ExternalPlugin (..), ExternalPlugins (..), ExternalPolicy (..), Owner (..), Permission (..), ownerOf)
import Wiki.App.Backend (WikiError (..))
import Wiki.App.Backend.Http.Cache (Cache (externalPlugins, plugins), Reading (..), Stored (cache), afterWrite, changedBy, emptyCache, kept, storedAnswer, storedOf)
import Wiki.App.Backend.Mem.State (MemState (..), externalPluginsIn, installExternalIn, pluginsIn, removeExternalIn, setExternalPolicyIn, setPluginOptionsIfNoneIn, setPluginOptionsIn, setPluginStateIn, setWikiPluginsIn, wikiPluginsIn)
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin (Manifest (..))
import Wiki.App.Plugin.Registry (manifests, optionsFor)
import Wiki.App.View.Latest (madeAfter)
import Wiki.App.View.Plugins.Machine
import Wiki.Core.Access (Access (..))
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Permission (Grants (..))

spec :: Spec
spec = describe "plugins in the settings" $ do
  memRules
  machine
  externalRuns
  wikiSwitch

--------------------------------------------------------------------------------
-- The in-memory backend's rules

-- | The demo's wiki with someone signed in.
as :: Text -> MemState
as u = (demoState demoNow) {current = Just (UserId ("user-" <> u))}

sure :: (Show e) => Either e a -> a
sure = either (panic . show) identity

assistant, errors :: PluginId
assistant = PluginId "assistant"
errors = PluginId "errors"

choice :: PluginState -> PluginChoice
choice s = PluginChoice {state = s, options = Nothing}

memRules :: Spec
memRules = describe "in the in-memory backend, by the server's rules" $ do
  it "keeps a user's state by plugin, and nothing for a plugin given back to its default" $ do
    let (st1, c) = sure (setPluginStateIn assistant PluginOff (as "editor"))
    c `shouldBe` choice PluginOff
    (\p -> p.mine) <$> pluginsIn st1 `shouldBe` Right (Map.fromList [(assistant, choice PluginOff)])
    -- Another user's choices are their own.
    (\p -> p.mine) <$> pluginsIn st1 {current = Just (UserId "user-admin")} `shouldBe` Right mempty
    let (st2, back) = sure (setPluginStateIn assistant PluginDefault st1)
    back `shouldBe` choice PluginDefault
    (\p -> p.mine) <$> pluginsIn st2 `shouldBe` Right mempty
    st2.pluginChoices `shouldBe` mempty

  it "refuses as the server does: an id that is not one, nobody signed in, a first choice past the bound" $ do
    leftToMaybe (setPluginStateIn assistant PluginOn (as "editor") {current = Nothing}) `shouldBe` Just Forbidden
    leftToMaybe (setPluginStateIn (PluginId "Not one") PluginOn (as "editor")) `shouldBe` Just (Invalid pluginIdRule)
    -- The id first, as the server reads the address before anything else.
    leftToMaybe (setPluginStateIn (PluginId "Not one") PluginOn (as "editor") {current = Nothing}) `shouldBe` Just (Invalid pluginIdRule)
    let full = foldl' (\st k -> fst (sure (setPluginStateIn (PluginId ("p" <> show k)) PluginOn st))) (as "editor") [1 .. maxPluginsPerUser]
    leftToMaybe (setPluginStateIn assistant PluginOn full)
      `shouldBe` Just (Invalid "You have choices kept for 100 plugins already, the most a user has: give one of them back to its default, with no options, first.")
    -- A plugin kept already may change, and one given back makes room.
    isRight (setPluginStateIn (PluginId "p1") PluginOff full) `shouldBe` True
    let (room, _) = sure (setPluginStateIn (PluginId "p1") PluginDefault full)
    isRight (setPluginStateIn assistant PluginOn room) `shouldBe` True

  it "keeps a plugin's options apart from its state, and refuses null as options" $ do
    let value = Number 1
        (st1, c) = sure (setPluginOptionsIn assistant (Just value) (as "editor"))
    c `shouldBe` PluginChoice {state = PluginDefault, options = Just value}
    let (st2, c2) = sure (setPluginStateIn assistant PluginOff st1)
    c2 `shouldBe` PluginChoice {state = PluginOff, options = Just value}
    leftToMaybe (setPluginOptionsIn assistant (Just Null) st2) `shouldBe` Just (Invalid optionsNull)
    -- Cleared, with the state back to its default, the plugin is no
    -- longer kept.
    let (st3, _) = sure (setPluginOptionsIn assistant Nothing st2)
        (st4, _) = sure (setPluginStateIn assistant PluginDefault st3)
    st4.pluginChoices `shouldBe` mempty

  it "answers what is on to anyone who may read the wiki, and refuses a closed wiki to nobody" $ do
    let nobody = (as "editor") {current = Nothing}
    pluginsIn nobody `shouldBe` Right Plugins {offForWiki = mempty, mine = mempty}
    pluginsIn nobody {grants = nobody.grants {access = Closed}} `shouldBe` Left Forbidden

  it "turns a plugin off for the wiki, for an administrator only, keeping each user's choice" $ do
    let (st1, _) = sure (setPluginStateIn errors PluginOn (as "editor"))
    leftToMaybe (setWikiPluginsIn WikiPlugins {off = Set.fromList [errors]} st1) `shouldBe` Just Forbidden
    leftToMaybe (wikiPluginsIn st1) `shouldBe` Just Forbidden
    let (st2, w) = sure (setWikiPluginsIn WikiPlugins {off = Set.fromList [errors]} st1 {current = Just (UserId "user-admin")})
    w `shouldBe` WikiPlugins {off = Set.fromList [errors]}
    sure (wikiPluginsIn st2) `shouldBe` w
    let editor = st2 {current = Just (UserId "user-editor")}
    pluginsIn editor `shouldBe` Right Plugins {offForWiki = Set.fromList [errors], mine = Map.fromList [(errors, choice PluginOn)]}
    -- Back on for the wiki: the editor's choice applies again.
    let (st3, _) = sure (setWikiPluginsIn WikiPlugins {off = mempty} st2)
    pluginsIn st3 {current = Just (UserId "user-editor")} `shouldBe` Right Plugins {offForWiki = mempty, mine = Map.fromList [(errors, choice PluginOn)]}

  it "refuses the wiki's set as the server does: an id that is not one, more than 100" $ do
    let admin = as "admin"
    leftToMaybe (setWikiPluginsIn WikiPlugins {off = Set.fromList [PluginId "-x"]} admin) `shouldBe` Just (Invalid pluginIdRule)
    leftToMaybe (setWikiPluginsIn WikiPlugins {off = Set.fromList [PluginId ("p" <> show k) | k <- [1 .. 101 :: Int]]} admin)
      `shouldBe` Just (Invalid "The wiki turns off at most 100 plugins.")
    isRight (setWikiPluginsIn WikiPlugins {off = Set.fromList [PluginId ("p" <> show k) | k <- [1 .. 100 :: Int]]} admin) `shouldBe` True

--------------------------------------------------------------------------------
-- Runs of the plugins' state

-- | The plugins of the runs: the registry's.
ids :: [PluginId]
ids = map (\m -> m.id) manifests

-- | The reader a session's number names: the two take turns, the
-- administrator first, to whom the server lets the saves of the plugins
-- off for the wiki through.
readerOf :: Int -> Text
readerOf s = if even s then "admin" else "editor"

-- | 'Answer' is what the server answered an ask.
data Answer
  = Read (Either WikiError Plugins)
  | ReadInstalled (Either WikiError ExternalPlugins)
  | Wrote (Either WikiError PluginChoice)
  | SetSaved (Either WikiError WikiPlugins)
  | PolicyWritten (Either WikiError ExternalPlugins)
  | Put (Either WikiError ExternalPlugin)
  | Gone (Either WikiError ())
  deriving stock (Show)

-- | The server's handling of an ask sent with a reader's cookie.
handled :: Text -> Effect -> MemState -> (MemState, Answer)
handled u e st0 = case e of
  Load _ -> (st0, Read (pluginsIn st))
  LoadInstalled _ -> (st0, ReadInstalled (externalPluginsIn st))
  WriteState _ p s -> case setPluginStateIn p s st of
    Left err -> (st0, Wrote (Left err))
    Right (st', c) -> (st' {current = st0.current}, Wrote (Right c))
  WriteOptions _ p o -> case setPluginOptionsIn p o st of
    Left err -> (st0, Wrote (Left err))
    Right (st', c) -> (st' {current = st0.current}, Wrote (Right c))
  -- These runs ask for no edit of options ("Test.PluginsEdits" does).
  EditOptions {} -> panic "an edit of options in a run that makes none"
  EditsDropped {} -> panic "an edit of options in a run that makes none"
  WriteOptionsIfNone _ p v -> case setPluginOptionsIfNoneIn p v st of
    Left err -> (st0, Wrote (Left err))
    Right (st', c) -> (st' {current = st0.current}, Wrote (Right c))
  SaveOff _ off -> case setWikiPluginsIn WikiPlugins {off} st of
    Left err -> (st0, SetSaved (Left err))
    Right (st', w) -> (st' {current = st0.current}, SetSaved (Right w))
  SetPolicy _ policy -> case setExternalPolicyIn policy st of
    Left err -> (st0, PolicyWritten (Left err))
    Right (st', l) -> (st' {current = st0.current}, PolicyWritten (Right l))
  Install _ up -> case installExternalIn installTime up.owner up.manifestText up.bundle up.replaces st of
    Left err -> (st0, Put (Left err))
    Right (st', x) -> (st' {current = st0.current}, Put (Right x))
  Remove _ o pid -> case removeExternalIn o pid st of
    Left err -> (st0, Gone (Left err))
    Right (st', ()) -> (st' {current = st0.current}, Gone (Right ()))
  where
    st = st0 {current = Just (UserId ("user-" <> u))}

-- | 'Step' is one thing that happens in a run. A step that cannot happen in
-- the state it comes to is skipped, so that a run shrinks to any part.
data Step
  = -- | The reader chooses a state for the plugin at this place in the
    -- settings' section.
    Click Int PluginState
  | -- | The reader ticks the box "off for everyone" of the plugin at this
    -- place, or clears it, in the administration.
    Tick Int Bool
  | -- | A surface of the plugin at this place sets the plugin's options.
    SetOptions Int (Maybe Value)
  | -- | The server handles the oldest ask it has not handled.
    Handle
  | -- | The handled answer at this place among those handled comes back.
    Deliver Int
  | -- | The shell loads the session again (after a save of a page, say).
    Reload
  | -- | A view of the plugins opens.
    OpenView
  | -- | Another administrator turns the plugin at this place off for
    -- everyone ('True'), or on.
    WikiOff Int Bool
  | -- | Another tab of the reader sets the plugin at this place.
    OtherTab Int PluginState
  | -- | Another tab of the reader sets the options of the plugin at this
    -- place.
    OtherOptions Int
  | -- | Another tab fills the reader's choices up to the bound.
    Fill
  | -- | The answer to the next ask handled is lost on the way.
    Lose
  | -- | Another reader signs in.
    SwitchUser
  | -- | The reader sets who may add external plugins.
    Policy ExternalPolicy
  | -- | The reader picks the files of a plugin of the id at this place
    -- among 'pickIds', for this owner, its code in this variant; or files
    -- that are no plugin ('Nothing').
    Pick Owner (Maybe (Int, Int))
  | -- | The reader picks the files of another version of the plugin of
    -- the row at this place among those shown, its code in this variant.
    PickReplace Int Int
  | -- | The reader confirms the pick after the warning the view draws.
    Confirm
  | -- | A confirmation of what an older pick, or another warning, showed.
    ConfirmStale
  | -- | The reader drops the pick.
    Drop
  | -- | The reader removes the plugin of the row at this place.
    RemoveRow Int
  | -- | A removal of the plugin of the row at this place, with a hash no
    -- row shows.
    RemoveStale Int
  | -- | Another administrator replaces the wiki's plugin of the id at this
    -- place among 'pickIds', if there is one.
    OtherReplace Int
  | -- | Another administrator sets the policy.
    OtherPolicy ExternalPolicy
  deriving stock (Eq, Show)

-- | The ids the runs' plugins take: the wiki's, the editor's own, and one
-- that is neither's.
pickIds :: [Text]
pickIds = ["spell", "mine", "new"]

-- | When the runs' server installs a plugin.
installTime :: UTCTime
installTime = UTCTime (fromGregorian 2026 11 25) 0

-- | A manifest of a plugin of this id, as its file holds it.
manifestText :: Text -> Text
manifestText pid = "{\"manifest\": 1, \"id\": \"" <> pid <> "\", \"name\": \"" <> T.toTitle pid <> "\", \"version\": \"1.0.0\", \"api\": 1, \"contributes\": {\"diagnostics\": {}}, \"permissions\": [\"document.read\"], \"hosts\": [\"https://" <> pid <> ".example.org\"]}"

-- | A plugin's code, in a variant.
bundleText :: Int -> ByteString
bundleText v = encodeUtf8 ("wikiPlugin.plugin({ diagnostics: () => [] }); // " <> show v)

-- | The files of a plugin of this id, as the view checks them.
filesOf :: Text -> Int -> Either Text PluginFiles
filesOf pid v = chooseFiles (encodeUtf8 (manifestText pid)) (bundleText v)

genRun :: Gen [Step]
genRun =
  QC.scale (* 3) . listOf . frequency $
    [ (8, Click <$> place <*> elements [minBound .. maxBound])
    , (4, Tick <$> place <*> elements [True, False])
    , (3, SetOptions <$> place <*> frequency [(4, Just <$> optionsValue), (2, pure Nothing), (1, pure (Just Null))])
    , (26, pure Handle)
    , (26, Deliver <$> frequency [(6, pure 0), (1, pure 1)])
    , (3, pure Reload)
    , (1, pure OpenView)
    , (2, WikiOff <$> place <*> elements [True, False])
    , (2, OtherTab <$> place <*> elements [minBound .. maxBound])
    , (1, OtherOptions <$> place)
    , (1, pure Fill)
    , (1, pure Lose)
    , (1, pure SwitchUser)
    , (2, Policy <$> elements [minBound .. maxBound])
    , (4, Pick <$> elements [TheWiki, Mine] <*> frequency [(6, Just <$> ((,) <$> chooseInt (0, 2) <*> chooseInt (0, 2))), (1, pure Nothing)])
    , (4, PickReplace <$> chooseInt (0, 1) <*> chooseInt (0, 2))
    , (6, pure Confirm)
    , (1, pure ConfirmStale)
    , (1, pure Drop)
    , (2, RemoveRow <$> chooseInt (0, 1))
    , (1, RemoveStale <$> chooseInt (0, 1))
    , (1, OtherReplace <$> chooseInt (0, 2))
    , (1, OtherPolicy <$> elements [minBound .. maxBound])
    ]
  where
    place = chooseInt (0, length ids - 1)
    optionsValue = Number . fromIntegral <$> chooseInt (1, 3)

shrinkRun :: [Step] -> [[Step]]
shrinkRun = shrinkList $ \case
  Deliver i -> Deliver <$> [0 .. i - 1]
  _ -> []

-- | An ask the shell made for the plugins' state.
data Out = Out
  { effect :: Effect
  , reader :: Text
  , inSession :: Int
  , answer :: Maybe Answer
  , changesSeen :: Int
  -- ^ How many changes elsewhere (and answers lost) there had been when
  -- the server handled it, or, for a read the cache answered, when the
  -- server handled the read whose answer the cache kept.
  , sentWith :: Maybe Stored
  -- ^ Over the HTTP backend's cache, for a read sent to the server: the
  -- cache as it was when the read was sent ('storedAnswer').
  , fromCache :: Bool
  -- ^ Whether the HTTP backend's cache answered it, without the server.
  , owedSeen :: Int
  -- ^ How many reads were owed when it was sent ('owed'); for the second
  -- request of a read, when its first was sent.
  }
  deriving stock (Show)

-- | A run under way.
data World = World
  { model :: Model
  , stepper :: Event -> Model -> (Model, [Effect])
  -- ^ The machine's step: 'step', or a fault put in to show a rule able
  -- to fail.
  , backend :: MemState
  , tab :: Maybe Stored
  -- ^ The HTTP backend's cache, when the run is over it; 'Nothing' for a
  -- run over the in-memory backend, which caches nothing.
  , cacheSeen :: Int
  -- ^ The changes elsewhere seen by the read whose answer the cache keeps.
  , cacheSeenInstalled :: Int
  -- ^ The same, for the plugins installed the cache keeps.
  , outs :: [Out]
  , turn :: Int
  , losing :: Bool
  -- ^ Whether the next answer handled is lost.
  , changes :: Int
  -- ^ The changes made elsewhere, and the answers lost, so far.
  , fresh :: Bool
  -- ^ Whether the model has taken, in this session, a read the server
  -- handled after every change elsewhere and every answer lost: from then
  -- on, what it knows is the server's.
  , freshInstalled :: Bool
  -- ^ The same, for the plugins installed.
  , firstOwed :: Int
  -- ^ The reads owed when the first request of the read whose second is
  -- sent next was sent.
  , owed :: Int
  -- ^ How many reads the model owes: one for each load of the session,
  -- and one for each answer of a write or a save of this session, which
  -- says one part of what is on only. A write of options owes none when
  -- it succeeded over what is on, read (its answer is the plugin's choice
  -- as the server keeps it after the write), or when the server could not
  -- be reached (a read would not reach it either): either read could be
  -- answered by the service worker's copy from before the write
  -- ('wroteOptions'). A success with nothing read to put it into owes
  -- one, as a refusal does.
  , paid :: Int
  -- ^ The most reads owed when a read whose answer came was sent.
  , chosen :: [(Int, Write)]
  -- ^ The writes the reader asked for, with the session they were asked
  -- in.
  , lastWrite :: Map PluginId Bool
  -- ^ Whether the last answer to a write of each plugin's state taken in
  -- this session was a success.
  , optionsTold :: Map PluginId WikiError
  -- ^ The refusal of the last write of each plugin's options answered in
  -- this session, until options are chosen again: what the plugin's
  -- surfaces are to be told.
  , lastSave :: Maybe Bool
  -- ^ Whether the last answer to a save taken in this session was one.
  , lastOptions :: Map PluginId (Maybe Value)
  -- ^ The options last chosen for each plugin in this session.
  , givenOptions :: Map PluginId (Maybe Value)
  -- ^ The options last chosen for each plugin whose write the model took
  -- up, until the answer to a write of those options comes: what the
  -- plugin is given meanwhile.
  , otherTab :: Bool
  -- ^ Whether another tab of the reader made a choice in this run.
  , learntOther :: Bool
  -- ^ Whether the model took a read handled after the other tab's choice
  -- and every other change.
  , seen :: [Text]
  , trace :: [Text]
  , faults :: [Text]
  , confirmed :: [(Int, Upload)]
  -- ^ The uploads the reader confirmed, each with its session, until one
  -- goes out for it.
  , lastExternal :: Map (Owner, PluginId) Bool
  -- ^ Whether the last answer to an upload or a removal of each plugin
  -- taken in this session was a success.
  , lastPolicy :: Maybe Bool
  -- ^ Whether the last answer to a write of the policy taken in this
  -- session was one.
  }

-- | The shell started, its first load read with it, over the in-memory
-- backend.
start :: World
start = startOver Nothing

-- | The shell started over the HTTP backend's cache, which holds the
-- first load's read, as the page the server prerendered carries it.
startCached :: World
startCached = startOver (Just (storedOf emptyCache))

startOver :: Maybe Stored -> World
startOver tab =
  World
    { model = initialRead (rightToMaybe firstRead) (rightToMaybe firstInstalled) 0
    , stepper = step
    , backend = withInstalled (as "admin")
    , tab = (\t -> t {cache = (t.cache) {plugins = Just firstRead, externalPlugins = Just firstInstalled}}) <$> tab
    , cacheSeen = 0
    , cacheSeenInstalled = 0
    , outs = []
    , turn = 0
    , losing = False
    , changes = 0
    , fresh = True
    , freshInstalled = True
    , firstOwed = 0
    , owed = 0
    , paid = 0
    , chosen = []
    , lastWrite = mempty
    , optionsTold = mempty
    , lastSave = Nothing
    , lastOptions = mempty
    , givenOptions = mempty
    , otherTab = False
    , learntOther = False
    , seen = []
    , trace = []
    , faults = []
    , confirmed = []
    , lastExternal = mempty
    , lastPolicy = Nothing
    }
  where
    firstRead = pluginsIn (as "admin")
    firstInstalled = externalPluginsIn (withInstalled (as "admin"))

-- | A plugin installed in the runs' server: its id, and whose it is.
installedPlugin :: Text -> Bool -> ExternalPlugin
installedPlugin pid mine =
  ExternalPlugin
    { manifest =
        ExternalManifest
          { id = PluginId pid
          , name = T.toTitle pid
          , version = "1.0.0"
          , description = ""
          , api = 1
          , contributes = Set.singleton Diagnostics
          , permissions = Set.singleton DocumentRead
          , hosts = []
          }
    , bundle = "b-" <> pid
    , size = 10
    , mine
    , installedAt = UTCTime (fromGregorian 2026 11 25) 0
    }

-- | The runs' server with external plugins: one of the wiki's, one of the
-- editor's own, under the policy that lets users add theirs.
withInstalled :: MemState -> MemState
withInstalled st =
  st
    { externalPolicy = ExternalUsers
    , externalWiki = Map.fromList [(PluginId "spell", installedPlugin "spell" False)]
    , externalOwn = Map.fromList [(UserId "user-editor", Map.fromList [(PluginId "mine", installedPlugin "mine" True)])]
    }

-- | The world after a step, with the rule of what a plugin's surfaces are
-- told checked once the step is whole ('toldChecked').
play :: World -> Step -> World
play w s = toldChecked (playing w s)

playing :: World -> Step -> World
playing w = \case
  Click i s -> case (atMay ids i, knownNow w.model) of
    (Just p, Just known)
      | not (Set.member p known.offForWiki) ->
          afterEvent ("chooses " <> p.text <> " " <> show s) (Chosen p s) w {chosen = (w.turn, StateWrite p s) : w.chosen, seen = ["a choice after a read learnt another tab's" | w.learntOther] <> w.seen}
    _ -> w
  Tick i isOff -> case (atMay ids i, shownOff w.model) of
    (Just p, Just now') ->
      let next = (if isOff then Set.insert else Set.delete) p now'
       in afterEvent ("ticks " <> p.text <> if isOff then " off for everyone" else " on for everyone") (Ticked p isOff) w {chosen = (w.turn, OffWrite next) : w.chosen}
    _ -> w
  SetOptions i o -> case atMay ids i of
    Just p ->
      let w1 =
            afterEvent ("sets the options of " <> p.text <> " to " <> show o) (OptionsChosen p o) $
              w
                { chosen = (w.turn, OptionsWrite p o) : w.chosen
                , lastOptions = Map.insert p o w.lastOptions
                , -- A new choice for the plugin is what it is to be given.
                  givenOptions = Map.delete p w.givenOptions
                , seen = ["options chosen with an ask out" | not (null w.outs)] <> w.seen
                }
          -- The model sent a write of these options, or put one in its
          -- turn: the plugin is given them until their write answers.
          took =
            (w.turn, OptionsWrite p o) `elem` w1.model.queued
              || any (\x -> case x.effect of WriteOptions _ q o' -> q == p && o' == o; _ -> False) (drop (length w.outs) w1.outs)
       in -- A choice is the plugin's last, written or not: a refusal of
          -- earlier options is no longer told.
          givenChecked
            w1
              { givenOptions = if took then Map.insert p o w1.givenOptions else w1.givenOptions
              , optionsTold = Map.delete p w1.optionsTold
              , seen = ["options chosen after a refusal of options" | Map.member p w1.optionsTold] <> w1.seen
              }
    Nothing -> w
  Handle -> case break (isNothing . (\o -> o.answer)) w.outs of
    (earlier, o : later') ->
      let (backend, a) = handled o.reader o.effect w.backend
          lost = w.losing
          a' = if lost then lostAnswer o.effect else a
          changes = if lost then w.changes + 1 else w.changes
       in noted ("the server handles " <> show o.effect <> if lost then ", its answer lost" else "") w {backend, outs = earlier <> [o {answer = Just a', changesSeen = changes}] <> later', losing = False, changes, fresh = w.fresh && not lost, freshInstalled = w.freshInstalled && not lost}
    _ -> w
  Deliver i -> case atMay [(k, o, a) | (k, o) <- zip [0 :: Int ..] w.outs, Just a <- [o.answer]] i of
    Just (k, o, a) ->
      let ours = o.inSession == w.turn
          -- The HTTP backend has done its part before the machine hears
          -- the answer: a read's answer stored, the cache emptied by a
          -- write, whatever it answered.
          w' = arrived o a w {outs = [x | (j, x) <- zip [0 ..] w.outs, j /= k]}
          w2 = case (o.effect, a) of
            (Load t, Read r) ->
              let upToDate = ours && isRight r && o.changesSeen == w.changes
               in afterEvent (if o.fromCache then "a read comes back from the cache" else "a read comes back") (Loaded t r) $
                    w'
                      { fresh = w'.fresh || upToDate
                      , firstOwed = o.owedSeen
                      , learntOther = w'.learntOther || (upToDate && w'.otherTab)
                      , seen = ["off for the wiki, read" | ours, Right k' <- [r], not (Set.null k'.offForWiki)] <> ["a read from the cache" | o.fromCache] <> w'.seen
                      }
            (LoadInstalled t, ReadInstalled r) ->
              let upToDate = ours && isRight r && o.changesSeen == w.changes
               in afterEvent (if o.fromCache then "the plugins installed come back from the cache" else "the plugins installed come back") (LoadedInstalled t r) $
                    w'
                      { freshInstalled = w'.freshInstalled || upToDate
                      , -- The read is done once its second request answered.
                        paid = if ours then max w'.paid o.owedSeen else w'.paid
                      , seen = ["the plugins installed, read" | ours, Right got <- [r], not (null got.external)] <> w'.seen
                      }
            (WriteState t p _, Wrote r) ->
              let tag = case r of
                    Right _ -> "a write taken"
                    Left (Invalid _) -> "a write refused"
                    Left _ -> "a write lost"
               in afterEvent "a write comes back" (Written t p r) $
                    w'
                      { seen = [tag | ours] <> ["a write after a save" | ours, isRight r, "a save taken" `elem` w'.seen] <> w'.seen
                      , lastWrite = if ours then Map.insert p (isRight r) w'.lastWrite else w'.lastWrite
                      , owed = if ours then w'.owed + 1 else w'.owed
                      }
            (WriteOptions t p o', Wrote r) ->
              let tag = case r of
                    Right _ -> "an options write taken"
                    Left (Invalid _) -> "an options write refused"
                    Left _ -> "an options write lost"
                  owes = case r of
                    Left (Unreachable _) -> False
                    Left _ -> True
                    Right _ -> isNothing (knownNow w'.model)
                  w3 =
                    afterEvent "a write of options comes back" (OptionsWritten t p r) $
                      w'
                        { seen = [tag | ours] <> ["an options write taken with nothing read" | ours, isRight r, isNothing (knownNow w'.model)] <> w'.seen
                        , optionsTold = if ours then either (\e -> Map.insert p e) (const (Map.delete p)) r w'.optionsTold else w'.optionsTold
                        , owed = if ours && owes then w'.owed + 1 else w'.owed
                        , -- The answer to these options came: from now on
                          -- the plugin is given what the model holds.
                          givenOptions = if ours && Map.lookup p w'.givenOptions == Just o' then Map.delete p w'.givenOptions else w'.givenOptions
                        }
               in -- A write that could not reach the server leaves what is
                  -- held as it was.
                  w3 {faults = w3.faults <> ["an options write that did not reach the server changed what is held" | ours, Left (Unreachable _) <- [r], w3.model.known /= w'.model.known]}
            (SetPolicy t _, PolicyWritten r) ->
              afterEvent "a write of the policy comes back" (PolicySaved t r) $
                w'
                  { seen = ["a policy saved" | ours, isRight r] <> w'.seen
                  , lastPolicy = if ours then Just (isRight r) else w'.lastPolicy
                  , owed = if ours then w'.owed + 1 else w'.owed
                  }
            (Install t up, Put r) ->
              let tag = case r of
                    Right _ -> "an upload taken"
                    Left (Conflict why) | "replaced since" `T.isInfixOf` why -> "an upload of a version replaced since refused"
                    Left (Unreachable _) -> "an upload lost"
                    Left _ -> "an upload refused"
                  w3 =
                    afterEvent "an upload comes back" (Uploaded t up.owner up.id r) $
                      w'
                        { seen = [tag | ours] <> w'.seen
                        , lastExternal = if ours then Map.insert (up.owner, up.id) (isRight r) w'.lastExternal else w'.lastExternal
                        , owed = if ours then w'.owed + 1 else w'.owed
                        }
               in -- The plugin as installed is what the editor is given,
                  -- in the step its answer comes.
                  w3 {faults = w3.faults <> ["the answer to the upload of " <> up.id.text <> " is not in what the editor is given" | ours, Right x <- [r], x `notElem` (heldInstalled w3.model).external, isJust (installedNow w3.model)]}
            (Remove t whose pid, Gone r) ->
              let w3 =
                    afterEvent "a removal comes back" (Removed t whose pid r) $
                      w'
                        { seen = ["a removal taken" | ours, isRight r] <> w'.seen
                        , lastExternal = if ours then Map.insert (whose, pid) (isRight r) w'.lastExternal else w'.lastExternal
                        , owed = if ours then w'.owed + 1 else w'.owed
                        }
               in w3 {faults = w3.faults <> ["the removed " <> pid.text <> " is still in what the editor is given" | ours, isRight r, any (\x -> ownerOf x == whose && x.manifest.id == pid) (heldInstalled w3.model).external]}
            (SaveOff t _, SetSaved r) ->
              afterEvent "a save comes back" (Saved t r) $
                w'
                  { seen = ["a save taken" | ours, isRight r] <> w'.seen
                  , lastSave = if ours then Just (isRight r) else w'.lastSave
                  , owed = if ours then w'.owed + 1 else w'.owed
                  }
            _ -> w'
       in -- An answer to an ask of an earlier session changes nothing the
          -- views show; its only effect is the next ask, in its turn: a
          -- write of this session that waited goes out ('sentNext').
          w2 {faults = w2.faults <> ["the answer to " <> show o.effect <> ", of an earlier session, changed what is shown" | not ours, shown w2.model /= shown w.model || w.model.queued /= sentNext w w2 <> w2.model.queued]}
    Nothing -> w
  Reload ->
    afterEvent "the shell loads the session" Refresh $
      w
        { owed = w.owed + 1
        , seen = ["a load with an ask out" | not (null w.outs)] <> ["a load with a save out" | any (isSave . (\o -> o.effect)) w.outs] <> w.seen
        }
  OpenView -> afterEvent "a view opens" Opened w {seen = ["a view opened with an ask out" | not (null w.outs)] <> w.seen}
  WikiOff i isOff -> case atMay ids i of
    Just p ->
      let st = w.backend
          off' = (if isOff then Set.insert else Set.delete) p st.pluginsOff
       in elsewhere ("another administrator turns " <> p.text <> if isOff then " off" else " on") w {backend = st {pluginsOff = off'}}
    Nothing -> w
  OtherTab i s -> case atMay ids i of
    Just p -> case setPluginStateIn p s w.backend {current = Just (UserId ("user-" <> readerOf w.turn))} of
      Right (st', _) -> elsewhere ("another tab sets " <> p.text <> " " <> show s) w {backend = st' {current = w.backend.current}, otherTab = True, learntOther = False}
      Left _ -> w
    Nothing -> w
  OtherOptions i -> case atMay ids i of
    Just p -> case setPluginOptionsIn p (Just (Number 9)) w.backend {current = Just (UserId ("user-" <> readerOf w.turn))} of
      Right (st', _) -> elsewhere ("another tab sets the options of " <> p.text) w {backend = st' {current = w.backend.current}, otherTab = True, learntOther = False}
      Left _ -> w
    Nothing -> w
  Fill ->
    let u = UserId ("user-" <> readerOf w.turn)
        st = w.backend
        others = Map.fromList [(PluginId ("other" <> show k), choice PluginOn) | k <- [1 .. maxPluginsPerUser]]
     in elsewhere "another tab fills the choices" w {backend = st {pluginChoices = Map.insertWith (\_ old -> Map.union old (Map.fromList (take (maxPluginsPerUser - Map.size old) (Map.toList others)))) u others st.pluginChoices}}
  Lose -> noted "the next answer will be lost" w {losing = True}
  Policy policy -> afterEvent ("sets the policy " <> show policy) (PolicyChosen policy) w {chosen = (w.turn, PolicyWrite policy) : w.chosen}
  Pick owner which ->
    let picked' = case which of
          Just (i, v) -> fromMaybe (Left "no id") (filesOf <$> atMay pickIds i <*> pure v)
          Nothing -> chooseFiles "{}" (bundleText 0)
     in afterEvent ("picks files for " <> show owner) (FilesPicked w.turn owner Nothing picked') w
  PickReplace i v -> case atMay (rows w.model) i of
    Just x -> afterEvent ("picks another version of " <> x.manifest.id.text) (FilesPicked w.turn (ownerOf x) (Just (x.manifest.id, x.bundle)) (filesOf x.manifest.id.text v)) w
    Nothing -> w
  -- What the warning shows, confirmed: as the view draws the pick.
  Confirm -> case w.model.picked of
    Just p
      | Right f <- p.files ->
          let up = Upload {owner = p.owner, id = f.manifest.id, manifestText = f.manifestText, bundle = f.bundle, replaces = snd <$> p.replacing}
              c = Confirmation {pick = p.number, owner = p.owner, id = f.manifest.id, hash = f.hash, hosts = f.manifest.hosts, replaces = snd <$> p.replacing}
           in afterEvent ("confirms the upload of " <> f.manifest.id.text) (Confirmed c) w {chosen = (w.turn, InstallWrite up) : w.chosen, confirmed = (w.turn, up) : w.confirmed}
    _ -> w
  ConfirmStale -> case w.model.picked of
    Just p
      | Right f <- p.files ->
          let older = p.number > 0
              stale = Confirmation {pick = if older then p.number - 1 else p.number, owner = p.owner, id = f.manifest.id, hash = f.hash, hosts = if older then f.manifest.hosts else "https://elsewhere.example.org" : f.manifest.hosts, replaces = snd <$> p.replacing}
           in afterEvent "confirms what another warning showed" (Confirmed stale) w {seen = "a stale confirmation" : w.seen}
    _ -> w
  Drop -> afterEvent "drops the pick" PickDropped w
  RemoveRow i -> case atMay (rows w.model) i of
    Just x -> afterEvent ("removes " <> x.manifest.id.text) (RemoveChosen (ownerOf x) x.manifest.id x.bundle) w {chosen = (w.turn, RemoveWrite (ownerOf x) x.manifest.id) : w.chosen}
    Nothing -> w
  RemoveStale i -> case atMay (rows w.model) i of
    Just x -> afterEvent ("removes " <> x.manifest.id.text <> " with a hash no row shows") (RemoveChosen (ownerOf x) x.manifest.id (x.bundle <> "0")) w
    Nothing -> w
  OtherReplace i -> case atMay pickIds i of
    Just pid -> case installExternalIn installTime TheWiki (manifestText pid) (bundleText (100 + w.changes)) ((\x -> x.bundle) <$> Map.lookup (PluginId pid) w.backend.externalWiki) w.backend {current = Just (UserId "user-admin")} of
      Right (st', _) -> elsewhere ("another administrator replaces " <> pid) w {backend = st' {current = w.backend.current}, freshInstalled = False}
      Left _ -> w
    Nothing -> w
  OtherPolicy policy -> elsewhere ("another administrator sets the policy " <> show policy) w {backend = w.backend {externalPolicy = policy}, freshInstalled = False}
  SwitchUser ->
    let next = w.turn + 1
     in -- The shell gives the new session, and loads it. The sign-in
        -- empties the HTTP backend's cache.
        afterEvent "the shell loads the new session" Refresh
          . (\w' -> w' {owed = w'.owed + 1})
          . afterEvent ("reader " <> readerOf next <> " signs in") (Given next)
          $ w
            { turn = next
            , fresh = False
            , freshInstalled = False
            , tab = changedBy (const emptyCache) <$> w.tab
            , lastWrite = mempty
            , optionsTold = mempty
            , lastSave = Nothing
            , lastOptions = mempty
            , givenOptions = mempty
            , confirmed = []
            , lastExternal = mempty
            , lastPolicy = Nothing
            , otherTab = False
            , learntOther = False
            , seen = ["a switch with an ask out" | not (null w.outs)] <> w.seen
            }
  where
    lostAnswer = \case
      Load _ -> Read (Left (Unreachable "lost"))
      LoadInstalled _ -> ReadInstalled (Left (Unreachable "lost"))
      WriteState {} -> Wrote (Left (Unreachable "lost"))
      WriteOptions {} -> Wrote (Left (Unreachable "lost"))
      EditOptions {} -> Wrote (Left (Unreachable "lost"))
      EditsDropped {} -> Wrote (Left (Unreachable "lost"))
      WriteOptionsIfNone {} -> Wrote (Left (Unreachable "lost"))
      SaveOff {} -> SetSaved (Left (Unreachable "lost"))
      SetPolicy {} -> PolicyWritten (Left (Unreachable "lost"))
      Install {} -> Put (Left (Unreachable "lost"))
      Remove {} -> Gone (Left (Unreachable "lost"))
    isSave = \case
      SaveOff {} -> True
      _ -> False

-- | What the views show of the model: what is known, the changes not done,
-- and the refusals. What waits its turn is checked apart ('sentNext').
shown :: Model -> ((Maybe (Either WikiError Plugins), Maybe (Either WikiError ExternalPlugins), Map PluginId PluginState, Map PluginId (Maybe Value), Maybe (Set PluginId), (Map PluginId WikiError, Map PluginId WikiError), Maybe WikiError), (Maybe ExternalPolicy, Maybe WikiError, Maybe Picked, Map (Owner, PluginId) Change, Map (Owner, PluginId) WikiError))
shown m = ((m.known, m.installed, m.writing, m.writingOptions, m.wantedOff, (m.refused, m.optionsRefused), m.problem), (m.wantedPolicy, m.policyProblem, m.picked, m.changing, m.externalRefused))

-- | The rows of external plugins the views show: what is installed, as
-- read in this session.
rows :: Model -> [ExternalPlugin]
rows m = maybe [] (\i -> i.external) (installedNow m)

-- | The writes a step sent, from one world to the next, each with the
-- session it goes out in: one that waited its turn leaves 'queued' for
-- them.
sentNext :: World -> World -> [(Int, Write)]
sentNext w0 w1 = [(w1.turn, x) | o <- w1.outs, isNothing o.answer, all (\b -> askOf b.effect /= askOf o.effect) w0.outs, Just x <- [writeOf o.effect]]

-- | The write an effect sends, if it is one.
writeOf :: Effect -> Maybe Write
writeOf = \case
  WriteState _ p s -> Just (StateWrite p s)
  SaveOff _ off -> Just (OffWrite off)
  WriteOptions _ p o -> Just (OptionsWrite p o)
  EditOptions _ p n -> Just (EditWrite p n)
  EditsDropped _ -> Nothing
  WriteOptionsIfNone _ p v -> Just (AdoptWrite p v)
  SetPolicy _ policy -> Just (PolicyWrite policy)
  Install _ up -> Just (InstallWrite up)
  Remove _ o pid -> Just (RemoveWrite o pid)
  Load _ -> Nothing
  LoadInstalled _ -> Nothing

-- | The HTTP backend's cache after an answer arrived, before the machine
-- hears it: a read sent to the server stores its answer, unless the cache
-- changed since it was sent; a write empties the cache.
arrived :: Out -> Answer -> World -> World
arrived o a w = case (w.tab, a) of
  (Nothing, _) -> w
  (Just t, Read r)
    | o.fromCache -> w
    | Just sent <- o.sentWith
    , kept r ->
        let t' = storedAnswer PlainRead sent (\c -> c {plugins = Just r}) t
         in w {tab = Just t', cacheSeen = if t' /= t then o.changesSeen else w.cacheSeen}
    | otherwise -> w
  (Just t, ReadInstalled r)
    | o.fromCache -> w
    | Just sent <- o.sentWith
    , kept r ->
        let t' = storedAnswer PlainRead sent (\c -> c {externalPlugins = Just r}) t
         in w {tab = Just t', cacheSeenInstalled = if t' /= t then o.changesSeen else w.cacheSeenInstalled}
    | otherwise -> w
  (Just t, _) -> w {tab = Just (changedBy afterWrite t)}

-- | A change made elsewhere: what the model knows may be old until its
-- next read.
elsewhere :: Text -> World -> World
elsewhere what w = noted what w {changes = w.changes + 1, fresh = False}

noted :: Text -> World -> World
noted what w = w {trace = what : w.trace}

-- | The world after the model took an event, its asks out, and the rules
-- checked. Over the HTTP backend's cache, a read the cache can answer is
-- answered at once, without the server.
afterEvent :: Text -> Event -> World -> World
afterEvent what event w =
  checked
    . noted (what <> if null effects then "" else " -> " <> show effects)
    $ w
      { model
      , outs = outs'
      , confirmed = foldl' (\c up -> deleteFirst (w.turn, up) c) w.confirmed [up | Install _ up <- effects]
      , faults =
          w.faults
            -- One ask out at a time, across reads, writes and saves, and
            -- across sessions.
            <> [what <> ": two asks out at once: " <> show (map (\o -> o.effect) outs') | length outs' > 1]
            <> [what <> ": writes " <> show x <> ", not asked for in this session" | Just x <- map writeOf effects, (w.turn, x) `notElem` w.chosen]
            -- A view opened again finds the state as it is, a write out
            -- with it, and asks nothing once it has read.
            <> [what <> ": asks anew on opening, what is on read already: " <> show effects | Opened <- [event], isJust (knownNow w.model), isJust (installedNow w.model), not (null effects)]
            -- The second request of a read goes as soon as the first
            -- answers, before anything that waits.
            <> [what <> ": the first request of a read answered, and the second not sent: " <> show effects | Loaded t _ <- [event], w.model.flight == Just t, t `madeAfter` w.model.sessionFrom, not (any (\case LoadInstalled _ -> True; _ -> False) effects)]
            -- An upload goes once for each confirmation of this session.
            <> [what <> ": uploads " <> up.id.text <> ", which was not confirmed, or was sent once already" | Install _ up <- effects, (w.turn, up) `notElem` w.confirmed]
            -- A pick is the session's it was made in.
            <> [what <> ": keeps a pick of the session before" | Given _ <- [event], isJust model.picked]
            -- A write of options sent carries the options last chosen.
            <> [ what <> ": writes " <> show o <> " as the options of " <> p.text <> ", where the last chosen are " <> show (Map.lookup p w.lastOptions)
               | WriteOptions _ p o <- effects
               , Map.lookup p w.lastOptions /= Just o
               ]
      }
  where
    (model, effects) = w.stepper event w.model
    outs' = w.outs <> [sent e | e <- effects, isJust (askOf e)]
    sent e =
      let o = Out {effect = e, reader = readerOf w.turn, inSession = w.turn, answer = Nothing, changesSeen = 0, sentWith = Nothing, fromCache = False, owedSeen = case e of LoadInstalled _ -> w.firstOwed; _ -> w.owed}
       in case (e, w.tab) of
            (Load _, Just t) -> case t.cache.plugins of
              Just r -> o {answer = Just (Read r), changesSeen = w.cacheSeen, fromCache = True}
              Nothing -> o {sentWith = Just t}
            (LoadInstalled _, Just t) -> case t.cache.externalPlugins of
              Just r -> o {answer = Just (ReadInstalled r), changesSeen = w.cacheSeenInstalled, fromCache = True}
              Nothing -> o {sentWith = Just t}
            _ -> o

-- | A list without the first of its items equal to this one.
deleteFirst :: (Eq a) => a -> [a] -> [a]
deleteFirst x xs = let (front, back) = break (== x) xs in front <> drop 1 back

-- | The rule that a plugin is given the options last chosen for it while
-- their write is out or waits, checked after the step.
givenChecked :: World -> World
givenChecked w =
  w
    { faults =
        w.faults
          <> [ "gives " <> p.text <> " the options " <> show given <> ", where " <> show o <> " were chosen and their write is not answered"
             | (p, o) <- Map.toList w.givenOptions
             , let given = optionsFor p (held w.model)
             , given /= o
             ]
    }

-- | The rules, checked after every step. Once nothing the model asked is
-- out, waits or is wanted: it has read since every load of the session and
-- every answer of a write or a save; if it has read what the server holds
-- since the last change elsewhere, it holds exactly what the server holds
-- for its reader; and no switch or box shows a change that is not out. A
-- refusal stays only while the last answer about its plugin, or the last
-- save's, is one, and a plugin's row shows the refusal of a write of its
-- state only.
checked :: World -> World
checked w = givenChecked w {faults = w.faults <> settledRule, seen = ["checked settled after a write" | quiet, w.fresh, "a write taken" `elem` w.seen] <> w.seen}
  where
    quiet = null w.outs && null w.model.queued && not w.model.wanted
    serverNow = pluginsIn w.backend {current = Just (UserId ("user-" <> readerOf w.turn))}
    serverInstalled = externalPluginsIn w.backend {current = Just (UserId ("user-" <> readerOf w.turn))}
    settledRule =
      [ "settled, but no read was sent after the last load or answer that owed one"
      | quiet
      , w.paid < w.owed
      ]
        <> [ "settled, but holds " <> show w.model.known <> " where the server has " <> show serverNow
           | quiet
           , w.fresh
           , w.model.known /= Just serverNow
           ]
        <> [ "settled, but holds the plugins installed " <> show w.model.installed <> " where the server has " <> show serverInstalled
           | quiet
           , w.freshInstalled
           , w.model.installed /= Just serverInstalled
           ]
        <> [ "settled, but shows changes not out: " <> show (w.model.writing, w.model.writingOptions, w.model.wantedOff, w.model.wantedPolicy, w.model.changing)
           | quiet
           , not (Map.null w.model.writing) || not (Map.null w.model.writingOptions) || isJust w.model.wantedOff || isJust w.model.wantedPolicy || not (Map.null w.model.changing)
           ]
        <> [ "shows a refusal for " <> p.text <> ", whose last upload or removal succeeded"
           | (key@(_, p), True) <- Map.toList w.lastExternal
           , Map.member key w.model.externalRefused
           ]
        <> [ "shows the refusal of a policy, after a write of it succeeded"
           | w.lastPolicy == Just True
           , isJust w.model.policyProblem
           ]
        <> [ "shows a refusal for " <> p.text <> ", whose last write succeeded"
           | (p, True) <- Map.toList w.lastWrite
           , Map.member p w.model.refused
           ]
        <> [ "shows on the row of " <> p.text <> " a refusal that is no write of its state's: " <> show e
           | (p, e) <- Map.toList w.model.refused
           , Map.lookup p w.lastWrite /= Just False
           ]
        <> [ "shows the refusal of a save, after a save succeeded"
           | w.lastSave == Just True
           , isJust w.model.problem
           ]

-- | The rule that a plugin's surfaces are told exactly the refusal of the
-- last write of its options, until options are chosen again, checked
-- after each step: the step that chooses options clears the world's
-- refusal after the model's step.
toldChecked :: World -> World
toldChecked w =
  w
    { faults =
        w.faults
          <> [ "tells the surfaces of " <> p.text <> " the refusal " <> show told <> ", where the last write of its options answered " <> show expected
             | p <- ordNub (Map.keys w.model.optionsRefused <> Map.keys w.optionsTold)
             , let told = Map.lookup p w.model.optionsRefused
                   expected = Map.lookup p w.optionsTold
             , told /= expected
             ]
    }

runOf :: [Step] -> World
runOf = foldl' play start

-- | A run with a fault put in the machine's step.
runFaulty :: (Event -> Model -> (Model, [Effect])) -> [Step] -> World
runFaulty faulty = foldl' play start {stepper = faulty}

machine :: Spec
machine = do
  describe "the plugins' state, read" $
    it "knows what is on once its read answered, whatever became of the list of external plugins" $ do
      let known = Plugins {offForWiki = mempty, mine = mempty}
          listed = ExternalPlugins {policy = ExternalOff, external = []}
      map (\m -> (settingsReadIn 0 m, readIn 0 m)) [initialRead (Just known) Nothing 0, initialRead Nothing (Just listed) 0, initialRead (Just known) (Just listed) 0]
        `shouldBe` [(True, False), (False, False), (True, True)]
      -- Another session's read is not this one's.
      settingsReadIn 1 (initialRead (Just known) Nothing 0) `shouldBe` False
  describe "the assistant's options, written when the first read of what is on failed" $
    it "are read back after the write, having nowhere to be kept, and then shown as saved" $ do
      let assistantId = PluginId "assistant"
          v = Just (Number 7)
          saved = Plugins {offForWiki = mempty, mine = Map.singleton assistantId PluginChoice {state = PluginDefault, options = v}}
          (m1, read1) = step Refresh (initial 0)
          -- The read fails, both of its requests.
          m2 = case read1 of
            [Load a] -> case step (Loaded a (Left (Unreachable "the network"))) m1 of
              (m', [LoadInstalled b]) -> fst (step (LoadedInstalled b (Left (Unreachable "the network"))) m')
              other -> panic ("not the second request: " <> show (snd other))
            other -> panic ("not a read: " <> show other)
          (m3, written) = step (OptionsChosen assistantId v) m2
      case written of
        [WriteOptions a _ _] -> do
          let (m4, readBack) = step (OptionsWritten a assistantId (Right PluginChoice {state = PluginDefault, options = v})) m3
          case readBack of
            [Load b] -> shownOptions (fst (step (Loaded b (Right saved)) m4)) assistantId `shouldBe` v
            other -> expectationFailure ("no read after the write: " <> show other)
        other -> expectationFailure ("not a write: " <> show other)
  describe "the plugins' state, on generated runs" $ do
    for_ [("", start, []), (", over the HTTP backend's cache", startCached, ["a read from the cache"])] $ \(how, w0, more) ->
      it ("keeps every rule on any run" <> how) $
        QC.property . QC.checkCoverage . withNumTests 20000 $
          forAllShrinkShow genRun shrinkRun show $ \run ->
            let w = foldl' play w0 run
                reached tag = tag `elem` w.seen
                covers =
                  [ (15, "a write taken")
                  , (5, "a save taken")
                  , (3, "a write after a save")
                  , (3, "checked settled after a write")
                  , (10, "a load with an ask out")
                  , (3, "a load with a save out")
                  , (1, "a view opened with an ask out")
                  , (1, "a write refused")
                  , (2, "a write lost")
                  , (10, "off for the wiki, read")
                  , (10, "a switch with an ask out")
                  , (2, "a choice after a read learnt another tab's")
                  , (5, "an options write taken")
                  , (1, "an options write refused")
                  , (1, "an options write lost")
                  , (1, "an options write taken with nothing read")
                  , (1, "options chosen after a refusal of options")
                  , (2, "options chosen with an ask out")
                  , (10, "the plugins installed, read")
                  , (3, "an upload taken")
                  , (1, "an upload refused")
                  , (1, "a removal taken")
                  , (3, "a policy saved")
                  , (1, "a stale confirmation")
                  ]
                    <> [(5, tag) | tag <- more]
             in foldr (\(n, tag) -> QC.cover n (reached tag) (toS tag)) (counterexample (toS (T.unlines (reverse w.trace) <> "\n" <> T.unlines w.faults)) (null w.faults)) covers

    it "sends one ask at a time: a switch flipped while a read is out waits, and the later choice of a plugin takes its place" $ do
      let w = runOf [Reload, Click 0 PluginOff, Click 1 PluginOff, Click 0 PluginOn]
      length w.outs `shouldBe` 1
      w.model.queued `shouldBe` [(0, StateWrite errors PluginOff), (0, StateWrite assistant PluginOn)]

    it "shows the state chosen while its write is out, and the server's once it answered and was read again" $ do
      let w = runOf [Click 0 PluginOff]
      shownState w.model assistant `shouldBe` PluginOff
      let w1 = foldl' play w [Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0]
      w1.model.writing `shouldBe` mempty
      stateOf (sure (maybeToRight () (knownNow w1.model))) assistant `shouldBe` PluginOff
      w1.outs `shouldSatisfy` null

    it "writes a plugin's options one ask at a time, the later options taking the place of those that wait" $ do
      let w = runOf [Reload, SetOptions 0 (Just (Number 1)), SetOptions 1 (Just (Number 1)), SetOptions 0 (Just (Number 2))]
      length w.outs `shouldBe` 1
      w.model.queued `shouldBe` [(0, OptionsWrite errors (Just (Number 1))), (0, OptionsWrite assistant (Just (Number 2)))]
      optionsFor assistant (held w.model) `shouldBe` Just (Number 2)
      let w1 = foldl' play w (concat (replicate 6 [Handle, Deliver 0]))
      w1.outs `shouldSatisfy` null
      (\k -> k.mine) <$> knownNow w1.model
        `shouldBe` Just (Map.fromList [(assistant, PluginChoice {state = PluginDefault, options = Just (Number 2)}), (errors, PluginChoice {state = PluginDefault, options = Just (Number 1)})])
      w1.faults `shouldBe` []

    it "gives a plugin the options chosen while their write is out, and the server's once it answered" $ do
      let w = runOf [SetOptions 0 (Just (Number 1))]
      optionsFor assistant (held w.model) `shouldBe` Just (Number 1)
      (\k -> k.mine) <$> knownNow w.model `shouldBe` Just mempty
      let w1 = foldl' play w [Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0]
      w1.model.writingOptions `shouldBe` mempty
      optionsFor assistant (held w1.model) `shouldBe` Just (Number 1)
      -- Refused: the plugin is given the server's options again, and its
      -- surfaces are told why; its row is not, which shows its state's.
      let w2 = foldl' play w1 [SetOptions 0 (Just Null), Handle, Deliver 0]
      Map.lookup assistant w2.model.optionsRefused `shouldBe` Just (Invalid optionsNull)
      Map.lookup assistant w2.model.refused `shouldBe` Nothing
      optionsFor assistant (held w2.model) `shouldBe` Just (Number 1)
      -- Cleared: nothing is kept for the plugin.
      let w3 = foldl' play w2 [Handle, Deliver 0, SetOptions 0 Nothing, Handle, Deliver 0, Handle, Deliver 0]
      optionsFor assistant (held w3.model) `shouldBe` Nothing
      (\k -> k.mine) <$> knownNow w3.model `shouldBe` Just mempty
      w3.faults `shouldBe` []

    it "drops a write chosen before another reader signed in, and reads for the new one after the write out answered" $ do
      let w = runOf [Click 0 PluginOff, Click 1 PluginOff, SwitchUser]
      -- The new session's read waits for the write out.
      map (\o -> o.effect) w.outs `shouldSatisfy` \case
        [WriteState _ p PluginOff] -> p == assistant
        _ -> False
      let w1 = foldl' play w [Handle, Deliver 0, Handle, Deliver 0]
      -- The administrator's first write was out and done; the second waited,
      -- and went with the administrator's session.
      Map.lookup (UserId "user-admin") w1.backend.pluginChoices `shouldBe` Just (Map.fromList [(assistant, choice PluginOff)])
      Map.lookup (UserId "user-editor") w1.backend.pluginChoices `shouldBe` Nothing
      knownNow w1.model `shouldBe` Just Plugins {offForWiki = mempty, mine = mempty}
      w1.faults `shouldBe` []

    it "drops options left waiting when the reader changes, in the step that gives the new session" $ do
      let w = runOf [Reload, SetOptions 0 (Just (Number 1)), SwitchUser]
      w.model.queued `shouldBe` []
      w.model.writingOptions `shouldBe` mempty
      optionsFor assistant (held w.model) `shouldBe` Nothing
      let w1 = foldl' play w [Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0]
      w1.outs `shouldSatisfy` null
      Map.lookup (UserId "user-admin") w1.backend.pluginChoices `shouldBe` Nothing
      w1.faults `shouldBe` []

    it "keeps the plugins off for the wiki across a sign-in, until the new reader's read answers" $ do
      let w = runOf [Tick 1 True, Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0, SwitchUser]
      w.model.known `shouldBe` Nothing
      (held w.model).offForWiki `shouldBe` Set.fromList [errors]
      (held w.model).mine `shouldBe` mempty
      let w1 = foldl' play w [Lose, Handle, Deliver 0]
      w1.model.known `shouldBe` Just (Left (Unreachable "lost"))
      (held w1.model).offForWiki `shouldBe` Set.fromList [errors]

    -- Codex's fourth round on #374. The administrator saves "off for
    -- everyone", and the shell loads the session, or a view opens, before
    -- the save answers: the read waits for the save's answer, and sees the
    -- save, from the server and not from the cache the save empties.
    for_ [("", start), (", over the HTTP backend's cache", startCached)] $ \(how, w0) ->
      it ("reads what a save out changed, not beside it" <> how) $ do
        let w = foldl' play w0 [Tick 0 True, OpenView, Reload]
        length w.outs `shouldBe` 1
        let w1 = foldl' play w [Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0]
        w1.outs `shouldSatisfy` null
        (\k -> k.offForWiki) <$> knownNow w1.model `shouldBe` Just (Set.fromList [assistant])
        (held w1.model).offForWiki `shouldBe` Set.fromList [assistant]
        w1.faults `shouldBe` []

    -- The other: a load of the session learns a choice made in another tab,
    -- and the section's next choice keeps it, there being one value.
    it "keeps a choice another tab made, which a load learnt, when the section chooses next" $ do
      let w = runOf [OtherTab 0 PluginOff, Reload, Handle, Deliver 0]
      (\k -> k.mine) <$> knownNow w.model `shouldBe` Just (Map.fromList [(assistant, choice PluginOff)])
      let w1 = foldl' play w [Click 1 PluginOff, Handle, Deliver 0, Handle, Deliver 0]
      (\k -> k.mine) <$> knownNow w1.model `shouldBe` Just (Map.fromList [(assistant, choice PluginOff), (errors, choice PluginOff)])
      let w2 = foldl' play w1 [Handle, Deliver 0]
      (\k -> k.mine) <$> knownNow w2.model `shouldBe` Just (Map.fromList [(assistant, choice PluginOff), (errors, choice PluginOff)])
      w2.faults `shouldBe` []

    -- Each rule, with a fault put in the step, and a run that shows it: so
    -- that a rule that says something stays as it was is known able to fail.
    describe "is shown able to fail, rule by rule" $ do
      let fails faulty run rule = do
            let w = runFaulty faulty run
            w.faults `shouldSatisfy` any (T.isInfixOf rule)
            -- And the same run with the real step keeps every rule.
            (runOf run).faults `shouldBe` []
      it "one ask at a time: a load that reads beside the save out" $
        fails (\e m -> case e of Refresh -> step e m {flight = Nothing}; _ -> step e m) [Tick 0 True, Reload] "two asks out at once"
      it "a write chosen in this session: a write queued before the sign-in, sent after it" $
        fails (\e m -> case e of Given n -> first (\m' -> m' {queued = [(n, x) | (_, x) <- m.queued]}) (step e m); _ -> step e m) [Click 0 PluginOff, Click 1 PluginOff, SwitchUser, Handle, Deliver 0] "not asked for in this session"
      it "nothing from an earlier session: a lost write's refusal shown to the next reader" $
        fails
          ( \e m -> case e of
              Written t p (Left err) | not (t `madeAfter` m.sessionFrom) -> first (\m' -> m' {refused = Map.insert p err m'.refused}) (step e m)
              _ -> step e m
          )
          [Click 0 PluginOff, Lose, SwitchUser, Handle, Deliver 0]
          "of an earlier session, changed what is shown"
      it "nothing from an earlier session: its answer drops options chosen in this one, which wait" $
        fails
          ( \e m -> case e of
              Saved t _ | not (t `madeAfter` m.sessionFrom) -> first (\m' -> m' {queued = []}) (step e m)
              _ -> step e m
          )
          [Tick 1 True, SwitchUser, SetOptions 1 (Just (Number 3)), SetOptions 0 (Just (Number 1)), Handle, Deliver 0]
          "of an earlier session, changed what is shown"
      it "a read after a write: a write's answer taken with no read after it" $
        fails
          ( \e m -> case (e, step e m) of
              (Written {}, (m', [Load _])) -> (m' {flight = Nothing}, [])
              (_, r) -> r
          )
          [Click 0 PluginOff, Handle, Deliver 0]
          "no read was sent after"
      it "a read after a load: a load of the session that reads nothing" $
        fails (\e m -> case e of Refresh -> (m, []); _ -> step e m) [Reload] "no read was sent after"
      it "the server's value once settled: a read's answer not taken" $
        fails (\e m -> case e of Loaded {} -> first (\m' -> m' {known = m.known}) (step e m); _ -> step e m) [OtherTab 0 PluginOff, Reload, Handle, Deliver 0, Handle, Deliver 0] "where the server has"
      it "a refusal cleared by a later success: a write's success that keeps it" $
        fails
          (\e m -> case e of Written {} -> first (\m' -> m' {refused = Map.union m'.refused m.refused}) (step e m); _ -> step e m)
          [Click 0 PluginOff, Click 0 PluginOn, Lose, Handle, Deliver 0, Handle, Deliver 0]
          "whose last write succeeded"
      it "no read anew on opening: a view that reads what is read already" $
        fails (\e m -> case e of Opened -> step Refresh m; _ -> step e m) [OpenView] "asks anew on opening"
      it "the options chosen given while out: a choice of options not kept while its write is out" $
        fails
          (\e m -> case e of OptionsChosen {} -> first (\m' -> m' {writingOptions = m.writingOptions}) (step e m); _ -> step e m)
          [SetOptions 0 (Just (Number 1))]
          "their write is not answered"
      it "the last options written: later options queued beside those that wait, not in their place" $
        fails
          ( \e m -> case e of
              OptionsChosen p o | isJust m.flight -> (m {queued = m.queued <> [(m.session, OptionsWrite p o)], writingOptions = Map.insert p o m.writingOptions}, [])
              _ -> step e m
          )
          [Reload, SetOptions 0 (Just (Number 1)), SetOptions 0 (Just (Number 2)), Handle, Deliver 0, Handle, Deliver 0]
          "where the last chosen are"
      it "no options shown that are not out: a write of options answered and still shown as out" $
        fails
          (\e m -> case e of OptionsWritten {} -> first (\m' -> m' {writingOptions = m.writingOptions}) (step e m); _ -> step e m)
          [SetOptions 0 (Just (Number 1)), Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0]
          "shows changes not out"
      it "an options refusal told: a refused write of options not kept for the plugin's surfaces" $
        fails
          (\e m -> case e of OptionsWritten {} -> first (\m' -> m' {optionsRefused = m.optionsRefused}) (step e m); _ -> step e m)
          [SetOptions 0 (Just Null), Handle, Deliver 0]
          "tells the surfaces of"
      it "an options refusal cleared by a later choice: options chosen that keep it" $
        fails
          (\e m -> case e of OptionsChosen {} -> first (\m' -> m' {optionsRefused = m.optionsRefused}) (step e m); _ -> step e m)
          [SetOptions 0 (Just Null), Handle, Deliver 0, SetOptions 0 (Just (Number 1))]
          "tells the surfaces of"
      -- Options chosen while a write of others is out: the refusal of those
      -- arrives after the choice, and the choice's success clears it.
      it "an options refusal cleared by a later success: a success of options that keeps it" $
        fails
          (\e m -> case e of OptionsWritten _ _ (Right _) -> first (\m' -> m' {optionsRefused = m.optionsRefused}) (step e m); _ -> step e m)
          [SetOptions 0 (Just Null), SetOptions 0 (Just (Number 1)), Handle, Deliver 0, Handle, Deliver 0]
          "tells the surfaces of"
      it "a refused switch not told to the surfaces: a write of a state's refusal told as one of options" $
        fails
          (\e m -> case e of Written _ p (Left err) -> first (\m' -> m' {optionsRefused = Map.insert p err m'.optionsRefused}) (step e m); _ -> step e m)
          [Click 0 PluginOff, Lose, Handle, Deliver 0]
          "tells the surfaces of"
      it "an options refusal not on the row: a write of options' refusal shown on the plugin's row" $
        fails
          (\e m -> case e of OptionsWritten _ p (Left err) -> first (\m' -> m' {refused = Map.insert p err m'.refused}) (step e m); _ -> step e m)
          [SetOptions 0 (Just Null), Handle, Deliver 0]
          "a refusal that is no write of its state's"
      it "a read after a write of options with nothing read: the success taken with no read after it" $
        fails
          ( \e m -> case (e, step e m) of
              (OptionsWritten {}, (m', [Load _])) -> (m' {flight = Nothing}, [])
              (_, r) -> r
          )
          -- Another reader signs in, and the read of what is on is lost:
          -- nothing is read when the write of options comes back.
          [SwitchUser, Lose, Handle, Deliver 0, Handle, Deliver 0, SetOptions 0 (Just (Number 1)), Handle, Deliver 0]
          "no read was sent after"
      it "a read after a refused write of options: the refusal taken with no read after it" $
        fails
          ( \e m -> case (e, step e m) of
              (OptionsWritten {}, (m', [Load _])) -> (m' {flight = Nothing}, [])
              (_, r) -> r
          )
          [SetOptions 0 (Just Null), Handle, Deliver 0]
          "no read was sent after"
      it "a read in two requests: the second never sent" $
        fails
          ( \e m -> case (e, step e m) of
              (Loaded {}, (m', [LoadInstalled _])) -> (m' {flight = Nothing}, [])
              (_, r) -> r
          )
          [Reload, Handle, Deliver 0]
          "the second not sent"
      it "the server's plugins installed once settled: the second request's answer not taken" $
        fails (\e m -> case e of LoadedInstalled {} -> first (\m' -> m' {installed = m.installed}) (step e m); _ -> step e m) [SwitchUser, Handle, Deliver 0, Handle, Deliver 0] "where the server has"

-- | Runs of uploads and removals, step by step.
externalRuns :: Spec
externalRuns = describe "external plugins, on the plugins' state" $ do
  let settle w = foldl' play w (concat (replicate 4 [Handle, Deliver 0]))
  it "uploads the pick confirmed, gives it to the editor in the step its answer comes, and reads after" $ do
    let w = runOf [Pick TheWiki (Just (2, 0))]
    (\p -> (p.owner, isRight p.files)) <$> w.model.picked `shouldBe` Just (TheWiki, True)
    let w1 = play w Confirm
    w1.model.picked `shouldBe` Nothing
    map (\o -> isJust (case o.effect of Install {} -> Just (); _ -> Nothing)) w1.outs `shouldBe` [True]
    Map.toList w1.model.changing `shouldBe` [((TheWiki, PluginId "new"), Installing)]
    let w2 = foldl' play w1 [Handle, Deliver 0]
    map (\x -> x.manifest.id.text) (heldInstalled w2.model).external `shouldBe` ["new", "spell"]
    w2.model.changing `shouldBe` mempty
    map (\o -> case o.effect of Load _ -> True; _ -> False) w2.outs `shouldBe` [True]
    (settle w2).faults `shouldBe` []

  it "replaces with the hash its row showed, and shows the server's refusal when the plugin was replaced since, without sending it again" $ do
    let w = runOf [PickReplace 0 1, OtherReplace 0, Confirm, Handle, Deliver 0]
    fmap (T.isInfixOf "was replaced since") (case Map.lookup (TheWiki, PluginId "spell") w.model.externalRefused of Just (Conflict why) -> Just why; _ -> Nothing) `shouldBe` Just True
    let w1 = settle w
    [o | o <- w1.outs, case o.effect of { Install {} -> True; _ -> False }] `shouldSatisfy` null
    w1.faults `shouldBe` []

  it "uploads nothing for a confirmation of another pick, and drops a pick when another reader signs in" $ do
    let w = runOf [Pick Mine (Just (2, 0)), Pick Mine (Just (2, 1)), ConfirmStale]
    w.outs `shouldSatisfy` null
    isJust w.model.picked `shouldBe` True
    let w1 = play w SwitchUser
    w1.model.picked `shouldBe` Nothing

  it "refuses files that are no plugin, an id its owner has, and a replacement under another id, in the rule's words" $ do
    let refusal w = (\p -> leftToMaybe p.files) =<< w.model.picked
    refusal (runOf [Pick TheWiki Nothing]) `shouldBe` Just "A plugin's manifest has the field manifest."
    refusal (runOf [Pick TheWiki (Just (0, 1))]) `shouldBe` Just "A plugin with the id spell is installed already: replace it from its row."
    refusal (afterEvent "picks" (FilesPicked 0 TheWiki (Just (PluginId "spell", "b-spell")) (filesOf "new" 0)) start) `shouldBe` Just "The manifest's id is new: a plugin replaced keeps its id, spell."

  it "drops files read for a session before the one the model is in" $ do
    let w = runOf [SwitchUser]
        stale = afterEvent "files read for the session before come in" (FilesPicked 0 Mine Nothing (filesOf "new" 0)) w
    stale.model.picked `shouldBe` Nothing
    -- Shown able to fail: the same files in the session the model is in.
    let fresh = afterEvent "files read in this session come in" (FilesPicked 1 Mine Nothing (filesOf "new" 0)) w
    isJust fresh.model.picked `shouldBe` True

  it "removes only a plugin a row shows, with the hash it shows" $ do
    (runOf [RemoveStale 0]).outs `shouldSatisfy` null
    let w = runOf [RemoveRow 0]
    map (\o -> o.effect) w.outs `shouldSatisfy` \case
      [Remove _ TheWiki p] -> p == PluginId "spell"
      _ -> False
    let w1 = foldl' play w [Handle, Deliver 0]
    map (\x -> x.manifest.id.text) (heldInstalled w1.model).external `shouldBe` []
    (settle w1).faults `shouldBe` []

  it "sets the policy, shows the one chosen while out, and gives the editor the server's list in the step its answer comes" $ do
    let w = runOf [Policy ExternalOff]
    shownPolicy w.model `shouldBe` Just ExternalOff
    (heldInstalled w.model).policy `shouldBe` ExternalUsers
    let w1 = foldl' play w [Handle, Deliver 0]
    (heldInstalled w1.model).policy `shouldBe` ExternalOff
    (settle w1).faults `shouldBe` []

  describe "is shown able to fail, rule by rule" $ do
    let fails faulty run rule = do
          let w = runFaulty faulty run
          w.faults `shouldSatisfy` any (T.isInfixOf rule)
          (runOf run).faults `shouldBe` []
    it "an upload for each confirmation: a confirmation of another pick taken" $
      fails
        ( \e m -> case (e, m.picked) of
            (Confirmed c, Just p) -> step (Confirmed Confirmation {pick = p.number, owner = c.owner, id = c.id, hash = c.hash, hosts = either (const c.hosts) (\f -> f.manifest.hosts) p.files, replaces = c.replaces}) m
            _ -> step e m
        )
        [Pick Mine (Just (2, 0)), Pick Mine (Just (2, 1)), ConfirmStale]
        "was not confirmed"
    it "an upload for each confirmation: one sent twice" $
      fails
        ( \e m -> case e of
            Confirmed _ ->
              let (m', fx) = step e m
               in case [u | Install _ u <- fx] of
                    [u] -> (m' {queued = m'.queued <> [(m'.session, InstallWrite u)]}, fx)
                    _ -> (m', fx)
            _ -> step e m
        )
        [Pick TheWiki (Just (2, 0)), Confirm, Handle, Deliver 0]
        "sent once already"
    it "a pick of its session: one kept when another reader signs in" $
      fails
        (\e m -> case e of Given _ -> first (\m' -> m' {picked = m.picked}) (step e m); _ -> step e m)
        [Pick Mine (Just (2, 0)), SwitchUser]
        "keeps a pick of the session before"
    it "a removal only of what a row shows: a hash no row shows taken" $
      fails
        (\e m -> case e of RemoveChosen o p _ -> step (RemoveChosen o p (maybe "" (\x -> x.bundle) (find (\x -> x.manifest.id == p) (rows m)))) m; _ -> step e m)
        [RemoveStale 0]
        "not asked for in this session"
    it "an upload's answer given to the editor: an answer not put in" $
      fails
        (\e m -> case e of Uploaded {} -> first (\m' -> m' {installed = m.installed}) (step e m); _ -> step e m)
        [Pick TheWiki (Just (2, 0)), Confirm, Handle, Deliver 0]
        "is not in what the editor is given"
    it "a removal's answer given to the editor: an answer not put in" $
      fails
        (\e m -> case e of Removed {} -> first (\m' -> m' {installed = m.installed}) (step e m); _ -> step e m)
        [RemoveRow 0, Handle, Deliver 0]
        "is still in what the editor is given"
    it "nothing shown that is not out: an upload answered and still shown as out" $
      fails
        (\e m -> case e of Uploaded {} -> first (\m' -> m' {changing = m.changing}) (step e m); _ -> step e m)
        [Pick TheWiki (Just (2, 0)), Confirm, Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0]
        "shows changes not out"
    it "a refusal cleared by a later success: a removal's success that keeps an upload's refusal" $
      fails
        (\e m -> first (\m' -> m' {externalRefused = Map.union m'.externalRefused m.externalRefused}) (step e m))
        [PickReplace 0 1, OtherReplace 0, Confirm, Handle, Deliver 0, Handle, Deliver 0, Handle, Deliver 0, RemoveRow 0, Handle, Deliver 0]
        "whose last upload or removal succeeded"

-- | The one effect of a step that has one.
onlyEffect :: [a] -> a
onlyEffect = \case
  [x] -> x
  _ -> panic "not one effect"

-- | The administration's switch, step by step: its events are the
-- plugins' state's.
wikiSwitch :: Spec
wikiSwitch = describe "the administration's switch, on the plugins' state" $ do
  let ticket e = fromMaybe (panic "no ask") (askOf e)
      read0 = initialWith (Just Plugins {offForWiki = mempty, mine = mempty}) 0
  it "saves the set ticked, shows it while out, and reads after the save" $ do
    let (m1, save) = second onlyEffect (step (Ticked errors True) read0)
    save `shouldSatisfy` \case
      SaveOff _ s -> s == Set.fromList [errors]
      _ -> False
    shownOff m1 `shouldBe` Just (Set.fromList [errors])
    let (m2, load) = second onlyEffect (step (Saved (ticket save) (Right WikiPlugins {off = Set.fromList [errors]})) m1)
    load `shouldSatisfy` \case
      Load _ -> True
      _ -> False
    (\k -> k.offForWiki) <$> knownNow m2 `shouldBe` Just (Set.fromList [errors])
    m2.wantedOff `shouldBe` Nothing

  it "saves once at a time, the last set wanted, and keeps ids it does not list" $ do
    let start' = initialWith (Just Plugins {offForWiki = Set.fromList [PluginId "elsewhere"], mine = mempty}) 0
        (m1, save) = second onlyEffect (step (Ticked errors True) start')
        (m2, more) = step (Ticked assistant True) m1
        (m3, more') = step (Ticked errors False) m2
    more <> more' `shouldBe` []
    m3.queued `shouldBe` [(0, OffWrite (Set.fromList [PluginId "elsewhere", assistant]))]
    let (_, next) = step (Saved (ticket save) (Left (Unreachable "lost"))) m3
    next `shouldSatisfy` \case
      [SaveOff _ s] -> s == Set.fromList [PluginId "elsewhere", assistant]
      _ -> False

  it "clears a refusal once a later save succeeds" $ do
    let (m1, save) = second onlyEffect (step (Ticked errors True) read0)
        (m2, _) = step (Ticked assistant True) m1
        (m3, again) = second onlyEffect (step (Saved (ticket save) (Left (Invalid "no"))) m2)
    m3.problem `shouldBe` Just (Invalid "no")
    let (m4, _) = step (Saved (ticket again) (Right WikiPlugins {off = Set.fromList [errors, assistant]})) m3
    m4.problem `shouldBe` Nothing

  it "drops a save queued by the session before, and sends nothing for it" $ do
    let (m1, save) = second onlyEffect (step (Ticked errors True) read0)
        (m2, _) = step (Ticked assistant True) m1
        (m3, given) = step (Given 1) m2
    given `shouldBe` []
    m3.queued `shouldBe` []
    let (m4, fx) = step (Saved (ticket save) (Right WikiPlugins {off = Set.fromList [errors]})) m3
    fx `shouldBe` []
    m4.known `shouldBe` Nothing
