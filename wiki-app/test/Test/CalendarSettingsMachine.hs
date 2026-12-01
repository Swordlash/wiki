-- | The calendar's options as a machine
-- ("Wiki.App.Plugin.Calendar.Settings.Machine"), over generated orders of
-- presses, answers, answers lost, edits written or refused, calendars made
-- elsewhere, another reader and the page settling, against a model of the
-- server: the calendars at the top of the reader's personal space and the
-- subscriptions it keeps. The rules hold after every step; once every ask
-- and edit is answered, no press made more than one calendar.
module Test.CalendarSettingsMachine (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
import Wiki.App.Plugin.Calendar.Options (maxSubscriptions)
import Wiki.App.Plugin.Calendar.Settings.Machine
import Wiki.Core.Id (PageId (..), SpaceId (..))

-- | One thing that happens.
data Move
  = -- | The reader presses "Add calendar".
    Click
  | -- | The ask at this place among those out is answered, or fails.
    Answer Int Bool
  | -- | The ask at this place is handled, and its answer lost: a make makes
    -- its calendar all the same.
    Lose Int
  | -- | The oldest edit told is written, or refused.
    Write Bool
  | -- | Another device makes a calendar in the personal space, anywhere in
    -- it (the host's list gives every one but templates).
    Elsewhere
  | -- | Another reader signs in.
    NewReader
  | -- | The page settles.
    Settle
  | -- | Another tab subscribes the reader to the most calendars there can
    -- be.
    Fill
  deriving stock (Eq, Show)

genMove :: Gen Move
genMove =
  frequency
    [ (4, pure Click)
    , (8, Answer <$> chooseInt (0, 2) <*> frequency [(5, pure True), (1, pure False)])
    , (1, Lose <$> chooseInt (0, 2))
    , (4, Write <$> frequency [(5, pure True), (1, pure False)])
    , (1, pure Elsewhere)
    , (1, pure NewReader)
    , (2, pure Settle)
    , (1, pure Fill)
    ]

-- | A run: the machine, the server (the personal space's calendars and the
-- stored subscriptions, of the reader now), the asks out, the edits told
-- and not written, and what was seen.
data World = World
  { model :: Model ()
  , stepper :: Event () -> Model () -> (Model (), [Effect])
  , spaceCalendars :: [(PageId, SpaceId)]
  , stored :: [(PageId, SpaceId)]
  , reader :: Int
  , pageSettled :: Bool
  , asks :: [Effect]
  , edits :: [Effect]
  , faults :: [Text]
  , calendars :: Int
  -- ^ How many calendars were made, the next one's number.
  , madeIn :: Map Int Int
  -- ^ The calendars made, by the number of the press that asked.
  , lostMade :: Maybe PageId
  -- ^ A calendar made whose answer was lost, while it is not subscribed.
  , seen :: Set Text
  }

space :: SpaceId
space = SpaceId "personal"

start :: World
start =
  World
    { model = initial Input {reader = 0, user = True, subscribed = [], personal = True, settled = False, writing = False, settingsRead = True}
    , stepper = step
    , spaceCalendars = []
    , stored = []
    , reader = 0
    , pageSettled = False
    , asks = []
    , edits = []
    , faults = []
    , calendars = 0
    , madeIn = mempty
    , lostMade = Nothing
    , seen = mempty
    }

-- | The surface's input from the world: the shell writing an edit while
-- one is told.
inputOf :: World -> Input
inputOf w = Input {reader = w.reader, user = True, subscribed = w.stored, personal = True, settled = w.pageSettled, writing = not (null w.edits), settingsRead = True}

-- | The machine stepped, its effects kept, and the rules checked.
stepWith :: Event () -> World -> World
stepWith e w =
  let previous = w.model
      (m, effects) = w.stepper e previous
      asks' = w.asks <> [x | x <- effects, isAsk x]
      told = [x | x <- effects, not (isAsk x)]
      pressNow = maybe previous.presses (\p -> p.number) previous.press
      makes = length [() | Make _ <- effects]
      w1 =
        w
          { model = m
          , asks = asks'
          , edits = w.edits <> told
          , madeIn = if makes > 0 then Map.insertWith (+) pressNow makes w.madeIn else w.madeIn
          , seen = w.seen <> Set.fromList (["an unsubscribed calendar found" | Found _ (Right tops) <- [e], any (`notElem` previous.input.subscribed) tops, any isSubscribe effects])
          }
      w2 = w1 {faults = w.faults <> rules e previous m effects w1}
   in -- The shell marks the edit as being written at its next render.
      if null told then w2 else stepWith (Inputs (inputOf w2)) w2
  where
    isAsk = \case
      List {} -> True
      FindPersonal _ -> True
      Make _ -> True
      _ -> False
    isSubscribe = \case
      Subscribe _ -> True
      _ -> False

-- | The rules after a step.
rules :: Event () -> Model () -> Model () -> [Effect] -> World -> [Text]
rules e previous m effects w =
  ["two lists of the subscribed calendars out" | length [() | List {} <- w.asks] > 1]
    <> ["two asks of the personal space out" | length [() | x <- w.asks, personalAsk x] > 1]
    <> ["a press taken while one is under way" | Pressed <- [e], busy previous, not (null effects)]
    <> ["the rows listed before the page settled" | List {} <- effects, not m.input.settled]
    <> [ "a make not after a list of this press that showed every calendar subscribed"
       | Make _ <- effects
       , not $ case (e, previous.press) of
           (Found t (Right tops), Just p) -> p.stage == Finding t && all (`elem` previous.input.subscribed) tops
           _ -> False
       ]
    <> ["two makes in one press" | any (> 1) (Map.elems w.madeIn)]
    <> ["a make with the subscriptions at their most" | Make _ <- effects, length previous.input.subscribed >= maxSubscriptions]
    <> [ "a second calendar made after a make whose answer was lost"
       | Make _ <- effects
       , Just lost <- [w.lostMade]
       , lost `notElem` map fst previous.input.subscribed
       ]
    <> [ "a press kept after another reader signed in"
       | Inputs i <- [e]
       , i.reader /= previous.input.reader
       , isJust m.press
       ]
    <> [ "an answer of a reader before acted on"
       | Found t _ <- [e]
       , Just (t', False) <- [previous.asking]
       , t == t'
       , not (null effects)
       ]
    <> [ "an answer of a reader before acted on"
       | Made t _ <- [e]
       , Just (t', False) <- [previous.asking]
       , t == t'
       , not (null effects)
       ]
  where
    personalAsk = \case
      FindPersonal _ -> True
      Make _ -> True
      _ -> False

-- | One move of a run.
play :: World -> Move -> World
play w = \case
  Click -> stepWith Pressed w
  Answer i ok -> answering i (if ok then Fine else Fails) w
  Lose i -> answering i Lost w
  Write ok -> case w.edits of
    [] -> w
    x : rest ->
      let stored' = case x of
            Subscribe c | ok, fst c `notElem` map fst w.stored -> w.stored <> [c]
            Unsubscribe p | ok -> filter ((/= p) . fst) w.stored
            _ -> w.stored
          w1 = w {edits = rest, stored = stored', lostMade = mfilter (`notElem` map fst stored') w.lostMade}
       in stepWith (Inputs (inputOf w1)) w1
  Elsewhere ->
    let (c, w1) = newCalendar w
     in w1 {spaceCalendars = w1.spaceCalendars <> [c]}
  NewReader ->
    let w1 = w {reader = w.reader + 1, spaceCalendars = [], stored = [], edits = [], lostMade = Nothing}
     in stepWith (Inputs (inputOf w1)) w1
  Settle -> let w1 = w {pageSettled = True} in stepWith (Inputs (inputOf w1)) w1
  Fill ->
    let w1 = w {stored = [(PageId ("other-" <> show i), space) | i <- [1 .. maxSubscriptions]], seen = Set.insert "subscriptions full" w.seen}
     in stepWith (Inputs (inputOf w1)) w1

-- | How an ask is answered.
data Answering = Fine | Fails | Lost

answering :: Int -> Answering -> World -> World
answering i how w = case drop i w.asks of
  [] -> w
  x : _ ->
    let w1 = w {asks = take i w.asks <> drop (i + 1) w.asks}
     in case x of
          List t wanted -> stepWith (Listed t (Map.fromList [(p, ()) | (p, _) <- wanted])) w1
          FindPersonal t -> case how of
            Fine -> stepWith (Found t (Right w1.spaceCalendars)) w1
            _ -> stepWith (Found t (Left "down")) w1
          Make t -> case how of
            Fails -> stepWith (Made t (Left "down")) w1
            Fine -> let (c, w2) = newCalendar w1 in stepWith (Made t (Right c)) w2 {spaceCalendars = w2.spaceCalendars <> [c]}
            Lost -> let (c, w2) = newCalendar w1 in stepWith (Made t (Left "lost")) w2 {spaceCalendars = w2.spaceCalendars <> [c], lostMade = Just (fst c), seen = Set.insert "a make's answer lost" w2.seen}
          _ -> w1

newCalendar :: World -> ((PageId, SpaceId), World)
newCalendar w = ((PageId ("cal-" <> show w.calendars), space), w {calendars = w.calendars + 1})

-- | Every ask answered and every edit written, until nothing is out.
drain :: World -> World
drain w0 = go (50 :: Int) w0
  where
    go 0 w = w {faults = w.faults <> ["never quiet"]}
    go n w
      | not (null w.asks) = go (n - 1) (play w (Answer 0 True))
      | not (null w.edits) = go (n - 1) (play w (Write True))
      | otherwise = w

runOf :: [Move] -> World
runOf = foldl' play start

spec :: Spec
spec = describe "Wiki.App.Plugin.Calendar.Settings.Machine" $ do
  modifyMaxSuccess (const 2000) . prop "keeps its rules over any order of presses, answers, lost answers, edits and readers, and makes one calendar a press at most" $
    forAll (scale (* 2) (listOf genMove)) $ \moves ->
      let w = drain (runOf moves)
       in checkCoverage
            . cover 5 ("a make's answer lost" `Set.member` w.seen) "a make's answer lost"
            . cover 20 (NewReader `elem` moves) "another reader"
            . cover 10 ("an unsubscribed calendar found" `Set.member` w.seen) "an unsubscribed calendar found and subscribed to"
            . cover 20 (not (Map.null w.madeIn)) "a calendar made"
            . cover 5 ("subscriptions full" `Set.member` w.seen && Click `elem` moves) "a press with the subscriptions full"
            $ counterexample (toS (T.unlines w.faults))
            $ (w.faults === [])
              .&&. counterexample "a press made more than one calendar" (all (<= 1) (Map.elems w.madeIn))

  it "subscribes to a calendar the personal space has and the reader is not subscribed to, and makes none" $ do
    let w = foldl' play start [Settle, Elsewhere, Click, Answer 0 True]
    [c | Subscribe c <- w.edits] `shouldBe` [(PageId "cal-0", space)]
    w.madeIn `shouldBe` mempty

  it "makes a calendar when the personal space has none unsubscribed, and subscribes to it" $ do
    let w = foldl' play start [Settle, Click, Answer 0 True, Answer 0 True]
    [c | Subscribe c <- w.edits] `shouldBe` [(PageId "cal-0", space)]
    Map.elems w.madeIn `shouldBe` [1]

  it "makes no second calendar on a press after a make whose answer was lost" $ do
    let w = foldl' play start [Settle, Click, Answer 0 True, Lose 0, Click, Answer 0 True]
    [c | Subscribe c <- w.edits] `shouldBe` [(PageId "cal-0", space)]
    Map.elems w.madeIn `shouldBe` [1]
    w.faults `shouldBe` []

  it "drops the press under way, and its answer, when another reader signs in" $ do
    let w = foldl' play start [Settle, Click, NewReader, Answer 0 True]
    w.model.press `shouldBe` Nothing
    w.edits `shouldBe` []
    w.faults `shouldBe` []

  describe "is shown able to fail, rule by rule" $ do
    let fails faulty moves rule = do
          let w = foldl' play start {stepper = faulty} moves
          w.faults `shouldSatisfy` any (T.isInfixOf rule)
          (runOf moves).faults `shouldBe` []
    it "a press while one is under way: a second press taken" $
      fails
        (\e m -> case e of Pressed -> step e m {press = Nothing, asking = Nothing}; _ -> step e m)
        [Settle, Click, Click]
        "a press taken while one is under way"
    it "a make only after a list that showed every calendar subscribed: a make after a calendar found unsubscribed" $
      fails
        (\e m -> case e of Found t (Right _) -> step (Found t (Right [])) m; _ -> step e m)
        [Settle, Elsewhere, Click, Answer 0 True]
        "a make not after a list of this press"
