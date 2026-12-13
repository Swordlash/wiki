-- | The preview's lookup of people as a machine
-- ("Wiki.App.View.Preview.Machine"), run on generated runs: drafts that
-- mention other logins, under another page, another state of the space's
-- record, another reader or another session, anywhere; and the answers to
-- the checks and the sends, when they come, failed or not.
--
-- = The model's server
--
-- Read from "Wiki.App.View.Body"'s @checkPeople@ and @sendPeople@, which
-- the machine's two asks run, and from the server they ask:
--
-- * a check for nobody signed in finds nobody and answers for every login;
-- * a check under a record that says the space is encrypted looks the
--   logins up among the space's readers;
-- * the tab's people cache ("Wiki.App.Backend.Http"'s @knownPeople@)
--   holds @ann@, found, and @cy@, nobody: a check of a plain page takes
--   them from it, and asks the server only for the rest, or nothing when
--   it knows them all;
-- * a check of a page asks the server whether the page is plain now: page
--   @plain@ is, page @sealed@ is not (its space was encrypted after the
--   record was read), and the server may not be reached ('Lost'), which
--   answers for no login. For a page not plain the logins are looked up
--   among the readers; for a plain page they may be sent;
-- * a send looks the logins up in the wiki's directory, or fails
--   ('Lost');
-- * the asks are answered when the run says so, one at a time, as late as
--   the run likes: after other drafts, after the scope changed and changed
--   back.
--
-- = The rules
--
-- After every step:
--
-- * no ask is made while one is out;
-- * no login is checked again under a scope whose lookup answered for
--   it: a lookup answers for its whole batch, the logins the cache knew
--   (found or nobody) and those it sent;
-- * a login reaches the server's directory only for a page plain now, for
--   a reader signed in, under the scope the preview shows when the send is
--   asked, and that scope is the one the check said yes under;
-- * every person the preview knows is one the server would name under the
--   scope shown, and every login known to be nobody is one it would not;
-- * once everything out has come back without a failure, every login the
--   draft mentions is known, unless the draft waits for its page, or a
--   failure since the last draft ended a lookup with nothing asked after
--   it (the next draft asks again). A draft taken while an ask was out is
--   asked when that ask's lookup ends, failed or not, with no other
--   draft.
module Test.PreviewMachine
  ( spec
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Protolude
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck (Gen, counterexample, elements, forAllShrinkShow, frequency, listOf, shrinkList, sublistOf, (.&&.))
import Wiki.App.Backend.Mem.State (MemState (spaces))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.View.People (Checked (..), Looked (..), People (..), foundOnly)
import Wiki.App.View.Preview.Machine
import Wiki.Core.Id (PageId (..), UserId (..))
import Wiki.Core.Space (Space (encryption))
import Wiki.Core.Vault (KeyId (..))
import Wiki.Core.Version (Author (..))

-- | A step of a run.
data Move
  = -- | The preview takes a draft under this scope, mentioning these logins.
    Draft Scope [Text]
  | -- | The ask out, if one is, is answered: by the server, or not at all.
    Answer Reach
  deriving stock (Show)

-- | Whether an answer reached the server.
data Reach = Reached | Lost
  deriving stock (Eq, Show)

-- | The logins a draft may mention.
logins :: [Text]
logins = ["ann", "bob", "cy"]

-- | The wiki's users by login: @cy@ is nobody.
directory :: Map Text Author
directory = Map.fromList [(l, Author {id = UserId ("user-" <> l), name = l, avatar = Nothing}) | l <- ["ann", "bob"]]

-- | The space's readers: @bob@ is no reader.
readers :: Map Text Author
readers = Map.restrictKeys directory (Set.fromList ["ann"])

-- | The space as the demo has it, plain, and as a record that says it is
-- encrypted.
plainSpace, sealedRecord :: Space
plainSpace = fromMaybe (panic "the demo has no space") (head (Map.elems (demoState demoNow).spaces))
sealedRecord = plainSpace {encryption = Just (KeyId "key-1")}

-- | The page plain now, and the page whose space was encrypted since its
-- record was read.
plainPage, sealedPage :: PageId
plainPage = PageId "plain"
sealedPage = PageId "sealed"

genScope :: Gen Scope
genScope = do
  page <- elements [Nothing, Just plainPage, Just sealedPage]
  space <- frequency [(3, pure plainSpace), (1, pure sealedRecord)]
  who <- frequency [(4, pure (Just (UserId "user-admin"))), (1, pure Nothing)]
  session <- elements [1, 2]
  pure Scope {page, space, reader = who, session}

genMove :: Gen Move
genMove = frequency [(2, Draft <$> genScope <*> sublistOf logins), (3, Answer <$> frequency [(4, pure Reached), (1, pure Lost)])]

shrinkMoves :: [Move] -> [[Move]]
shrinkMoves = shrinkList (const [])

-- | Who the server names for a login under a scope, as the check and the
-- send together would: nobody for nobody signed in, the readers for an
-- encrypted record or a page not plain, the directory for a plain page.
-- A text of no page known in a plain space is not looked up.
truth :: Scope -> Map Text Author
truth s
  | isNothing s.reader = mempty
  | isJust s.space.encryption = readers
  | s.page == Just sealedPage = readers
  | otherwise = directory

-- | The check's answer ("Wiki.App.View.Body"'s @checkPeople@).
checkAnswer :: Reach -> Scope -> [Text] -> Checked
checkAnswer reach s ls
  | isNothing s.reader = Settled (foundOnly mempty)
  | isJust s.space.encryption = Settled (foundOnly (Map.restrictKeys readers (Set.fromList ls)))
  | otherwise = case s.page of
      Nothing -> Settled (foundOnly mempty)
      -- As "Wiki.App.View.Body"'s @byLogin@: the cache first, then the
      -- check of the page for the rest.
      Just p
        | null rest -> Settled (foundOnly cached)
        | reach == Lost -> Settled Looked {found = cached, unanswered = rest}
        | p == sealedPage -> Settled (foundOnly (Map.restrictKeys readers (Set.fromList ls)))
        | otherwise -> Sendable cached rest
  where
    cached = Map.restrictKeys directory (Set.fromList ls `Set.intersection` Set.fromList ["ann"])
    rest = filter (`notElem` ["ann", "cy"]) ls

-- | What one run did, step by step, for the rules.
data Trace = Trace
  { model :: Model
  , outNow :: Maybe Effect
  , answering :: Maybe Effect
  -- ^ The ask whose answer the step takes, if it takes one.
  , broken :: [Text]
  -- ^ The rules broken so far, said in words.
  , sent :: [(Scope, [Text])]
  -- ^ What reached the server's directory, under which scope.
  , failedSince :: Bool
  -- ^ Whether an answer that failed since the last draft ended its lookup
  -- with nothing asked after it: the machine then asks again only with
  -- the next draft.
  , covered :: Map Int (Set Text)
  -- ^ By ticket, the logins a lookup asked under it answered for.
  }

-- | The scope the first draft is mounted under, before any move.
start :: Scope
start = Scope {page = Just plainPage, space = plainSpace, reader = Just (UserId "user-admin"), session = 1}

-- | Run the moves, from a preview mounted under 'start' with no draft.
run :: [Move] -> Trace
run = foldl' move (begin (Draft start ["ann"]) (Trace {model = initial start (Set.fromList ["ann"]) Nothing, outNow = Nothing, answering = Nothing, broken = [], sent = [], failedSince = False, covered = mempty}))
  where
    begin m t = move t m

move :: Trace -> Move -> Trace
move t m = case m of
  -- A failure waives the last rule only for a lookup no draft came
  -- during: one that came during it must be asked when it ends.
  Answer Lost
    | isJust t.outNow
    , not (maybe False (\o -> o.again) t.model.out) ->
        let t' = answering t m in if isNothing t'.outNow then t' {failedSince = True} else t'
  _ -> answering t m

answering :: Trace -> Move -> Trace
answering t = \case
  Draft s ls -> stepped (t {failedSince = False, answering = Nothing}) (Took s (Set.fromList ls))
  Answer reach -> case t.outNow of
    Nothing -> t
    Just asked@(Check n s ls) ->
      let answer = checkAnswer reach s ls
          t' = t {outNow = Nothing, answering = Just asked}
       in stepped (case answer of Settled l -> cover n ls l t'; Sendable {} -> t') (Checked n ls answer)
    Just asked@(Send n s known rest) ->
      let goes = reach == Reached
          answer
            | goes = foundOnly (known <> Map.restrictKeys directory (Set.fromList rest))
            | otherwise = Looked {found = known, unanswered = rest}
          t' = (t {outNow = Nothing, answering = Just asked}) {sent = if goes then (s, rest) : t.sent else t.sent}
          batch = maybe [] (\o -> o.logins) t.model.out
       in stepped (cover n batch answer t') (Sent n answer)

-- | The trace with the logins of a batch a lookup answered for, under its
-- ticket.
cover :: Int -> [Text] -> Looked -> Trace -> Trace
cover n batch l t = t {covered = Map.insertWith (<>) n (Set.fromList batch `Set.difference` Set.fromList l.unanswered) t.covered}

-- | One step of the machine, its effects taken as asks out, and the rules
-- read after it.
stepped :: Trace -> Event -> Trace
stepped t event =
  let (m, effects) = step event t.model
      oneAtATime = case (t.outNow, effects) of
        (Just _, _ : _) -> ["an ask was made while one was out: " <> show effects]
        (_, _ : _ : _) -> ["two asks in one step: " <> show effects]
        _ -> []
      sends =
        [ "logins sent under " <> show s <> " while the preview shows " <> show m.scope
        | Send _ s _ _ <- effects
        , not (sameScope s m.scope)
        ]
          <> [ "logins of a page not plain sent: " <> show s
             | Send _ s _ _ <- effects
             , s.page /= Just plainPage || isJust s.space.encryption || isNothing s.reader
             ]
          <> [ "a send asked under another scope than its check: " <> show s
             | Send _ s _ _ <- effects
             , Just (Check _ c _) <- [t.answering]
             , not (sameScope s c)
             ]
      again =
        [ "checked again under ticket " <> show n <> ": " <> show (filter (`Set.member` done) ls)
        | Check n _ ls <- effects
        , let done = Map.findWithDefault mempty n t.covered
        , any (`Set.member` done) ls
        ]
      wrong = truth m.scope
      people =
        [ "known as " <> show (Map.lookup l m.known.found) <> ", the server names " <> show (Map.lookup l wrong) <> ": " <> l
        | l <- Set.toList m.known.asked
        , Map.lookup l m.known.found /= Map.lookup l wrong
        ]
          <> ["found but not asked: " <> show (Map.keys m.known.found) | not (Map.keysSet m.known.found `Set.isSubsetOf` m.known.asked)]
   in t
        { model = m
        , -- An ask out stays out until its answer ('move' takes it out
          -- before the step that takes the answer).
          outNow = head effects <|> t.outNow
        , broken = t.broken <> oneAtATime <> again <> sends <> people
        }

-- | Answer everything out, reaching the server each time.
drain :: Trace -> Trace
drain t = go (20 :: Int) t
  where
    go 0 x = x
    go n x = if isJust x.outNow then go (n - 1) (move x (Answer Reached)) else x

spec :: Spec
spec = describe "Wiki.App.View.Preview.Machine" $ modifyMaxSuccess (max cases) $ do
  it "asks one thing at a time, sends logins only under the scope shown and checked, and knows the people the server names under it" $
    forAllShrinkShow (listOf genMove) shrinkMoves show $ \moves ->
      let t = run moves
       in counterexample (toS (unlines t.broken)) (null t.broken)
  it "knows every login of the draft once everything has come back, unless the draft waits for its page" $
    forAllShrinkShow (listOf genMove) shrinkMoves show $ \moves ->
      let t = drain (run moves)
       in counterexample (toS (unlines t.broken)) (null t.broken)
            .&&. counterexample ("lacking: " <> show (lacking t.model) <> " under " <> show t.model.scope) (waitsForPage t.model.scope || t.failedSince || null (lacking t.model))
            .&&. counterexample "still out" (isNothing t.outNow)
  it "drops the send of a check answered after the reader signed out and back in" $ do
    let signedOut = start {reader = Nothing, session = 2}
        again = start {session = 3}
        t = foldl' move (run []) [Draft start ["bob"], Draft signedOut ["bob"], Draft again ["bob"], Answer Reached]
    -- The check asked in session 1 is answered in session 3: nothing is
    -- sent for it, and the logins are checked again.
    t.sent `shouldBe` []
    t.outNow `shouldSatisfy` \case
      Just (Check n s ["bob"]) -> n == t.model.ticket && sameScope s again
      _ -> False
    (drain t).sent `shouldBe` [(again, ["bob"])]

-- | How many runs each property tries.
cases :: Int
cases = 5_000
