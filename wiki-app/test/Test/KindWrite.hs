-- | The host's write of a page under a page of a plugin's kind
-- ("Wiki.App.Plugin.Host"'s 'ownWrite' and 'writeUnder'), over the
-- in-memory backend, and the input the page view gives a kind's surface
-- ("Wiki.App.View.Page"'s 'kindInputOf').
--
-- The backend is wrapped ('Racing') so that a test can put a save of
-- someone else's, or an answer of its own, between the host's read of a
-- page and its save or create, or a change of someone else's just after
-- the host's list of the space; can make a create or a save happen and
-- its answer be lost; can make a read or a list fail as the network
-- fails; and can see which calls the host made.
--
-- The in-memory backend has no encrypted space ("Wiki.App.Backend.Mem"'s
-- 'Wiki.App.Backend.Encrypted.MonadEncryption' instance), so the sealed
-- routes of the create and the save are not run here. The browser suite
-- runs them ("Test.Browser.Encrypted").
module Test.KindWrite (spec) where

import Control.Monad.Trans.Class (MonadTrans (..))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, fromGregorian)
import Data.Time.Calendar.Month qualified as Time
import Halogen.Router (Router)
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (runMemDOM)
import Protolude
import Test.Harness.MemDom (viewContextAs)
import Test.Hspec
import Wiki.Api.Error (Staleness (..))
import Wiki.Api.Plugins (PluginId (..))
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), Session (..), WikiError (..), session)
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki, switchUser)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Plugin.Host (ownWrite, writeTries)
import Wiki.App.Route (Route (..), pageRoute, route)
import Wiki.App.View.Common (Context, errorMessage, spacePathOf)
import Wiki.App.View.Page qualified as Page
import Wiki.Core.Draft (Draft (..))
import Wiki.Core.Id (PageId, UserId (..))
import Wiki.Core.Page (PageSummary (..))
import Wiki.Core.Page qualified as P
import Wiki.Core.PageKind (PageKind (..), budgetKind)
import Wiki.Core.Slug (Slug, mkSlug)
import Wiki.Core.Space (Space (..), pagePath)
import Wiki.Core.User (Login (..), Standing (..))
import Wiki.Plugin (Child (..), KindInput (..), PageText (..), PageWrite (..), Target (..), WriteFailure (..))
import Wiki.Plugin.Budget.Format qualified as Budget
import Wiki.Plugin.Budget.Machine qualified as M
import Wiki.Plugin.Internal.Link (linkTo)
import Wiki.Plugin.Internal.Ref (PageRef (..))

slugs :: [Text] -> [Slug]
slugs = mapMaybe (rightToMaybe . mkSlug)

orPanic :: (Show e) => Either e a -> a
orPanic = either (panic . show) identity

--------------------------------------------------------------------------------
-- The backend, raced

-- | 'Before' is what happens at a write of the host's (a create or a
-- save): someone else's save of the wiki before the backend writes
-- ('Meanwhile'); an answer of the test's own in place of the write, which
-- writes nothing ('Answer'); or the backend's write, whose answer is then
-- lost and replaced by the test's ('Lost'), as when the connection drops
-- after the server committed.
data Before = Meanwhile (IO ()) | Answer WikiError | Lost WikiError

-- | 'Race' is what the wrapped backend is given: what happens at each of
-- the host's writes, in order; what someone else does just after each of
-- the host's lists, before the host's next call, in order; the reads and
-- lists answered 'Unreachable' ('cuts': the call's name, and which call of
-- that name, from 1); and the names of the calls the host made.
data Race = Race
  { before :: IORef [Before]
  , afterList :: IORef [IO ()]
  , cuts :: [(Text, Int)]
  , calls :: IORef [Text]
  }

-- | 'Racing' is the in-memory backend with a 'Race': every call is the
-- backend's, and the reads, lists, creates and saves are noted.
newtype Racing m a = Racing (ReaderT Race m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance MonadTrans Racing where
  lift = Racing . lift

-- | Note a call of this name, and say whether it is cut: answered
-- 'Unreachable' in place of the backend's answer.
noted :: (MonadIO m) => Text -> Racing m Bool
noted name = do
  r <- Racing ask
  n <- liftIO (atomicModifyIORef' r.calls (\cs -> (cs <> [name], count name cs + 1)))
  pure ((name, n) `elem` r.cuts)

-- | A read or a list: the backend's answer, or 'Unreachable' when the call
-- is cut.
readNoted :: (MonadIO m) => Text -> Racing m (Either WikiError a) -> Racing m (Either WikiError a)
readNoted name act = noted name >>= bool act (pure (Left dropped))

-- | A create or a save, with what happens at it ('Before').
writeNoted :: (MonadIO m) => Text -> Racing m (Either WikiError a) -> Racing m (Either WikiError a)
writeNoted name act = do
  _ <- noted name
  r <- Racing ask
  next <- liftIO (atomicModifyIORef' r.before (\bs -> (drop 1 bs, head bs)))
  case next of
    Just (Answer e) -> pure (Left e)
    Just (Lost e) -> act $> Left e
    Just (Meanwhile other) -> liftIO other >> act
    Nothing -> act

-- | The error of the HTTP backend for a request whose answer did not
-- arrive.
dropped :: WikiError
dropped = Unreachable "the network or the server is down"

instance (MonadWiki m, MonadIO m) => MonadWiki (Racing m) where
  getPage s path = readNoted "read" (lift (getPage s path))
  listPages s = do
    listed <- readNoted "list" (lift (listPages s))
    r <- Racing ask
    liftIO (atomicModifyIORef' r.afterList (\as -> (drop 1 as, head as)) >>= sequence_)
    pure listed
  createPageOf k s parent title body = writeNoted "create" (lift (createPageOf k s parent title body))
  savePageKeepingDraft p v title body = writeNoted "save" (lift (savePageKeepingDraft p v title body))

instance (MonadWiki m, MonadIO m) => MonadLoad (Racing m) where
  atOnce = fmap Just
  attempt = fmap Right
  endPreload = void (noted "endPreload")

type Raced = Racing (MemWiki IO)

-- | Run a program over the wiki with what happens at its writes, and give
-- the calls it made.
raced :: Wiki -> [Before] -> Raced a -> IO (a, [Text])
raced w befores = racedWith w befores [] []

-- | 'raced', with what someone else does just after each of the program's
-- lists, and the reads and lists cut.
racedWith :: Wiki -> [Before] -> [IO ()] -> [(Text, Int)] -> Raced a -> IO (a, [Text])
racedWith w befores afterLists cuts (Racing program) = do
  atWrites <- newIORef befores
  afterList <- newIORef afterLists
  calls <- newIORef []
  a <- runMemWiki w.wiki (runReaderT program Race {before = atWrites, afterList, cuts, calls})
  (a,) <$> readIORef calls

--------------------------------------------------------------------------------
-- The wiki

-- | The demo's team space with a budget's sheet, "Household", holding
-- November's page; the sheet's reference and the administrator's session.
data Wiki = Wiki
  { wiki :: IORef MemState
  , router :: Router Route
  , spaces :: [Space]
  , team :: Space
  , sheet :: P.Page
  , november :: P.Page
  , admin :: Session
  }

sheetText :: Text
sheetText = "Our household.\n"

-- | A budget's correction of November's row, as the sheet writes it: to
-- exactly November's page at this version, bound to the text and the
-- settings read ("Wiki.Plugin.Budget.Machine"'s 'M.rowChange').
correctAt :: Wiki -> UTCTime -> PageWrite
correctAt w version =
  let bread = "| 2026-11-03 | food | 12.30 |  | Bread |"
      row = M.RowRef {page = w.november.id, month = Time.YearMonth 2026 11, key = Budget.RowKey bread 0 1, text = novemberText, version = M.Version version, settings = Budget.defaultSettings}
      milk = Budget.Expense {day = fromGregorian 2026 11 3, category = "food", amount = 450, payer = Budget.Unknown, note = "Milk", noteInlines = []}
   in PageWrite {title = "2026-11", target = ExactlyAt w.november.id version M.pageChanged, change = \sheet m -> M.rowChange row (Just milk) (Budget.readSettings sheet) m}

novemberText :: Text
novemberText = "| Day | Category | Amount | Paid by | Note |\n|---|---|--:|---|---|\n| 2026-11-03 | food | 12.30 |  | Bread |\n"

withWiki :: (Wiki -> IO a) -> IO a
withWiki body = do
  wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
  router <- runMemDOM (runMemWiki wiki (Router.newRouter "/" Unknown route))
  w <- runMemWiki wiki $ do
    admin <- session
    team <- orPanic <$> getSpace (slugs ["team"])
    sheet <- orPanic <$> createPageOf budgetKind team.id Nothing "Household" sheetText
    november <- orPanic <$> createPage team.id (Just sheet.id) "2026-11" novemberText
    spaces <- listSpaces
    pure Wiki {wiki, router, spaces, team, sheet, november, admin}
  outcome <- body w
  Router.stop router
  pure outcome

contextOf :: Wiki -> Context
contextOf w = viewContextAs w.router w.admin w.spaces 0

-- | A page's path in its space, as the page view finds it.
pathIn :: Wiki -> Space -> PageId -> IO [Slug]
pathIn w s pid = do
  ps <- orPanic <$> runMemWiki w.wiki (listPages s.id)
  pure (fromMaybe (panic "no path") (pagePath s (`Map.lookup` Map.fromList [(p.id, p) | p <- ps]) pid))

-- | The reference of a page of the kind, as the page view makes it.
refOf :: Wiki -> Space -> P.Page -> IO PageRef
refOf w s p = do
  path <- pathIn w s p.id
  pure PageRef {space = s.id, spacePath = spacePathOf w.spaces s.id, path, page = p.id}

-- | The write, by the host, under the sheet of the wiki, with what happens
-- at its writes.
writeUnderSheet :: Wiki -> [Before] -> PageWrite -> IO (Either WriteFailure (Child Raced), [Text])
writeUnderSheet w befores = writeUnderSheetWith w befores []

-- | 'writeUnderSheet', with what someone else does just after each of the
-- host's lists.
writeUnderSheetWith :: Wiki -> [Before] -> [IO ()] -> PageWrite -> IO (Either WriteFailure (Child Raced), [Text])
writeUnderSheetWith w befores afterLists = writeUnderSheetCut w befores afterLists []

-- | 'writeUnderSheetWith', with the reads and lists cut.
writeUnderSheetCut :: Wiki -> [Before] -> [IO ()] -> [(Text, Int)] -> PageWrite -> IO (Either WriteFailure (Child Raced), [Text])
writeUnderSheetCut w befores afterLists cuts pw = do
  ref <- refOf w w.team w.sheet
  racedWith w befores afterLists cuts (ownWrite (contextOf w) budgetKind ref pw)

-- | A change that appends a row naming the first line of the sheet's text
-- as read when the write runs.
appending :: Text -> Text -> Maybe Text -> Either Text Text
appending row sheet month = Right (fromMaybe "" month <> "| " <> row <> " | " <> T.takeWhile (/= '\n') sheet <> " |\n")

-- | An add of a row to the month's page of this title.
addTo :: Text -> Text -> PageWrite
addTo month row = PageWrite {title = month, target = FirstTitled, change = appending row}

-- | A page's text as stored.
bodyOf :: Wiki -> PageId -> IO (Maybe Text)
bodyOf w pid = (\st -> (\p -> p.body) <$> Map.lookup pid st.pages) <$> readIORef w.wiki

-- | The pages directly under a page, as stored.
childrenOf :: Wiki -> PageId -> IO [P.Page]
childrenOf w pid = (\st -> [p | p <- Map.elems st.pages, p.parent == Just pid]) <$> readIORef w.wiki

-- | Someone else's save of a page: a line appended to its text.
savedByOther :: Wiki -> PageId -> Text -> IO ()
savedByOther w pid line = runMemWiki w.wiki $ do
  p <- maybe (panic "no page") pure . Map.lookup pid =<< liftIO ((\st -> st.pages) <$> readIORef w.wiki)
  void (orPanic <$> savePage pid p.updatedAt p.title (p.body <> line))

-- | Someone else's rename of a page: its text kept, its title changed.
renamedByOther :: Wiki -> PageId -> Text -> IO ()
renamedByOther w pid title = runMemWiki w.wiki $ do
  p <- maybe (panic "no page") pure . Map.lookup pid =<< liftIO ((\st -> st.pages) <$> readIORef w.wiki)
  void (orPanic <$> savePage pid p.updatedAt title p.body)

-- | The pages directly under the sheet with this title, in the space's
-- order.
titledUnderSheet :: Wiki -> Text -> IO [PageId]
titledUnderSheet w title = do
  ps <- orPanic <$> runMemWiki w.wiki (listPages w.team.id)
  pure [p.id | p <- ps, p.parent == Just w.sheet.id, p.title == title]

-- | An edit of exactly this page that appends a line to it.
editOf :: PageId -> PageWrite
editOf pid = PageWrite {title = "2026-11", target = Exactly pid, change = \_ m -> Right (fromMaybe "" m <> "| edited |\n")}

-- | Whether a write's answer is 'Unconfirmed'.
unconfirmed :: Either WriteFailure a -> Bool
unconfirmed = \case
  Left (Unconfirmed _) -> True
  _ -> False

count :: Text -> [Text] -> Int
count name = length . filter (== name)

spec :: Spec
spec = describe "the host's write of a page under a page of a plugin's kind" $ do
  describe "a write" $ do
    it "appends to the page of the title under the kind's page, changes only what the change changed, and keeps the reader's draft of it" $ withWiki $ \w -> do
      _ <- runMemWiki w.wiki (orPanic <$> saveDraft w.november.id w.november.updatedAt w.november.title "Unpublished words.")
      -- The sheet's text changed since the page view showed it: the change
      -- is given the text as read when the write runs.
      _ <- runMemWiki w.wiki (orPanic <$> savePage w.sheet.id w.sheet.updatedAt w.sheet.title "Our household, renamed.\n")
      (answer, calls) <- writeUnderSheet w [] (addTo "2026-11" "milk")
      let expected = novemberText <> "| milk | Our household, renamed. |\n"
      case answer of
        Right c -> do
          c.page.id `shouldBe` w.november.id
          c.page.updatedAt `shouldSatisfy` (> w.november.updatedAt)
          read' <- fst <$> raced w [] c.readText
          (\t -> t.body) <$> read' `shouldBe` Right expected
        Left why -> expectationFailure ("refused: " <> show why)
      bodyOf w w.november.id `shouldReturn` Just expected
      ((\d -> d.body) <$>) <$> runMemWiki w.wiki (orPanic <$> getDraft w.november.id) `shouldReturn` Just "Unpublished words."
      (count "save" calls, count "create" calls, count "endPreload" calls) `shouldBe` (1, 0, 1)

    it "makes the page under the kind's page when it has none of the title, a document with the text, in one request; a page of the title elsewhere is not it" $ withWiki $ \w -> do
      elsewhere <- runMemWiki w.wiki (orPanic <$> createPage w.team.id Nothing "2026-12" "Not under the sheet.\n")
      underNovember <- runMemWiki w.wiki (orPanic <$> createPage w.team.id (Just w.november.id) "2026-12" "Under a month.\n")
      (answer, calls) <- writeUnderSheet w [] (addTo "2026-12" "rent")
      made <-
        childrenOf w w.sheet.id <&> filter (\p -> p.title == "2026-12") >>= \case
          [p] -> pure p
          other -> panic ("not one page: " <> show (length other))
      (made.kind, made.body) `shouldBe` (Document, "| rent | Our household. |\n")
      case answer of
        Right c -> do
          c.page.id `shouldBe` made.id
          sheetPath <- pathIn w w.team w.sheet.id
          (c.link == linkTo w.router (pageRoute (slugs ["team"]) (sheetPath <> [made.slug]))) `shouldBe` True
          read' <- fst <$> raced w [] c.readText
          (\t -> t.body) <$> read' `shouldBe` Right made.body
        Left why -> expectationFailure ("refused: " <> show why)
      (count "create" calls, count "save" calls) `shouldBe` (1, 0)
      bodyOf w elsewhere.id `shouldReturn` Just "Not under the sheet.\n"
      bodyOf w underNovember.id `shouldReturn` Just "Under a month.\n"

    it "takes the first page of the title in the space's order when the kind's page has two" $ withWiki $ \w -> do
      secondPage <- runMemWiki w.wiki (orPanic <$> createPage w.team.id (Just w.sheet.id) "2026-11" "Second.\n")
      listed <- runMemWiki w.wiki (orPanic <$> listPages w.team.id)
      (first', other) <- case [p.id | p <- listed, p.parent == Just w.sheet.id, p.title == "2026-11"] of
        [a, b] -> pure (a, b)
        _ -> panic "not two pages"
      (answer, _) <- writeUnderSheet w [] (addTo "2026-11" "milk")
      ((\c -> c.page.id) <$> answer) `shouldBe` Right first'
      for_ [(w.november.id, novemberText), (secondPage.id, "Second.\n")] $ \(pid, text) ->
        bodyOf w pid `shouldReturn` Just (if pid == first' then text <> "| milk | Our household. |\n" else text)
      other `shouldNotBe` first'

    it "writes exactly the page named, and refuses it when it was moved away or deleted, making nothing" $ withWiki $ \w -> do
      let edit pid = PageWrite {title = "2026-11", target = Exactly pid, change = \_ m -> Right (maybe "" (T.replace "Bread" "Rolls") m)}
          gone = Left (Refused "The page moved or was deleted, so nothing was written.")
      -- A page under the sheet is written.
      (written, _) <- writeUnderSheet w [] (edit w.november.id)
      ((\c -> c.page.id) <$> written) `shouldBe` Right w.november.id
      bodyOf w w.november.id `shouldReturn` Just (T.replace "Bread" "Rolls" novemberText)
      -- Moved to the top of the space: not under the sheet any more.
      _ <- runMemWiki w.wiki (orPanic <$> movePage w.november.id w.team.id Nothing)
      (moved, calls) <- writeUnderSheet w [] (edit w.november.id)
      (const () <$> moved) `shouldBe` gone
      (count "save" calls, count "create" calls) `shouldBe` (0, 0)
      -- Deleted.
      december <- runMemWiki w.wiki (orPanic <$> createPage w.team.id (Just w.sheet.id) "2026-12" "December.\n")
      _ <- runMemWiki w.wiki (orPanic <$> deletePage december.id)
      (deleted, calls') <- writeUnderSheet w [] (edit december.id)
      (const () <$> deleted) `shouldBe` gone
      (count "save" calls', count "create" calls') `shouldBe` (0, 0)
      childrenOf w w.sheet.id `shouldReturn` []
      bodyOf w w.november.id `shouldReturn` Just (T.replace "Bread" "Rolls" novemberText)

    it "refuses when the kind's page is no longer of the kind, and writes nothing under it" $ withWiki $ \w -> do
      _ <- runMemWiki w.wiki (orPanic <$> setPageKind w.sheet.id Document)
      (added, calls) <- writeUnderSheet w [] (addTo "2026-11" "milk")
      (made, calls') <- writeUnderSheet w [] (addTo "2026-12" "rent")
      for_ [added, made] $ \a -> (const () <$> a) `shouldBe` Left (Refused "This page is no longer of this plugin's kind, so nothing was written under it.")
      (count "save" (calls <> calls'), count "create" (calls <> calls')) `shouldBe` (0, 0)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      length <$> childrenOf w w.sheet.id `shouldReturn` 1
      -- The budget's kind again is written under.
      _ <- runMemWiki w.wiki (orPanic <$> setPageKind w.sheet.id budgetKind)
      (again, _) <- writeUnderSheet w [] (addTo "2026-11" "milk")
      (const () <$> again) `shouldBe` Right ()

    it "refuses when another page is at the kind's page's path, or none, and writes nothing" $ withWiki $ \w -> do
      ref <- refOf w w.team w.sheet
      let moved = Left (Refused "This page was moved or deleted since it was shown, so nothing was written under it.")
      -- The sheet's path, with the id of another sheet: what the page view
      -- holds after the sheet was moved and another took its address.
      other <- runMemWiki w.wiki (orPanic <$> createPageOf budgetKind w.team.id Nothing "Other sheet" sheetText)
      (another, calls) <- raced w [] (ownWrite (contextOf w) budgetKind PageRef {space = ref.space, spacePath = ref.spacePath, path = ref.path, page = other.id} (addTo "2026-11" "milk"))
      (const () <$> another) `shouldBe` moved
      (gone, calls') <- raced w [] (ownWrite (contextOf w) budgetKind PageRef {space = ref.space, spacePath = ref.spacePath, path = slugs ["no-such-sheet"], page = ref.page} (addTo "2026-11" "milk"))
      (const () <$> gone) `shouldBe` moved
      (count "save" (calls <> calls'), count "create" (calls <> calls'), count "list" (calls <> calls')) `shouldBe` (0, 0, 0)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      childrenOf w other.id `shouldReturn` []
      -- The reference as the page view made it is written under.
      (written, _) <- raced w [] (ownWrite (contextOf w) budgetKind ref (addTo "2026-11" "milk"))
      (const () <$> written) `shouldBe` Right ()

    it "refuses a reader who may not edit the space, and writes nothing; an editor's same writes are made" $ withWiki $ \w -> do
      projects <- runMemWiki w.wiki (orPanic <$> getSpace (slugs ["team", "projects"]))
      (plans, month) <- runMemWiki w.wiki $ do
        plans <- orPanic <$> createPageOf budgetKind projects.id Nothing "Plans" sheetText
        month <- orPanic <$> createPage projects.id (Just plans.id) "2026-11" novemberText
        pure (plans, month)
      ref <- refOf w projects plans
      let writeAs u pw = do
            _ <- runMemWiki w.wiki (switchUser (Just (UserId u)))
            raced w [] (ownWrite (contextOf w) budgetKind ref pw)
      (appended, _) <- writeAs "user-reader" (addTo "2026-11" "milk")
      (made, _) <- writeAs "user-reader" (addTo "2026-12" "rent")
      for_ [appended, made] $ \a -> (const () <$> a) `shouldBe` Left (Refused (errorMessage Forbidden))
      bodyOf w month.id `shouldReturn` Just novemberText
      length <$> childrenOf w plans.id `shouldReturn` 1
      (appended', _) <- writeAs "user-admin" (addTo "2026-11" "milk")
      (made', _) <- writeAs "user-admin" (addTo "2026-12" "rent")
      for_ [appended', made'] $ \a -> (const () <$> a) `shouldBe` Right ()
      length <$> childrenOf w plans.id `shouldReturn` 2

    it "gives back the change's words and writes nothing when the change refuses" $ withWiki $ \w -> do
      let refusing month = PageWrite {title = month, target = FirstTitled, change = \_ _ -> Left "The amount is not a number."}
      (appended, calls) <- writeUnderSheet w [] (refusing "2026-11")
      (made, calls') <- writeUnderSheet w [] (refusing "2026-12")
      for_ [appended, made] $ \a -> (const () <$> a) `shouldBe` Left (Refused "The amount is not a number.")
      (count "save" (calls <> calls'), count "create" (calls <> calls')) `shouldBe` (0, 0)
      length <$> childrenOf w w.sheet.id `shouldReturn` 1

    it "saves no new version when the change gives the text back as it is, and answers the page as read" $ withWiki $ \w -> do
      (answer, calls) <- writeUnderSheet w [] PageWrite {title = "2026-11", target = FirstTitled, change = \_ m -> Right (fromMaybe "" m)}
      ((\c -> (c.page.id, c.page.updatedAt)) <$> answer) `shouldBe` Right (w.november.id, w.november.updatedAt)
      count "save" calls `shouldBe` 0
      bodyOf w w.november.id `shouldReturn` Just novemberText

  describe "a save that finds the page saved since its read" $ do
    it "is tried again on the fresh text, and saved" $ withWiki $ \w -> do
      (answer, calls) <- writeUnderSheet w [Meanwhile (savedByOther w w.november.id "| 2026-11-04 | food | 1.00 |  | Other tab |\n")] (addTo "2026-11" "milk")
      let expected = novemberText <> "| 2026-11-04 | food | 1.00 |  | Other tab |\n" <> "| milk | Our household. |\n"
      (const () <$> answer) `shouldBe` Right ()
      bodyOf w w.november.id `shouldReturn` Just expected
      -- Each try ends the preload, reads the sheet, lists and reads the
      -- page; the conflict's read is one more.
      (count "save" calls, count "endPreload" calls, count "list" calls) `shouldBe` (2, 2, 2)

    it "is refused at the bound, saying the page kept changing, and nothing of the reader's is written" $ withWiki $ \w -> do
      let others = [Meanwhile (savedByOther w w.november.id ("| other " <> show n <> " |\n")) | n <- [1 .. writeTries]]
      (answer, calls) <- writeUnderSheet w others (addTo "2026-11" "milk")
      (const () <$> answer) `shouldBe` Left (Refused "The page “2026-11” kept changing while this was written, so nothing was written.")
      count "save" calls `shouldBe` writeTries
      bodyOf w w.november.id `shouldReturn` Just (novemberText <> mconcat ["| other " <> show n <> " |\n" | n <- [1 .. writeTries :: Int]])

    it "refuses a write bound to the version read ('ExactlyAt') when the try after the conflict reads another version, with its own words, and tries nothing again" $ withWiki $ \w -> do
      let other = "| 2026-11-04 | food | 1.00 |  | Other tab |\n"
      (answer, calls) <- writeUnderSheet w [Meanwhile (savedByOther w w.november.id other)] (correctAt w w.november.updatedAt)
      (const () <$> answer) `shouldBe` Left (Refused M.pageChanged)
      (count "save" calls, count "list" calls) `shouldBe` (1, 1)
      bodyOf w w.november.id `shouldReturn` Just (novemberText <> other)

  describe "a write bound to the version of the page read (ExactlyAt)" $ do
    it "is refused with its own words, nothing saved, when the page is at another version, though its text is the one read" $ withWiki $ \w -> do
      (answer, calls) <- writeUnderSheet w [] (correctAt w (addUTCTime (-60) w.november.updatedAt))
      (const () <$> answer) `shouldBe` Left (Refused M.pageChanged)
      (count "save" calls, count "list" calls) `shouldBe` (0, 1)
      bodyOf w w.november.id `shouldReturn` Just novemberText
    it "is saved when the page is at the version read" $ withWiki $ \w -> do
      (answer, calls) <- writeUnderSheet w [] (correctAt w w.november.updatedAt)
      ((\c -> c.page.id) <$> answer) `shouldBe` Right w.november.id
      count "save" calls `shouldBe` 1
      bodyOf w w.november.id `shouldReturn` Just (T.replace "| 12.30 |  | Bread |" "| 4.50 |  | Milk |" novemberText)

    it "is refused at once, with the conflict's words, when the page's version did not change, and a stale answer is never sent again" $ withWiki $ \w -> do
      (conflict, calls) <- writeUnderSheet w [Answer (Conflict "This page has no key.")] (addTo "2026-11" "milk")
      (const () <$> conflict) `shouldBe` Left (Refused "This page has no key.")
      count "save" calls `shouldBe` 1
      (stale, calls') <- writeUnderSheet w [Answer (Stale SpaceIsEncrypted "This space is encrypted now.")] (addTo "2026-11" "milk")
      (const () <$> stale) `shouldBe` Left (Refused "This space is encrypted now.")
      count "save" calls' `shouldBe` 1
      bodyOf w w.november.id `shouldReturn` Just novemberText

  describe "a write whose create or save failed to answer" $ do
    it "is unconfirmed when the save was made and its answer was lost, and the page holds the change" $ withWiki $ \w -> do
      (answer, calls) <- writeUnderSheet w [Lost dropped] (addTo "2026-11" "milk")
      (const () <$> answer) `shouldSatisfy` unconfirmed
      bodyOf w w.november.id `shouldReturn` Just (novemberText <> "| milk | Our household. |\n")
      (count "save" calls, count "create" calls) `shouldBe` (1, 0)

    it "is unconfirmed when the create was made and its answer was lost, and the page is there" $ withWiki $ \w -> do
      (answer, calls) <- writeUnderSheet w [Lost dropped] (addTo "2026-12" "rent")
      (const () <$> answer) `shouldSatisfy` unconfirmed
      december <- titledUnderSheet w "2026-12"
      length december `shouldBe` 1
      traverse (bodyOf w) december `shouldReturn` [Just "| rent | Our household. |\n"]
      (count "save" calls, count "create" calls) `shouldBe` (0, 1)

    it "is unconfirmed when the network failed and nothing was written, since the backend cannot tell the two apart" $ withWiki $ \w -> do
      (saved, calls) <- writeUnderSheet w [Answer dropped] (addTo "2026-11" "milk")
      (made, calls') <- writeUnderSheet w [Answer dropped] (addTo "2026-12" "rent")
      for_ [saved, made] $ \a -> (const () <$> a) `shouldSatisfy` unconfirmed
      (count "save" (calls <> calls'), count "create" (calls <> calls')) `shouldBe` (1, 1)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      length <$> childrenOf w w.sheet.id `shouldReturn` 1

    it "is refused, with the server's words, when the server refused the create" $ withWiki $ \w -> do
      (forbidden, _) <- writeUnderSheet w [Answer Forbidden] (addTo "2026-12" "rent")
      (invalid, _) <- writeUnderSheet w [Answer (Invalid "Too many requests: wait a minute.")] (addTo "2026-12" "rent")
      (const () <$> forbidden) `shouldBe` Left (Refused (errorMessage Forbidden))
      (const () <$> invalid) `shouldBe` Left (Refused "Too many requests: wait a minute.")
      length <$> childrenOf w w.sheet.id `shouldReturn` 1

    it "is refused when a read before it failed to answer: the kind's page, the list or the target; nothing is sent to write" $ withWiki $ \w -> do
      -- The reads of an add to November: the sheet, the list, November.
      -- The add of December reads the sheet and the list, then creates.
      for_ [(addTo "2026-11" "milk", ("read", 1)), (addTo "2026-11" "milk", ("list", 1)), (addTo "2026-11" "milk", ("read", 2)), (addTo "2026-12" "rent", ("list", 1))] $ \(pw, cut) -> do
        (answer, calls) <- writeUnderSheetCut w [] [] [cut] pw
        (const () <$> answer) `shouldBe` Left (Refused (errorMessage dropped))
        (count "save" calls, count "create" calls) `shouldBe` (0, 0)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      length <$> childrenOf w w.sheet.id `shouldReturn` 1

  describe "the pages a write may target" $ do
    let template = Left (Refused "The page is a template, so nothing was written.")
    it "passes over a template of the title and makes the page, and refuses a template named exactly" $ withWiki $ \w -> do
      _ <- runMemWiki w.wiki (orPanic <$> setPageTemplate w.november.id True)
      (added, calls) <- writeUnderSheet w [] (addTo "2026-11" "milk")
      made <-
        childrenOf w w.sheet.id <&> filter (\p -> p.id /= w.november.id) >>= \case
          [p] -> pure p
          other -> panic ("not one page: " <> show (length other))
      (made.title, made.template, made.body) `shouldBe` ("2026-11", False, "| milk | Our household. |\n")
      ((\c -> c.page.id) <$> added) `shouldBe` Right made.id
      (count "save" calls, count "create" calls) `shouldBe` (0, 1)
      (edited, calls') <- writeUnderSheet w [] (editOf w.november.id)
      (const () <$> edited) `shouldBe` template
      (count "save" calls', count "create" calls') `shouldBe` (0, 0)
      bodyOf w w.november.id `shouldReturn` Just novemberText

    it "starts again from the list when the page found became a template before its read, and refuses it when named exactly" $ withWiki $ \w -> do
      let madeTemplate = void (runMemWiki w.wiki (orPanic <$> setPageTemplate w.november.id True))
      (added, calls) <- writeUnderSheetWith w [] [madeTemplate] (addTo "2026-11" "milk")
      made <- titledUnderSheet w "2026-11" <&> filter (/= w.november.id)
      ((\c -> [c.page.id]) <$> added) `shouldBe` Right made
      (count "list" calls, count "save" calls, count "create" calls) `shouldBe` (2, 0, 1)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      _ <- runMemWiki w.wiki (orPanic <$> setPageTemplate w.november.id False)
      (edited, calls') <- writeUnderSheetWith w [] [madeTemplate] (editOf w.november.id)
      (const () <$> edited) `shouldBe` template
      (count "save" calls', count "create" calls') `shouldBe` (0, 0)
      bodyOf w w.november.id `shouldReturn` Just novemberText

    it "starts again from the list when the page found was renamed before its read, and refuses a page named exactly that was renamed, writing nothing" $ withWiki $ \w -> do
      (added, calls) <- writeUnderSheetWith w [] [renamedByOther w w.november.id "November"] (addTo "2026-11" "milk")
      made <- titledUnderSheet w "2026-11"
      ((\c -> [c.page.id]) <$> added) `shouldBe` Right made
      (count "list" calls, count "save" calls, count "create" calls) `shouldBe` (2, 0, 1)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      let renamed = Left (Refused "This page was renamed, so nothing was written.")
      -- Renamed between the list and the read of the page.
      (edited, calls') <- writeUnderSheetWith w [] [renamedByOther w w.november.id "2026-12"] (editOf w.november.id)
      (const () <$> edited) `shouldBe` renamed
      (count "save" calls', count "create" calls') `shouldBe` (0, 0)
      -- Renamed before the write: the list shows the new title already.
      (again, calls'') <- writeUnderSheet w [] (editOf w.november.id)
      (const () <$> again) `shouldBe` renamed
      (count "save" calls'', count "create" calls'') `shouldBe` (0, 0)
      bodyOf w w.november.id `shouldReturn` Just novemberText
      -- Its title again, trimmed as a write's title is, it is written.
      renamedByOther w w.november.id " 2026-11 "
      (written, _) <- writeUnderSheet w [] (editOf w.november.id)
      ((\c -> c.page.id) <$> written) `shouldBe` Right w.november.id
      bodyOf w w.november.id `shouldReturn` Just (novemberText <> "| edited |\n")

    it "is refused at the bound when each page found was renamed before its read, and writes and makes nothing" $ withWiki $ \w -> do
      others <- for [2 .. writeTries] $ \n -> runMemWiki w.wiki (orPanic <$> createPage w.team.id (Just w.sheet.id) "2026-11" ("Page " <> show n <> ".\n"))
      let renameFirst n = titledUnderSheet w "2026-11" >>= traverse_ (\pid -> renamedByOther w pid ("Renamed " <> show n)) . head
      (answer, calls) <- writeUnderSheetWith w [] [renameFirst n | n <- [1 .. writeTries]] (addTo "2026-11" "milk")
      (const () <$> answer) `shouldBe` Left (Refused "The page “2026-11” kept changing while this was written, so nothing was written.")
      (count "list" calls, count "save" calls, count "create" calls) `shouldBe` (writeTries, 0, 0)
      titledUnderSheet w "2026-11" `shouldReturn` []
      bodyOf w w.november.id `shouldReturn` Just novemberText
      for_ (zip [2 :: Int ..] others) $ \(n, p) -> bodyOf w p.id `shouldReturn` Just ("Page " <> show n <> ".\n")

    it "looks for and makes the title trimmed, so a title with blanks around it finds the page made with it" $ withWiki $ \w -> do
      (appended, calls) <- writeUnderSheet w [] (addTo " 2026-11 " "milk")
      ((\c -> c.page.id) <$> appended) `shouldBe` Right w.november.id
      (count "save" calls, count "create" calls) `shouldBe` (1, 0)
      bodyOf w w.november.id `shouldReturn` Just (novemberText <> "| milk | Our household. |\n")
      (made, _) <- writeUnderSheet w [] (addTo "\t2026-12  " "rent")
      (again, calls') <- writeUnderSheet w [] (addTo " 2026-12" "water")
      december <- titledUnderSheet w "2026-12"
      ((\c -> [c.page.id]) <$> made) `shouldBe` Right december
      ((\c -> [c.page.id]) <$> again) `shouldBe` Right december
      (count "save" calls', count "create" calls') `shouldBe` (1, 0)
      traverse (bodyOf w) december `shouldReturn` [Just "| rent | Our household. |\n| water | Our household. |\n"]

    it "takes a page whose stored title has blanks around it, as an import stores one, as the page of the title, and makes no second one" $ withWiki $ \w -> do
      -- An import stores an archive's title as it is; the in-memory
      -- backend's save trims, so the title is set in its state.
      modifyIORef' w.wiki (\st -> st {pages = Map.adjust (\p -> P.savedAs p.updatedAt " 2026-11 " p.body p) w.november.id st.pages})
      listed <- runMemWiki w.wiki (orPanic <$> listPages w.team.id)
      [p.title | p <- listed, p.id == w.november.id] `shouldBe` [" 2026-11 "]
      (answer, calls) <- writeUnderSheet w [] (addTo "2026-11" "milk")
      ((\c -> c.page.id) <$> answer) `shouldBe` Right w.november.id
      (count "list" calls, count "save" calls, count "create" calls) `shouldBe` (1, 1, 0)
      bodyOf w w.november.id `shouldReturn` Just (novemberText <> "| milk | Our household. |\n")
      length <$> childrenOf w w.sheet.id `shouldReturn` 1

    it "refuses a title that is blank once trimmed before it reads anything" $ withWiki $ \w -> do
      (added, calls) <- writeUnderSheet w [] (addTo " \t " "milk")
      (edited, calls') <- writeUnderSheet w [] PageWrite {title = "  ", target = Exactly w.november.id, change = \_ m -> Right (fromMaybe "" m <> "| edited |\n")}
      for_ [added, edited] $ \a -> (const () <$> a) `shouldBe` Left (Refused "A page's title cannot be blank.")
      (calls, calls') `shouldBe` ([], [])
      bodyOf w w.november.id `shouldReturn` Just novemberText
      length <$> childrenOf w w.sheet.id `shouldReturn` 1

  describe "the page view's input for a kind's surface" $ do
    let inputFor w who s ps path = Page.Input {context = viewContextAs w.router who w.spaces 0, space = s, pages = ps, path, version = Nothing, feed = Nothing, clock = Nothing}
        reader' (i :: KindInput (MemWiki IO)) = (i.user, i.login, i.displayName, i.mayEdit, i.mayAdminister)
    it "names the reader by id, login and name, and says whether they edit through the page and administer the space" $ withWiki $ \w -> do
      ps <- runMemWiki w.wiki (orPanic <$> listPages w.team.id)
      sheetPath <- pathIn w w.team w.sheet.id
      let admin = Page.kindInputOf (inputFor w w.admin w.team ps sheetPath) False (PluginId "budget") budgetKind w.sheet
      reader' admin `shouldBe` (Just (UserId "user-admin"), Just (Login "admin"), Just "Ada Admin", True, True)
      -- The server's operator has no account.
      let operator = Page.kindInputOf (inputFor w w.admin {standing = Operator} w.team ps sheetPath) False (PluginId "budget") budgetKind w.sheet
      reader' operator `shouldBe` (Nothing, Nothing, Nothing, True, True)
      -- An editor of the blog, who does not administer it.
      blog <- runMemWiki w.wiki (orPanic <$> getSpace (slugs ["blog"]))
      costs <- runMemWiki w.wiki (orPanic <$> createPageOf budgetKind blog.id Nothing "Costs" sheetText)
      editor <- runMemWiki w.wiki (switchUser (Just (UserId "user-editor")) >> session)
      blogPages <- runMemWiki w.wiki (orPanic <$> listPages blog.id)
      costsPath <- pathIn w blog costs.id
      let editing = Page.kindInputOf (inputFor w editor blog blogPages costsPath) False (PluginId "budget") budgetKind costs
      reader' editing `shouldBe` (Just (UserId "user-editor"), Just (Login "editor"), Just "Edgar Editor", True, False)
      -- Inputs are compared by the new fields too.
      (admin == operator) `shouldBe` False
      -- A page shown read only (its versions came wrong from the server)
      -- gives no right to edit through its surface, as it offers no Edit.
      let readOnly = Page.kindInputOf (inputFor w w.admin w.team ps sheetPath) True (PluginId "budget") budgetKind w.sheet
      reader' readOnly `shouldBe` (Just (UserId "user-admin"), Just (Login "admin"), Just "Ada Admin", False, True)

    it "refuses a write on a page shown read only, and reads and sends nothing" $ withWiki $ \w -> do
      ps <- runMemWiki w.wiki (orPanic <$> listPages w.team.id)
      sheetPath <- pathIn w w.team w.sheet.id
      let input = Page.kindInputOf (inputFor w w.admin w.team ps sheetPath) True (PluginId "budget") budgetKind w.sheet :: KindInput Raced
      (answer, calls) <- raced w [] (input.write (addTo "2026-12" "rent"))
      ((\c -> c.page.id) <$> answer) `shouldBe` Left (Refused "This page is shown read-only, so nothing was written.")
      calls `shouldBe` []

    it "writes a page directly under the page shown" $ withWiki $ \w -> do
      ps <- runMemWiki w.wiki (orPanic <$> listPages w.team.id)
      sheetPath <- pathIn w w.team w.sheet.id
      let input = Page.kindInputOf (inputFor w w.admin w.team ps sheetPath) False (PluginId "budget") budgetKind w.sheet :: KindInput (MemWiki IO)
      answer <- runMemWiki w.wiki (input.write (addTo "2026-12" "rent"))
      made <- childrenOf w w.sheet.id <&> filter (\p -> p.title == "2026-12")
      ((\c -> c.page.id) <$> answer) `shouldBe` Right (fromMaybe (panic "not made") (head (map (\p -> p.id) made)))
      ((\c -> c.page.parent) <$> answer) `shouldBe` Right (Just w.sheet.id)
      length made `shouldBe` 1
