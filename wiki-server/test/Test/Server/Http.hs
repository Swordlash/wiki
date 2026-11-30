-- | The application's backend over HTTP ("Wiki.App.Backend.Http") against
-- this server's API: the backend's contract, every law of it, kept by
-- 'HttpWiki' talking to the API's application, as each of the demo's users
-- and nobody.
--
-- The requests are the bytes 'HttpWiki' makes (its addresses, headers,
-- JSON and multipart bodies), handed to the API's WAI application in the
-- same process, and the answers the bytes it gives back: everything a
-- browser's @fetch@ would carry, but the sockets. In process rather than
-- over a listener, because the contract runs as each of the demo's users,
-- who have no passwords to sign in with, and the principal of a request
-- in process is given rather than found. Signing in, and the listeners
-- themselves, are "Test.Server.Accounts"' and "Test.Server.Api"'s.
module Test.Server.Http (spec, withApiEnv) where

import Data.Aeson (Value (..), toJSON)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Time (getCurrentTime)
import Ki qualified
import MCP.Server (ephemeralStateCodec)
import Protolude
import Test.Database (Backing)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Test.Storage.Fixture (demoArchive, ok, path, whoFor, withDemo)
import Wiki.Api.Import
import Wiki.Api.Plugins (PluginChoice (..), PluginId (..), PluginOptionsRead (..), PluginState (..), Plugins (..))
import Wiki.App.Backend (MonadWiki (..))
import Wiki.App.Backend.Contract (Fixture (..))
import Wiki.App.Backend.Contract qualified as Contract
import Wiki.App.Backend.Contract.Admin qualified as Admin
import Wiki.App.Backend.Contract.Backlinks qualified as Backlinks
import Wiki.App.Backend.Contract.Comments qualified as Comments
import Wiki.App.Backend.Contract.Notifications qualified as Notifications
import Wiki.App.Backend.Contract.Plain qualified as Plain
import Wiki.App.Backend.Contract.Plugins qualified as Plugins
import Wiki.App.Backend.Contract.Stars qualified as Stars
import Wiki.App.Backend.Contract.Titled qualified as Titled
import Wiki.App.Backend.Http (HttpWiki, applyImport, newHttpEnv, previewImport, runHttpWiki)
import Wiki.App.Backend.Http.Transport (Transport (..), requestUrl)
import Wiki.App.Backend.Plugins (MonadPlugins (..), editPluginOptions)
import Wiki.App.Demo (demoNow)
import Wiki.App.View.Plugins.Machine qualified as Machine
import Wiki.Core.Export (Archive (..), writeArchive)
import Wiki.Core.Export.Zip (zipFiles)
import Wiki.Core.Page qualified as P
import Wiki.Core.Slug (mkSlug)
import Wiki.Core.Space qualified as S
import Wiki.Server.Api (Env (..))
import Wiki.Server.Backups (newBackupService)
import Wiki.Server.BasicSignIn (newBasicSignIns)
import Wiki.Server.Events (newHub)
import Wiki.Server.Export (newEngine, newExports, probeTimeout)
import Wiki.Server.Feed (newFeedCache)
import Wiki.Server.Limiter (defaultLimits, newLimiter)
import Wiki.Server.Log (newErrorRing, silentLogger)
import Wiki.Server.Metrics (newMetrics)
import Wiki.Server.Oidc (newFlows, newProviderCache)
import Wiki.Server.Opaque (defaultStretch, newAttempts, newProofs)
import Wiki.Server.Render (inProcess)
import Wiki.Server.SecondFactor (newPendingSignIns)
import Wiki.Server.Storage (Storage, Who (..))
import Wiki.Server.Vault (newCeremonies)

spec :: Backing -> Spec
spec backing = describe "HttpWiki against the server's API" $ do
  Contract.spec (type (HttpWiki IO)) fixture
  Admin.spec (type (HttpWiki IO)) fixture
  Comments.spec (type (HttpWiki IO)) fixture
  Notifications.spec (type (HttpWiki IO)) fixture
  Stars.spec (type (HttpWiki IO)) fixture
  Plugins.spec (type (HttpWiki IO)) fixture
  Backlinks.spec (type (HttpWiki IO)) fixture
  Titled.spec (type (HttpWiki IO)) fixture
  Plain.spec (type (HttpWiki IO)) fixture
  importing backing
  cachedOptions backing
  writtenNotReadBack backing
  where
    fixture example =
      withDemo backing $ \st -> withApiEnv st $ \env ->
        example (Fixture (\as program -> whoFor st as >>= \who -> newHttpEnv (inProcess env who) >>= \http -> runHttpWiki http program))

-- | An edit of a plugin's options ("Wiki.App.Backend.Plugins"'s
-- 'editPluginOptions') in a tab whose backend kept what is on, older than
-- what the server now keeps: the edit is made on the server's options, an
-- edit that changes nothing writes nothing and answers the server's, and
-- the next read of what is on asks the server, so the shell then holds
-- what the server keeps.
cachedOptions :: Backing -> Spec
cachedOptions backing = describe "a plugin's options in a tab with an older copy of what is on" $
  it "are edited on what the server keeps, and read from the server after the edit" $
    withDemo backing $ \st -> withApiEnv st $ \env -> do
      who <- whoFor st (Contract.As "editor")
      tab <- newHttpEnv (inProcess env who)
      elsewhere <- newHttpEnv (inProcess env who)
      let calendar = PluginId "calendar"
          listOf xs = Just (toJSON (xs :: [Text]))
      -- The tab reads what is on, and keeps it; another device writes.
      _ <- runHttpWiki tab pluginsNow >>= ok
      _ <- runHttpWiki elsewhere (setPluginOptions calendar (toJSON ["elsewhere" :: Text])) >>= ok
      -- The tab's copy is older: it still says none.
      (\p -> Map.lookup calendar p.mine) <$> (runHttpWiki tab pluginsNow >>= ok) `shouldReturn` Nothing
      me <- (\r -> r.user) <$> (runHttpWiki elsewhere (pluginOptionsRead calendar) >>= ok)
      -- An edit that changes nothing writes nothing, answers the server's
      -- options, and the tab's next read of what is on is the server's.
      runHttpWiki tab (editPluginOptions me calendar Right) `shouldReturn` Right PluginChoice {state = PluginDefault, options = listOf ["elsewhere"]}
      (\p -> (\c -> c.options) <$> Map.lookup calendar p.mine) <$> (runHttpWiki tab pluginsNow >>= ok) `shouldReturn` Just (listOf ["elsewhere"])
      -- An edit that adds keeps what the other device wrote.
      let adding x o = Right (Just (toJSON (maybe [] (\v -> case v of Array a -> [y | String y <- toList a]; _ -> []) o <> [x :: Text])))
      _ <- runHttpWiki elsewhere (setPluginOptions calendar (toJSON ["elsewhere" :: Text, "again"])) >>= ok
      runHttpWiki tab (editPluginOptions me calendar (adding "here")) `shouldReturn` Right PluginChoice {state = PluginDefault, options = listOf ["elsewhere", "again", "here"]}

-- | A write of a plugin's options by the shell's machine ("Wiki.App.View.Plugins.Machine"),
-- its asks carried out by the HTTP backend, when the network fails just
-- after the write. A read of what is on would then be answered by the
-- service worker's copy, kept before the write, as a success; the
-- transport here does what the worker does. The machine holds the write's
-- answer, and asks for no read after it; nor after a second write that
-- cannot reach the server.
writtenNotReadBack :: Backing -> Spec
writtenNotReadBack backing = describe "a write of a plugin's options when the network fails after it" $
  it "is held as the write answered, with no read of what is on after it" $
    withDemo backing $ \st -> withApiEnv st $ \env -> do
      who <- whoFor st (Contract.As "editor")
      offline <- newIORef False
      kept <- newIORef Nothing
      readsAfter <- newIORef (0 :: Int)
      let Transport server = inProcess env who
          -- The service worker: an answer of what is on is kept, and given
          -- once the network is gone; anything else then fails.
          worker = Transport $ \r -> do
            gone <- readIORef offline
            -- The address is read only (GET): what is on.
            let whatIsOn = requestUrl r == "api/v1/plugins"
            if gone
              then
                if whatIsOn
                  then modifyIORef' readsAfter (+ 1) >> (maybe (Left "offline") Right <$> readIORef kept)
                  else pure (Left "offline")
              else do
                answer <- server r
                when whatIsOn (for_ (rightToMaybe answer) (writeIORef kept . Just))
                pure answer
      tab <- newHttpEnv worker
      let calendar = PluginId "calendar"
          written = Just (toJSON ["here" :: Text])
      me <- (\r -> r.user) <$> (runHttpWiki tab (pluginOptionsRead calendar) >>= ok)
      start <- runHttpWiki tab pluginsNow >>= ok
      installed <- runHttpWiki tab externalPluginsNow >>= ok
      let carry m = \case
            [] -> pure m
            e : rest -> case e of
              Machine.EditOptions a p n -> do
                -- The first edit subscribes, the second takes it back.
                answer <- runHttpWiki tab (editPluginOptions me p (const (Right (if n == 0 then written else Nothing))))
                -- The network goes, the first write made.
                writeIORef offline True
                next (Machine.OptionsWritten a p answer) m rest
              Machine.Load a -> runHttpWiki tab pluginsNow >>= \answer -> next (Machine.Loaded a answer) m rest
              Machine.LoadInstalled a -> runHttpWiki tab externalPluginsNow >>= \answer -> next (Machine.LoadedInstalled a answer) m rest
              other -> panic ("an ask this test makes none of: " <> show other)
          next event m rest = let (m', more) = Machine.step event m in carry m' (rest <> more)
          (m0, effects0) = Machine.step (Machine.OptionsEdited calendar 0 written) (Machine.initialRead (Just start) (Just installed) 0)
      m <- carry m0 effects0
      Machine.shownOptions m calendar `shouldBe` written
      readIORef readsAfter `shouldReturn` 0
      -- A second click, with the network gone: its edit cannot reach the
      -- server, and no read follows, which the worker would answer from
      -- its copy. The options written stay, with the failure told.
      let (m1, effects1) = Machine.step (Machine.OptionsEdited calendar 1 Nothing) m
      m2 <- carry m1 effects1
      Machine.shownOptions m2 calendar `shouldBe` written
      readIORef readsAfter `shouldReturn` 0
      Map.member calendar m2.optionsRefused `shouldBe` True
      -- The first write was made, and the second was not.
      elsewhere <- newHttpEnv (inProcess env who)
      ((\r -> r.options) <$> (runHttpWiki elsewhere (pluginOptionsRead calendar) >>= ok)) `shouldReturn` written

-- | The import's two steps, as the administration's dialog makes them: the
-- forms 'previewImport' and 'applyImport' write, read by the server as the
-- archive and the choices they carry.
--
-- The archive is the demo's, as its export writes it, with one page
-- changed (a conflict) and one space moved to a path the server does not
-- have (a new space, with its subspace and its pages), into a server that
-- has the demo already.
importing :: Backing -> Spec
importing backing = describe "importing an archive" $
  it "previews it, and imports it as chosen, once, then finds it all there" $
    withDemo backing $ \st -> withApiEnv st $ \env -> do
      http <- newHttpEnv (inProcess env Administrator)
      let run :: HttpWiki IO a -> IO a
          run = runHttpWiki http
          zipped = zipFiles demoNow (writeArchive changed)
          hello = PageRef {space = path "blog", page = path "hello-world"}
          -- The on-call page, under the team's home page, the handbook.
          onCall = PageRef {space = path "crew", page = path "on-call"}
      plan <- ok =<< run (previewImport zipped)
      [(s.path, s.status) | s <- plan.spaces]
        `shouldBe` [(path "blog", SpaceMerged), (path "docs", SpaceMerged), (path "crew", SpaceNew), (path "crew/projects", SpaceNew)]
      [(x.path, (\c -> c.sameContent) <$> x.conflict) | s <- plan.spaces, s.path == path "blog", x <- s.pages]
        `shouldBe` [([], Just True), (path "hello-world", Just False), (path "notes-on-haskell", Just True)]
      let choices = ImportChoices {skipSpaces = [], skipPages = [onCall], conflicts = [ConflictChoice {page = hello, resolution = TakeImported}]}
      run (applyImport zipped choices)
        `shouldReturn` Right ImportSummary {spacesCreated = 2, spacesMerged = 2, pagesCreated = 3, pagesReplaced = 1, pagesKept = 7, pagesSkipped = 1, attachments = 1}
      blog <- ok =<< run (getSpace (path "blog"))
      page <- ok =<< run (getPage blog.id (path "hello-world"))
      page.body `shouldBe` "Brought in from the demo."
      crew <- ok =<< run (getSpace (path "crew/projects"))
      map (\p -> p.title) <$> (ok =<< run (listPages crew.id)) `shouldReturn` ["The wiki"]
      -- The team's template came in as one.
      team <- ok =<< run (getSpace (path "crew"))
      (\p -> p.template) <$> (ok =<< run (getPage team.id (path "weekly-sync"))) `shouldReturn` True
      -- Again: everything is there already, but the pages left out.
      again <- ok =<< run (previewImport zipped)
      [s.status | s <- again.spaces] `shouldBe` replicate 4 SpaceMerged
      [(s.path, x.path) | s <- again.spaces, x <- s.pages, isNothing x.conflict]
        `shouldBe` [(path "crew", path "on-call")]
      -- The team's home page is the archive's, the root of its pages.
      handbook <- ok =<< run (getPage team.id [])
      (handbook.title, Just handbook.id) `shouldBe` ("Team handbook", team.homePage)
  where
    -- The demo, with Hello, world rewritten and Team at another path.
    changed =
      demoArchive
        { pages = [if p.slug == slug "hello-world" then p {P.body = "Brought in from the demo."} else p | p <- demoArchive.pages]
        , spaces = [if s.slug == slug "team" then s {S.slug = slug "crew"} else s | s <- demoArchive.spaces]
        }
    slug = either (panic . show) identity . mkSlug

-- | 'withApiEnv' keeps an API environment and its reset scope inside the
-- storage's lifetime, as the server does.
withApiEnv :: Storage -> (Env -> IO a) -> IO a
withApiEnv storage test = Ki.scoped $ \resetTasks -> do
  startedAt <- getCurrentTime
  limiter <- newLimiter defaultLimits
  registrations <- newLimiter defaultLimits
  flows <- newFlows
  providerCache <- newProviderCache
  events <- newHub
  exports <- newExports
  texEngine <- newEngine True probeTimeout
  -- Its thread is not run: these backups are made by nobody.
  backups <- newBackupService (silentLogger (const pass)) "rclone" storage
  resets <- newLimiter defaultLimits
  keyFailures <- newLimiter defaultLimits
  pending <- newPendingSignIns
  attempts <- newAttempts
  proofs <- newProofs
  basicSignIns <- newBasicSignIns defaultStretch
  errors <- newErrorRing
  metrics <- newMetrics
  feeds <- newFeedCache
  ceremonies <- newCeremonies
  mcpState <- ephemeralStateCodec
  test Env {storage, version = "wiki-server-test", startedAt, dataDir = "", maxImportSize = 64 * 1024 * 1024, limiter, registrations, sendMail = \_ _ _ -> pure (Left "no mail here"), providerCache, flows, events, exports, texEngine, backups, resets, keyFailures, resetTasks, pending, attempts, proofs, basicSignIns, logger = silentLogger (const pass), errors, metrics, feeds, assistantHosts = [], ceremonies, whatsNew = Nothing, mcpState}
