-- | The rule of the plugins' imports (decision 69 of docs/PLAN.md): a
-- built-in plugin imports the plugins' interface ("Wiki.App.Plugin") and
-- nothing else of the application's inside. Its modules are
-- @Wiki.App.Plugin.\<Name\>@ and the modules under it. They may import the
-- interface, the capabilities made for their own plugin
-- (@Wiki.App.Plugin.Capability.\<Name\>@: today's shape for one plugin,
-- which no other plugin is to come to depend on), their own plugin's
-- modules, wiki-core (@Wiki.Core.*@) and packages that are not the wiki's;
-- not another module of the application, of wiki-api or of the server,
-- another plugin, nor another plugin's capabilities. The modules of the host under
-- @Wiki.App.Plugin@ ('hostModules') are not plugins. The interface imports no plugin, and of the rest of the
-- application only the registry does.
--
-- A plugin's code is moving into a package of its own, @wiki-plugin-\<name\>@
-- (WP5.143 of docs/PLAN.md), whose modules are @Wiki.Plugin.\<Name\>@ and
-- the modules under it. The plugin's modules in the application may import
-- them; another plugin, and the rest of the application but the registry,
-- may not. A plugin package's modules import wiki-core, their own
-- plugin's modules and packages that are not the wiki's, and nothing else
-- of the wiki.
--
-- Two rules over the packages hold that, over every package
-- @cabal.project@ names and every component of each (the maker has a
-- project of its own and is not one of them):
--
-- * Who may depend on whom ('dependencyBreaks'), from the dependencies of
--   every component under every condition: a plugin package depends, of
--   the repository's packages, on wiki-core and itself alone; of the other
--   packages only wiki-app depends on a plugin package (wiki-server reaches
--   the plugins through wiki-app). A module can be imported only from a
--   package depended on, so this rule alone keeps @Wiki.Plugin.*@ out of
--   wiki-core, wiki-api, wiki-server and wiki-smoke, and the application
--   out of a plugin package; their imports need no scan of their own.
--
-- * Where a plugin's modules live: every module a library of a plugin
--   package lists (its main library and each named sub-library), and every
--   source under the library's source directories, is
--   @Wiki.Plugin.\<Name\>@ or under it, with the name the package's own
--   name gives ('pluginName'). The rule for a plugin package's modules
--   ('forbidden') then applies to each. A plugin package's executables,
--   suites and benchmarks (@Main@, @Test.*@) are held by the first rule
--   only.
--
-- The @.cabal@ files are read with Cabal's parser ("Test.Cabal"). The rule
-- of the imports reads the sources' import lines, as fourmolu writes them:
-- one import a line, starting with @import@.
module Test.PluginImports (spec) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Protolude
import System.Directory (doesDirectoryExist, listDirectory)
import Test.Cabal (Component (..), Kind (..), components, dependsOf, isLibrary, parsePackage, projectPackages, readPackage, root, treeCount)
import Test.Hspec

-- | The application's sources, from the package's directory, where the
-- suite runs.
sources :: FilePath
sources = "src"

-- | The modules under @Wiki.App.Plugin@ that are the host's, not a
-- plugin's.
hostModules :: [Text]
hostModules = ["Registry", "Host", "Capability", "External"]

-- | The plugin a module of the application belongs to, if it belongs to
-- one: @Errors@ for @Wiki.App.Plugin.Errors@ and the modules under it.
appPluginOf :: Text -> Maybe Text
appPluginOf name = case T.splitOn "." <$> T.stripPrefix "Wiki.App.Plugin." name of
  Just (plugin : _) | plugin `notElem` hostModules -> Just plugin
  _ -> Nothing

-- | The plugin a module of a plugin package belongs to: @Budget@ for
-- @Wiki.Plugin.Budget@ and the modules under it.
packagePluginOf :: Text -> Maybe Text
packagePluginOf name = case T.splitOn "." <$> T.stripPrefix "Wiki.Plugin." name of
  Just (plugin : _) -> Just plugin
  _ -> Nothing

-- | Whether a module is the plugin's own: the plugin package's
-- @Wiki.Plugin.\<Name\>@ or a module under it.
ofPluginPackage :: Text -> Text -> Bool
ofPluginPackage plugin imported =
  imported == "Wiki.Plugin." <> plugin
    || ("Wiki.Plugin." <> plugin <> ".") `T.isPrefixOf` imported

-- | The imports of a module that the rule forbids it.
forbidden :: Text -> [Text] -> [Text]
forbidden name = filter (not . allowed)
  where
    isPlugin imported = isJust (appPluginOf imported) || isJust (packagePluginOf imported)
    allowed imported = case (appPluginOf name, packagePluginOf name) of
      (Just plugin, _) ->
        imported == "Wiki.App.Plugin"
          || imported == "Wiki.App.Plugin.Capability." <> plugin
          || imported == "Wiki.App.Plugin." <> plugin
          || ("Wiki.App.Plugin." <> plugin <> ".") `T.isPrefixOf` imported
          || ofPluginPackage plugin imported
          || "Wiki.Core." `T.isPrefixOf` imported
          || not ("Wiki." `T.isPrefixOf` imported)
      (_, Just plugin) ->
        ofPluginPackage plugin imported
          || "Wiki.Core." `T.isPrefixOf` imported
          || not ("Wiki." `T.isPrefixOf` imported)
      _
        | name == "Wiki.App.Plugin.Registry" -> True
        | otherwise -> not (isPlugin imported)

-- | The modules a source imports.
importsOf :: Text -> [Text]
importsOf source =
  [ name
  | line <- T.lines source
  , Just rest <- [T.stripPrefix "import " line]
  , name : _ <- [filter (`notElem` ["qualified", "safe", "{-# SOURCE #-}"]) (T.words rest)]
  ]

-- | Every Haskell source under a directory of sources (@src@), given by
-- the module names it holds (@["Wiki"]@, or @[]@ for all of it), with its
-- module's name and its path.
modulesUnder :: FilePath -> [Text] -> IO [(Text, FilePath)]
modulesUnder dir0 parts = do
  let dir = toS (T.intercalate "/" (toS dir0 : parts))
  entries <- sort <$> listDirectory dir
  fmap concat . for entries $ \entry -> do
    let path = dir <> "/" <> entry
    isDir <- doesDirectoryExist path
    case T.stripSuffix ".hs" (toS entry) of
      _ | isDir -> modulesUnder dir0 (parts <> [toS entry])
      Just name -> pure [(T.intercalate "." (parts <> [name]), path)]
      Nothing -> pure []

-- | Whether a package is a plugin package: @wiki-plugin-\<name\>@.
isPluginPackage :: Text -> Bool
isPluginPackage = isJust . pluginName

-- | The plugin a plugin package holds, as its modules name it: @Budget@
-- for @wiki-plugin-budget@. A name of several words, joined by hyphens,
-- gives each word with a capital, joined: @DayList@ for
-- @wiki-plugin-day-list@.
pluginName :: Text -> Maybe Text
pluginName package = case T.stripPrefix "wiki-plugin-" package of
  Just rest | not (T.null rest) -> Just (T.concat (map capital (T.splitOn "-" rest)))
  _ -> Nothing
  where
    capital w = T.toUpper (T.take 1 w) <> T.drop 1 w

-- | The modules of a plugin package that are not its plugin's:
-- neither @Wiki.Plugin.\<Name\>@ nor under it.
outsideNamespace :: Text -> [Text] -> [Text]
outsideNamespace plugin = filter (not . ofPluginPackage plugin)

-- | The dependencies of a package that the first rule forbids it, given
-- the repository's packages. A plugin package may depend, of them, on
-- wiki-core and on itself (its suites depend on its library). wiki-app may
-- depend on the plugin packages; no other package may depend on one.
dependencyBreaks :: [Text] -> Text -> [Text] -> [Text]
dependencyBreaks locals package = filter breaks
  where
    breaks d
      | d `notElem` locals = False
      | isPluginPackage package = d `notElem` ["wiki-core", package]
      | package == "wiki-app" = False
      | otherwise = isPluginPackage d

spec :: Spec
spec = describe "the plugins' imports" $ do
  it "forbid a plugin another module of the application, wiki-api, the server, another plugin and its capabilities" $ do
    forbidden "Wiki.App.Plugin.Errors" ["Protolude", "Wiki.App.Plugin", "Wiki.App.Plugin.Errors.Parts", "Wiki.Core.Markdown.Problems", "Wiki.App.View.Editor", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Other", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.App.Plugins"]
      `shouldBe` ["Wiki.App.View.Editor", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Other", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.App.Plugins"]
    forbidden "Wiki.App.Plugin.Errors.Parts" ["Wiki.App.Plugin.Errors", "Wiki.App.Plugin.Assistant", "Wiki.App.Plugin.Capability.Assistant", "Wiki.App.Plugin.Host"] `shouldBe` ["Wiki.App.Plugin.Assistant", "Wiki.App.Plugin.Capability.Assistant", "Wiki.App.Plugin.Host"]
    forbidden "Wiki.App.Plugin.Assistant.Panel" ["Wiki.App.Plugin.Capability.Assistant", "Wiki.App.Plugin.Capability.Errors"] `shouldBe` ["Wiki.App.Plugin.Capability.Errors"]
    -- A reference to a page is the host's to make: a plugin that could
    -- make one could read any page ("Wiki.App.Plugin"'s @OwnPages@).
    forbidden "Wiki.App.Plugin.Calendar.Brief" ["Wiki.App.Plugin", "Wiki.App.Plugin.Host.Ref"] `shouldBe` ["Wiki.App.Plugin.Host.Ref"]

  it "let a plugin in the application import its own package, and no other plugin's" $ do
    forbidden "Wiki.App.Plugin.Budget" ["Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.Plugin.Budget.Machine", "Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.Rows"]
      `shouldBe` ["Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.Rows"]
    forbidden "Wiki.App.Plugin.Calendar.Brief" ["Wiki.Plugin.Budget.Sums"] `shouldBe` ["Wiki.Plugin.Budget.Sums"]

  it "forbid a plugin package's module the application, wiki-api, the server and another plugin" $
    forbidden "Wiki.Plugin.Budget.Machine" ["Protolude", "Data.Map.Strict", "Wiki.Core.Id", "Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.App.Plugin", "Wiki.App.Plugin.Budget", "Wiki.App.Route", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.BudgetX"]
      `shouldBe` ["Wiki.App.Plugin", "Wiki.App.Plugin.Budget", "Wiki.App.Route", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.BudgetX"]

  it "forbid the interface and the host a plugin, but the registry" $ do
    forbidden "Wiki.App.Plugin" ["Wiki.App.Plugin.Errors", "Wiki.App.Plugin.Registry", "Wiki.App.View.Common", "Wiki.Plugin.Budget.Format"] `shouldBe` ["Wiki.App.Plugin.Errors", "Wiki.Plugin.Budget.Format"]
    forbidden "Wiki.App.View.Editor" ["Wiki.App.Plugin", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Errors", "Wiki.Plugin.Budget.Machine"] `shouldBe` ["Wiki.App.Plugin.Errors", "Wiki.Plugin.Budget.Machine"]
    forbidden "Wiki.App.Plugin.Registry" ["Wiki.App.Plugin.Errors", "Wiki.App.View.Common", "Wiki.Plugin.Budget.Format"] `shouldBe` []
    forbidden "Wiki.App.Plugin.Capability.Assistant" ["Wiki.App.Assistant", "Wiki.App.Plugin.Assistant"] `shouldBe` ["Wiki.App.Plugin.Assistant"]

  it "read a module's imports from its source" $
    importsOf "module A where\n\nimport Data.Text qualified as T\nimport qualified Data.Map as M\nimport Protolude hiding (State)\n-- import Not.This\n"
      `shouldBe` ["Data.Text", "Data.Map", "Protolude"]

  it "read a package's dependencies from its .cabal file, with versions, sub-libraries, conditions and common stanzas" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\ncommon shared\n  build-depends: wiki-api ^>=0.1\n\nlibrary\n  import: shared\n  exposed-modules: Wiki.Plugin.X\n  build-depends:\n      base,\n      -- wiki-smoke, said in a comment\n      text >= 2,\n      wiki-core,\n      wiki-server>=0.1\n\nlibrary inner\n  build-depends: wiki-plugin-z\n\ntest-suite t\n  type: exitcode-stdio-1.0\n  main-is: T.hs\n  build-depends: hspec, wiki-plugin-x, wiki-app:contract\n  if !arch(wasm32)\n    build-depends: wiki-plugin-y\n"
    depends <- either panic (pure . dependsOf) (parsePackage cabal)
    sort depends `shouldBe` sort ["base", "text", "wiki-core", "wiki-api", "wiki-server", "wiki-plugin-z", "hspec", "wiki-plugin-x", "wiki-app", "wiki-plugin-y"]
    let locals = ["wiki-api", "wiki-app", "wiki-core", "wiki-server", "wiki-smoke", "wiki-plugin-x", "wiki-plugin-y", "wiki-plugin-z"]
    sort (dependencyBreaks locals "wiki-plugin-x" depends) `shouldBe` ["wiki-api", "wiki-app", "wiki-plugin-y", "wiki-plugin-z", "wiki-server"]

  it "name a plugin package's plugin from the package's name, and find the modules outside it" $ do
    map pluginName ["wiki-plugin-budget", "wiki-plugin-day-list", "wiki-plugin-", "wiki-core"] `shouldBe` [Just "Budget", Just "DayList", Nothing, Nothing]
    outsideNamespace "Budget" ["Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Helper", "Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.X", "Wiki.Core.Budget"]
      `shouldBe` ["Helper", "Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.X", "Wiki.Core.Budget"]

  it "let only wiki-app depend on a plugin package, and a plugin package only on wiki-core" $ do
    let locals = ["wiki-api", "wiki-app", "wiki-core", "wiki-server", "wiki-smoke", "wiki-plugin-budget", "wiki-plugin-calendar"]
        depends = ["base", "wiki-core", "wiki-api", "wiki-plugin-budget", "wiki-plugin-calendar"]
    dependencyBreaks locals "wiki-app" depends `shouldBe` []
    for_ ["wiki-api", "wiki-core", "wiki-server", "wiki-smoke"] $ \package ->
      (package, dependencyBreaks locals package depends) `shouldBe` (package, ["wiki-plugin-budget", "wiki-plugin-calendar"])
    dependencyBreaks locals "wiki-plugin-budget" depends `shouldBe` ["wiki-api", "wiki-plugin-calendar"]

  it "visit every component of a package, as Cabal counts them" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n  hs-source-dirs: src\n  if !arch(wasm32)\n    other-modules: Wiki.Plugin.X.Native\n\nlibrary inner\n  other-modules: Helper\n  hs-source-dirs: inner\n\nforeign-library f\n  type: native-shared\n  other-modules: F\n\nexecutable e\n  main-is: E.hs\n\ntest-suite t\n  type: exitcode-stdio-1.0\n  main-is: T.hs\n\nbenchmark b\n  type: exitcode-stdio-1.0\n  main-is: B.hs\n"
        stanzas = length [l | l <- T.lines (decodeUtf8 cabal), any (`T.isPrefixOf` l) ["library", "foreign-library ", "executable ", "test-suite ", "benchmark "]]
    description <- either panic pure (parsePackage cabal)
    let visited = components description
    (stanzas, length visited, treeCount description) `shouldBe` (6, 6, 6)
    map (\c -> (c.kind, c.name)) visited `shouldBe` [(MainLibrary, ""), (SubLibrary, "inner"), (ForeignLibrary, "f"), (Executable, "e"), (TestSuite, "t"), (Benchmark, "b")]
    [(c.modules, c.sourceDirs) | c <- visited, isLibrary c.kind] `shouldBe` [(["Wiki.Plugin.X", "Wiki.Plugin.X.Native"], ["src"]), (["Helper"], ["inner"])]

  it "visit every component of every package of the project" $ do
    packages <- projectPackages
    -- The packages are read from cabal.project, so that the next one is
    -- checked too; the six known ones guard against a reading that finds
    -- nothing.
    packages `shouldSatisfy` (\ps -> all (`elem` ps) ["wiki-core", "wiki-plugin-budget", "wiki-api", "wiki-app", "wiki-server", "wiki-smoke"])
    for_ packages $ \package -> do
      description <- readPackage package
      (package, length (components description)) `shouldBe` (package, treeCount description)

  it "hold for every module of the application and of the plugin packages" $ do
    app <- modulesUnder sources ["Wiki"]
    plugins <- filter isPluginPackage <$> projectPackages
    -- The plugin packages are found by looking, so that the next one is
    -- checked too; the budget's guards against a look that finds nothing.
    plugins `shouldSatisfy` elem "wiki-plugin-budget"
    packaged <- for plugins $ \package -> do
      description <- readPackage package
      plugin <- maybe (panic ("no plugin's name in " <> package)) pure (pluginName package)
      -- Every module of each library, listed or only present in one of
      -- its source directories, is its plugin's, so that the rule for a
      -- plugin package's modules applies to each.
      fmap concat . for (filter (\c -> isLibrary c.kind) (components description)) $ \library -> do
        files <- concat <$> for library.sourceDirs (\dir -> modulesUnder (root <> "/" <> toS package <> "/" <> dir) [])
        (package, library.name, outsideNamespace plugin (ordNub (library.modules <> map fst files))) `shouldBe` (package, library.name, [])
        pure files
    let modules = app <> concat packaged
    -- The scan reads the plugins themselves, not an empty directory.
    let expected = ["Wiki.App.Plugin", "Wiki.App.Plugin.Assistant", "Wiki.App.Plugin.Assistant.Agent", "Wiki.App.Plugin.Assistant.Icons", "Wiki.App.Plugin.Assistant.Options", "Wiki.App.Plugin.Assistant.Panel", "Wiki.App.Plugin.Budget", "Wiki.App.Plugin.Calendar", "Wiki.App.Plugin.Calendar.Brief", "Wiki.App.Plugin.Calendar.Brief.Machine", "Wiki.App.Plugin.Calendar.Options", "Wiki.App.Plugin.Capability.Assistant", "Wiki.App.Plugin.Errors", "Wiki.App.Plugin.Host", "Wiki.App.Plugin.Registry", "Wiki.Plugin.Budget.Amount", "Wiki.Plugin.Budget.Format", "Wiki.Plugin.Budget.Machine", "Wiki.Plugin.Budget.Sums"]
    sort [name | (name, _) <- modules, name `elem` expected] `shouldBe` sort expected
    broken <- for modules $ \(name, path) -> do
      source <- decodeUtf8 <$> BS.readFile path
      pure [(name, imported) | imported <- forbidden name (importsOf source)]
    concat broken `shouldBe` []

  it "hold for the dependencies of every package of the project" $ do
    packages <- projectPackages
    for_ packages $ \package -> do
      depends <- dependsOf <$> readPackage package
      (package, dependencyBreaks packages package depends) `shouldBe` (package, [])
      when (isPluginPackage package) $
        (package, depends) `shouldSatisfy` (elem "wiki-core" . snd)
