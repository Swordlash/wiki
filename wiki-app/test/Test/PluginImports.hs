-- | The rule of the plugins' imports (decision 69 of docs/PLAN.md): a
-- plugin imports the plugins' interface and nothing else of the
-- application's inside.
--
-- The interface is the package @wiki-plugin-api@ ('interfacePackage'). Its
-- modules are "Wiki.Plugin" and the modules under the names
-- 'interfaceParts' gives: @Wiki.Plugin.Capability.\<Name\>@, the
-- capabilities made for one plugin (today's shape, which no other plugin
-- is to come to depend on), and @Wiki.Plugin.Internal.*@, the host's half
-- of the interface (a reference to a page, an open chat, the making of a
-- link), whose constructors no plugin may use. These names are the
-- interface's, so no plugin may be named @Capability@ or @Internal@.
--
-- A plugin's code is in a package of its own, @wiki-plugin-\<name\>@
-- (WP5.143 of docs/PLAN.md), whose modules are @Wiki.Plugin.\<Name\>@ and
-- the modules under it, and, until its surface moves there, in the
-- application, under @Wiki.App.Plugin.\<Name\>@. A plugin's module, in
-- either place, may import the interface ("Wiki.Plugin"), the
-- capabilities made for its own plugin, its own plugin's modules,
-- wiki-core (@Wiki.Core.*@) and packages that are not the wiki's; not
-- @Wiki.Plugin.Internal.*@, another plugin, another plugin's
-- capabilities, nor another module of the application, of wiki-api or of
-- the server. The modules of the host under @Wiki.App.Plugin@
-- ('hostModules') are not a plugin's. The interface's modules import
-- wiki-core, wiki-api and each other, and no plugin; of the rest of the
-- application only the registry imports a plugin.
--
-- Two rules over the packages hold that, over every package
-- @cabal.project@ names and every component of each (the maker has a
-- project of its own and is not one of them):
--
-- * Who may depend on whom ('dependencyBreaks'), from the dependencies of
--   every component under every condition, @build-tool-depends@ included:
--   a plugin package depends, of the repository's packages, on wiki-core,
--   the interface's package and itself alone; the interface's package on
--   wiki-core, wiki-api and itself alone; of the other packages only
--   wiki-app depends on a plugin package (wiki-server reaches the plugins
--   through wiki-app). A module can be imported only from a package
--   depended on, so this rule alone keeps @Wiki.Plugin.\<Name\>.*@ out of
--   wiki-core, wiki-api, wiki-server and wiki-smoke, and the application
--   out of a plugin package and out of the interface; their imports need
--   no scan of their own.
--
-- * Where the modules live: every module a library of a plugin package
--   lists (its main library and each named sub-library, the names it
--   re-exports included), and every source under the library's source
--   directories, is @Wiki.Plugin.\<Name\>@ or under it, with the name the
--   package's own name gives ('pluginName'); every such module of the
--   interface's package is one of the interface's ('isInterface'). The rule
--   of the imports then applies to each. The packages' executables, suites
--   and benchmarks (@Main@, @Test.*@) are held by the first rule only.
--
-- * What a module is reached as ('aliasBreaks'): an import of a name that
--   a re-export or a @mixins:@ renaming gives is an import of the original
--   module. So a plugin package renames no module its own modules may not
--   import, in any component, and no other package gives a name in the
--   interface's or a plugin's namespace to another module.
--
-- The @.cabal@ files and @cabal.project@ are read with Cabal's parser
-- ("Test.Cabal"). The rule of the imports reads the sources' import lines,
-- as fourmolu writes them: one import a line, starting with @import@.
module Test.PluginImports (spec) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Protolude
import System.Directory (doesDirectoryExist, listDirectory)
import Test.Cabal (Component (..), Kind (..), components, dependsOf, isLibrary, packagesOf, parsePackage, projectPackages, readPackage, root, treeCount)
import Test.Hspec

-- | The application's sources, from the package's directory, where the
-- suite runs.
sources :: FilePath
sources = "src"

-- | The package of the plugins' interface. Its name starts as a plugin
-- package's does, and it is not one.
interfacePackage :: Text
interfacePackage = "wiki-plugin-api"

-- | The names under @Wiki.Plugin@ that are the interface's, not a
-- plugin's: @Wiki.Plugin.Capability.*@ and @Wiki.Plugin.Internal.*@.
interfaceParts :: [Text]
interfaceParts = ["Capability", "Internal"]

-- | Whether a module is the interface's: "Wiki.Plugin", or one under a
-- name of 'interfaceParts'.
isInterface :: Text -> Bool
isInterface name = name == "Wiki.Plugin" || any (\part -> name `within` ("Wiki.Plugin." <> part)) interfaceParts

-- | Whether a module is the given one or under it: @Wiki.Plugin.Budget.Sums@
-- is within @Wiki.Plugin.Budget@, @Wiki.Plugin.BudgetX@ is not.
within :: Text -> Text -> Bool
within name prefix = name == prefix || (prefix <> ".") `T.isPrefixOf` name

-- | The modules under @Wiki.App.Plugin@ that are the host's, not a
-- plugin's.
hostModules :: [Text]
hostModules = ["Registry", "Host", "External"]

-- | The plugin a module of the application belongs to, if it belongs to
-- one: @Errors@ for @Wiki.App.Plugin.Errors@ and the modules under it.
appPluginOf :: Text -> Maybe Text
appPluginOf name = case T.splitOn "." <$> T.stripPrefix "Wiki.App.Plugin." name of
  Just (plugin : _) | plugin `notElem` hostModules -> Just plugin
  _ -> Nothing

-- | The plugin a module of a plugin package belongs to: @Budget@ for
-- @Wiki.Plugin.Budget@ and the modules under it. The interface's modules
-- belong to no plugin.
packagePluginOf :: Text -> Maybe Text
packagePluginOf name = case T.splitOn "." <$> T.stripPrefix "Wiki.Plugin." name of
  Just (plugin : _) | plugin `notElem` interfaceParts -> Just plugin
  _ -> Nothing

-- | Whether a module is the plugin's own: the plugin package's
-- @Wiki.Plugin.\<Name\>@ or a module under it.
ofPluginPackage :: Text -> Text -> Bool
ofPluginPackage plugin imported = imported `within` ("Wiki.Plugin." <> plugin)

-- | The imports of a module that the rule forbids it.
forbidden :: Text -> [Text] -> [Text]
forbidden name = filter (not . allowed)
  where
    isPlugin imported = isJust (appPluginOf imported) || isJust (packagePluginOf imported)
    -- What a plugin's module may import, wherever the module is.
    pluginMay plugin imported =
      imported == "Wiki.Plugin"
        || imported == "Wiki.Plugin.Capability." <> plugin
        || ofPluginPackage plugin imported
        || "Wiki.Core." `T.isPrefixOf` imported
        || not ("Wiki." `T.isPrefixOf` imported)
    allowed imported = case (appPluginOf name, packagePluginOf name) of
      (Just plugin, _) -> pluginMay plugin imported || imported `within` ("Wiki.App.Plugin." <> plugin)
      (_, Just plugin) -> pluginMay plugin imported
      _
        | isInterface name ->
            isInterface imported
              || "Wiki.Core." `T.isPrefixOf` imported
              || "Wiki.Api." `T.isPrefixOf` imported
              || not ("Wiki." `T.isPrefixOf` imported)
        | name == "Wiki.App.Plugin.Registry" -> True
        | otherwise -> not (isPlugin imported)

-- | The modules a source imports. A package's name before the module
-- (@import "wiki-app" Wiki.App.Route@) and a pragma (@{-# SOURCE #-}@)
-- are left out, so that the module's name is read.
importsOf :: Text -> [Text]
importsOf source =
  [ name
  | line <- T.lines source
  , Just rest <- [T.stripPrefix "import " line]
  , name : _ <- [filter (\w -> w `notElem` ["qualified", "safe"] && not ("\"" `T.isPrefixOf` w)) (T.words (withoutPragmas rest))]
  ]
  where
    withoutPragmas text = case T.breakOn "{-#" text of
      (outside, pragma)
        | T.null pragma -> text
        | otherwise -> outside <> withoutPragmas (T.drop 3 (snd (T.breakOn "#-}" pragma)))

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

-- | Whether a package is a plugin package: @wiki-plugin-\<name\>@, but
-- the interface's.
isPluginPackage :: Text -> Bool
isPluginPackage = isJust . pluginName

-- | The plugin a plugin package holds, as its modules name it: @Budget@
-- for @wiki-plugin-budget@. A name of several words, joined by hyphens,
-- gives each word with a capital, joined: @DayList@ for
-- @wiki-plugin-day-list@. The interface's package holds no plugin.
pluginName :: Text -> Maybe Text
pluginName package = case T.stripPrefix "wiki-plugin-" package of
  Just rest | package /= interfacePackage, not (T.null rest) -> Just (T.concat (map capital (T.splitOn "-" rest)))
  _ -> Nothing
  where
    capital w = T.toUpper (T.take 1 w) <> T.drop 1 w

-- | Whether a plugin package's name gives its plugin a name of the
-- interface's ('interfaceParts'): its modules would be taken for the
-- interface's.
misnamed :: Text -> Bool
misnamed package = maybe False (`elem` interfaceParts) (pluginName package)

-- | The modules of a library that are not where its package's modules
-- live: for a plugin package, neither @Wiki.Plugin.\<Name\>@ nor under it;
-- for the interface's package, not the interface's.
outsideNamespace :: Text -> [Text] -> [Text]
outsideNamespace package
  | package == interfacePackage = filter (not . isInterface)
  | otherwise = filter (not . ofPluginPackage plugin)
  where
    plugin = fromMaybe (panic ("no plugin's name in " <> package)) (pluginName package)

-- | The modules a package reaches under another name ("Test.Cabal"'s
-- @aliases@: a library's re-export, a @mixins:@ renaming) that the rule
-- of the imports forbids it, as the original and the name. An import of
-- the name is an import of the original, so a rule read off the import
-- lines alone would be got round. In a plugin package, neither module of
-- a renaming may be one the plugin's own modules may not import: the
-- package declares no re-export of, and no mixin over, a host-only module
-- (@Wiki.Plugin.Internal.*@), another plugin's or the application's. In
-- any other package, a name in the interface's namespace or a plugin's is
-- not given to another module: a plugin could import the name.
aliasBreaks :: Text -> [(Text, Text)] -> [(Text, Text)]
aliasBreaks package = filter breaks
  where
    breaks (original, alias) = case pluginName package of
      Just plugin -> not (null (forbidden ("Wiki.Plugin." <> plugin) [original, alias]))
      Nothing -> original /= alias && importable alias
    importable m = isInterface m || isJust (packagePluginOf m) || isJust (appPluginOf m)

-- | The dependencies of a package that the first rule forbids it, given
-- the repository's packages. A plugin package may depend, of them, on
-- wiki-core, the interface and itself (its suites depend on its library);
-- the interface on wiki-core, wiki-api and itself. wiki-app may depend on
-- the plugin packages; no other package may depend on one.
dependencyBreaks :: [Text] -> Text -> [Text] -> [Text]
dependencyBreaks locals package = filter breaks
  where
    breaks d
      | d `notElem` locals = False
      | package == interfacePackage = d `notElem` ["wiki-core", "wiki-api", package]
      | isPluginPackage package = d `notElem` ["wiki-core", interfacePackage, package]
      | package == "wiki-app" = False
      | otherwise = isPluginPackage d

-- | The library modules of the interface's package or of a plugin
-- package: each module its libraries list, and each source under their
-- source directories, with its path. A source directory two libraries
-- share is read once. A module outside the package's namespace fails the
-- test, naming its library.
packageModules :: Text -> IO [(Text, FilePath)]
packageModules package = do
  description <- readPackage package
  files <- fmap concat . for (filter (\c -> isLibrary c.kind) (components description)) $ \library -> do
    files <- concat <$> for library.sourceDirs (\dir -> modulesUnder (root <> "/" <> toS package <> "/" <> dir) [])
    (package, library.name, outsideNamespace package (ordNub (library.modules <> map fst files))) `shouldBe` (package, library.name, [])
    pure files
  pure (ordNub files)

spec :: Spec
spec = describe "the plugins' imports" $ do
  it "forbid a plugin another module of the application, wiki-api, the server, another plugin and its capabilities" $ do
    forbidden "Wiki.App.Plugin.Errors" ["Protolude", "Wiki.Plugin", "Wiki.App.Plugin.Errors.Parts", "Wiki.Core.Markdown.Problems", "Wiki.App.View.Editor", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Other", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.App.Plugins", "Wiki.App.Plugin"]
      `shouldBe` ["Wiki.App.View.Editor", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Other", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.App.Plugins", "Wiki.App.Plugin"]
    forbidden "Wiki.App.Plugin.Errors.Parts" ["Wiki.App.Plugin.Errors", "Wiki.App.Plugin.Assistant", "Wiki.Plugin.Capability.Assistant", "Wiki.App.Plugin.Host"] `shouldBe` ["Wiki.App.Plugin.Assistant", "Wiki.Plugin.Capability.Assistant", "Wiki.App.Plugin.Host"]
    forbidden "Wiki.App.Plugin.Assistant.Panel" ["Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Capability.Errors", "Wiki.Plugin.Capability"] `shouldBe` ["Wiki.Plugin.Capability.Errors", "Wiki.Plugin.Capability"]
    -- A reference to a page is the host's to make: a plugin that could
    -- make one could read any page ("Wiki.Plugin"'s @OwnPages@). An open
    -- chat likewise is the host's.
    forbidden "Wiki.App.Plugin.Calendar.Brief" ["Wiki.Plugin", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant", "Wiki.Plugin.Internal.Link"] `shouldBe` ["Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant", "Wiki.Plugin.Internal.Link"]

  it "let a plugin in the application import its own package, and no other plugin's" $ do
    forbidden "Wiki.App.Plugin.Budget" ["Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.Plugin.Budget.Machine", "Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.Rows"]
      `shouldBe` ["Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.Rows"]
    forbidden "Wiki.App.Plugin.Calendar.Brief" ["Wiki.Plugin.Budget.Sums"] `shouldBe` ["Wiki.Plugin.Budget.Sums"]

  it "forbid a plugin package's module the application, wiki-api, the server, another plugin and the interface's inside" $ do
    forbidden "Wiki.Plugin.Budget.Machine" ["Protolude", "Data.Map.Strict", "Wiki.Core.Id", "Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.App.Plugin", "Wiki.App.Plugin.Budget", "Wiki.App.Route", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.BudgetX"]
      `shouldBe` ["Wiki.App.Plugin", "Wiki.App.Plugin.Budget", "Wiki.App.Route", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.BudgetX"]
    forbidden "Wiki.Plugin.Budget.Surface" ["Wiki.Plugin", "Wiki.Plugin.Capability.Budget", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant"]
      `shouldBe` ["Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant"]

  it "tell the interface's modules from a plugin's" $ do
    map isInterface ["Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget", "Wiki.Plugin.CapabilityX", "Wiki.App.Plugin", "Wiki.Plugins"]
      `shouldBe` [True, True, True, False, False, False, False]
    map packagePluginOf ["Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget.Sums", "Wiki.Plugin.CapabilityX"]
      `shouldBe` [Nothing, Nothing, Nothing, Just "Budget", Just "CapabilityX"]

  it "forbid the interface the application and a plugin" $
    forbidden "Wiki.Plugin" ["Protolude", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Core.Id", "Wiki.Api.Plugins", "Wiki.App.Route", "Wiki.App.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.Server.Api"]
      `shouldBe` ["Wiki.App.Route", "Wiki.App.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.Server.Api"]

  it "forbid the host a plugin, but the registry" $ do
    forbidden "Wiki.App.View.Editor" ["Wiki.Plugin", "Wiki.Plugin.Internal.Ref", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Errors", "Wiki.Plugin.Budget.Machine"] `shouldBe` ["Wiki.App.Plugin.Errors", "Wiki.Plugin.Budget.Machine"]
    forbidden "Wiki.App.Plugin.Registry" ["Wiki.App.Plugin.Errors", "Wiki.App.View.Common", "Wiki.Plugin.Budget.Format"] `shouldBe` []
    forbidden "Wiki.App.Plugin.Host" ["Wiki.Plugin", "Wiki.Plugin.Internal.Ref", "Wiki.App.Plugin.Assistant"] `shouldBe` ["Wiki.App.Plugin.Assistant"]

  it "read a module's imports from its source, with a package's name or a pragma before the module" $
    importsOf "module A where\n\nimport Data.Text qualified as T\nimport qualified Data.Map as M\nimport Protolude hiding (State)\n-- import Not.This\nimport \"wiki-app\" Wiki.App.Route (Route)\nimport qualified \"text\" Data.Text.IO as T\nimport {-# SOURCE #-} Wiki.App.Loop\nimport {-# SOURCE #-} qualified Wiki.App.Other as O\n"
      `shouldBe` ["Data.Text", "Data.Map", "Protolude", "Wiki.App.Route", "Data.Text.IO", "Wiki.App.Loop", "Wiki.App.Other"]

  it "read a package's dependencies from its .cabal file, with versions, sub-libraries, conditions, common stanzas and build tools" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\ncommon shared\n  build-depends: wiki-api ^>=0.1\n\nlibrary\n  import: shared\n  exposed-modules: Wiki.Plugin.X\n  build-depends:\n      base,\n      -- wiki-smoke, said in a comment\n      text >= 2,\n      wiki-core,\n      wiki-server>=0.1\n\nlibrary inner\n  build-depends: wiki-plugin-z\n\ntest-suite t\n  type: exitcode-stdio-1.0\n  main-is: T.hs\n  build-depends: hspec, wiki-plugin-x, wiki-app:contract\n  if !arch(wasm32)\n    build-depends: wiki-plugin-y\n    build-tool-depends: wiki-smoke:wiki-smoke-waits\n"
    depends <- either panic (pure . dependsOf) (parsePackage cabal)
    sort depends `shouldBe` sort ["base", "text", "wiki-core", "wiki-api", "wiki-server", "wiki-plugin-z", "hspec", "wiki-plugin-x", "wiki-app", "wiki-plugin-y", "wiki-smoke"]
    let locals = ["wiki-api", "wiki-app", "wiki-core", "wiki-server", "wiki-smoke", "wiki-plugin-x", "wiki-plugin-y", "wiki-plugin-z"]
    sort (dependencyBreaks locals "wiki-plugin-x" depends) `shouldBe` ["wiki-api", "wiki-app", "wiki-plugin-y", "wiki-plugin-z", "wiki-server", "wiki-smoke"]

  it "read cabal.project's packages past a comment inside the list" $
    packagesOf "-- The packages.\npackages:\n  wiki-core\n-- a comment at the margin\n  wiki-plugin-api\n    -- an indented comment\n  wiki-app\n\njobs: $ncpus\n\npackage wiki-core\n  optimization: False\n"
      `shouldBe` ["wiki-core", "wiki-plugin-api", "wiki-app"]

  it "name a plugin package's plugin from the package's name, and find the modules outside its namespace" $ do
    map pluginName ["wiki-plugin-budget", "wiki-plugin-day-list", "wiki-plugin-", "wiki-core", "wiki-plugin-api"] `shouldBe` [Just "Budget", Just "DayList", Nothing, Nothing, Nothing]
    map misnamed ["wiki-plugin-capability", "wiki-plugin-internal", "wiki-plugin-budget", "wiki-plugin-api"] `shouldBe` [True, True, False, False]
    outsideNamespace "wiki-plugin-budget" ["Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Helper", "Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.X", "Wiki.Core.Budget", "Wiki.Plugin"]
      `shouldBe` ["Helper", "Wiki.Plugin.BudgetX", "Wiki.Plugin.Calendar.X", "Wiki.Core.Budget", "Wiki.Plugin"]
    outsideNamespace "wiki-plugin-api" ["Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget", "Wiki.Plugin.Helpers", "Wiki.App.Plugin"]
      `shouldBe` ["Wiki.Plugin.Budget", "Wiki.Plugin.Helpers", "Wiki.App.Plugin"]

  it "hold a library's re-exported names to its namespace" $ do
    let cabal = "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n  reexported-modules: wiki-core:Wiki.Core.Id as Wiki.Plugin.X.Id, wiki-core:Wiki.Core.Slug as Wiki.Slug\n"
    description <- either panic pure (parsePackage cabal)
    [outsideNamespace "wiki-plugin-x" c.modules | c <- components description] `shouldBe` [["Wiki.Slug"]]

  it "hold the modules a package renames, in a re-export or a mixin, to the rule of the imports" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n  mixins: wiki-plugin-api (Wiki.Plugin.Internal.Ref as Wiki.Plugin.X.Ref) requires (Wiki.Plugin.Capability.Y as Wiki.Plugin.X.Sig)\n\nlibrary inner\n  reexported-modules: wiki-plugin-api:Wiki.Plugin.Internal.Link as Wiki.Plugin.X.Link, wiki-plugin-api:Wiki.Plugin as Wiki.Plugin.X.Api, wiki-core:Wiki.Core.Id as Wiki.Plugin.X.Id\n"
    description <- either panic pure (parsePackage cabal)
    let aliases = concatMap (\c -> c.aliases) (components description)
    aliases
      `shouldBe` [ ("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.X.Ref")
                 , ("Wiki.Plugin.Capability.Y", "Wiki.Plugin.X.Sig")
                 , ("Wiki.Plugin.Internal.Link", "Wiki.Plugin.X.Link")
                 , ("Wiki.Plugin", "Wiki.Plugin.X.Api")
                 , ("Wiki.Core.Id", "Wiki.Plugin.X.Id")
                 ]
    aliasBreaks "wiki-plugin-x" aliases
      `shouldBe` [("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.X.Ref"), ("Wiki.Plugin.Capability.Y", "Wiki.Plugin.X.Sig"), ("Wiki.Plugin.Internal.Link", "Wiki.Plugin.X.Link")]
    aliasBreaks "wiki-plugin-api" [("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Capability.X"), ("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Ref")]
      `shouldBe` [("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Capability.X")]
    aliasBreaks "wiki-app" [("Wiki.Plugin.Internal.Ref", "Wiki.App.Plugin.Budget.Ref"), ("Wiki.Plugin.Internal.Ref", "Wiki.App.Ref")]
      `shouldBe` [("Wiki.Plugin.Internal.Ref", "Wiki.App.Plugin.Budget.Ref")]

  it "let only wiki-app depend on a plugin package, a plugin package only on wiki-core and the interface, and the interface only on wiki-core and wiki-api" $ do
    let locals = ["wiki-api", "wiki-app", "wiki-core", "wiki-server", "wiki-smoke", "wiki-plugin-api", "wiki-plugin-budget", "wiki-plugin-calendar"]
        depends = ["base", "wiki-core", "wiki-api", "wiki-plugin-api", "wiki-plugin-budget", "wiki-plugin-calendar"]
    dependencyBreaks locals "wiki-app" depends `shouldBe` []
    for_ ["wiki-api", "wiki-core", "wiki-server", "wiki-smoke"] $ \package ->
      (package, dependencyBreaks locals package depends) `shouldBe` (package, ["wiki-plugin-budget", "wiki-plugin-calendar"])
    dependencyBreaks locals "wiki-plugin-budget" depends `shouldBe` ["wiki-api", "wiki-plugin-calendar"]
    dependencyBreaks locals "wiki-plugin-api" depends `shouldBe` ["wiki-plugin-budget", "wiki-plugin-calendar"]
    dependencyBreaks locals "wiki-plugin-api" ["wiki-app", "wiki-server"] `shouldBe` ["wiki-app", "wiki-server"]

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
    -- checked too; the known ones guard against a reading that finds
    -- nothing.
    packages `shouldSatisfy` (\ps -> all (`elem` ps) ["wiki-core", "wiki-plugin-api", "wiki-plugin-budget", "wiki-api", "wiki-app", "wiki-server", "wiki-smoke"])
    for_ packages $ \package -> do
      description <- readPackage package
      (package, length (components description)) `shouldBe` (package, treeCount description)

  it "hold for every module of the application, of the interface and of the plugin packages" $ do
    app <- modulesUnder sources ["Wiki"]
    packages <- projectPackages
    let plugins = filter isPluginPackage packages
    -- The plugin packages are found by looking, so that the next one is
    -- checked too; the budget's guards against a look that finds nothing.
    plugins `shouldSatisfy` elem "wiki-plugin-budget"
    packages `shouldSatisfy` elem interfacePackage
    packaged <- for (interfacePackage : plugins) packageModules
    let modules = app <> concat packaged
    -- The scan reads the plugins and the interface themselves, not an
    -- empty directory.
    let expected = ["Wiki.App.Plugin.Assistant", "Wiki.App.Plugin.Assistant.Agent", "Wiki.App.Plugin.Assistant.Icons", "Wiki.App.Plugin.Assistant.Options", "Wiki.App.Plugin.Assistant.Panel", "Wiki.App.Plugin.Budget", "Wiki.App.Plugin.Calendar", "Wiki.App.Plugin.Calendar.Brief", "Wiki.App.Plugin.Calendar.Brief.Machine", "Wiki.App.Plugin.Calendar.Options", "Wiki.App.Plugin.Errors", "Wiki.App.Plugin.Host", "Wiki.App.Plugin.Registry", "Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Assistant", "Wiki.Plugin.Internal.Link", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget.Amount", "Wiki.Plugin.Budget.Format", "Wiki.Plugin.Budget.Machine", "Wiki.Plugin.Budget.Sums"]
    sort [name | (name, _) <- modules, name `elem` expected] `shouldBe` sort expected
    broken <- for modules $ \(name, path) -> do
      source <- decodeUtf8 <$> BS.readFile path
      pure [(name, imported) | imported <- forbidden name (importsOf source)]
    concat broken `shouldBe` []

  it "hold for the dependencies, the renamed modules and the names of every package of the project" $ do
    packages <- projectPackages
    for_ packages $ \package -> do
      depends <- dependsOf <$> readPackage package
      (package, dependencyBreaks packages package depends) `shouldBe` (package, [])
      aliases <- concatMap (\c -> c.aliases) . components <$> readPackage package
      (package, aliasBreaks package aliases) `shouldBe` (package, [])
      (package, misnamed package) `shouldBe` (package, False)
      when (isPluginPackage package || package == interfacePackage) $
        (package, depends) `shouldSatisfy` (elem "wiki-core" . snd)
