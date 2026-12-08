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
-- link), whose constructors no plugin may use. Those are in the
-- sub-library @wiki-plugin-api:host@ ('hostLibrary'). These names are the
-- interface's, so no plugin may be named @Capability@ or @Internal@.
--
-- A plugin's code is in a package of its own, @wiki-plugin-\<name\>@
-- (WP5.143 of docs/PLAN.md), whose modules are @Wiki.Plugin.\<Name\>@ and
-- the modules under it. No plugin is left in the application, but a
-- module under @Wiki.App.Plugin.\<Name\>@ is still taken for a plugin's
-- (see the last paragraph). A plugin's module, in either place, may
-- import the interface ("Wiki.Plugin"), the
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
--   the interface's package and itself alone, and not on the interface's
--   host library ('hostBreaks'); the interface's package on
--   wiki-core, wiki-api and itself alone; of the other packages only
--   wiki-app depends on a plugin package (wiki-server reaches the plugins
--   through wiki-app). A module can be imported only from a package
--   depended on, so this rule alone keeps @Wiki.Plugin.\<Name\>.*@ out of
--   wiki-core, wiki-api, wiki-server and wiki-smoke, and the application
--   out of a plugin package and out of the interface; their imports need
--   no scan of their own. The legacy @build-tools@ field is refused
--   ('legacyTools' of "Test.Cabal"): Cabal resolves its names to packages
--   by rules of its own, which this rule does not follow.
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
-- * No package of the project renames a module of the wiki ('renamesWiki'):
--   in no component of any package does a @mixins:@ renaming (of the
--   modules a package provides or of those it requires) or a
--   @reexported-modules@ entry take a @Wiki.*@ module or give a @Wiki.*@
--   name. An import of a renamed module would name the module by another
--   name, and the rule of the imports, which reads the names, could be got
--   round. So the name an import gives is always the module's own. No
--   package uses either field today.
--
-- The @.cabal@ files and @cabal.project@ are read with Cabal's parser
-- ("Test.Cabal"). The rule of the imports reads the sources' import lines,
-- as fourmolu writes them: one import a line, starting with @import@ and
-- the module's name ('importsOf'). An import line the check cannot read
-- fails the test, with its file and line.
--
-- For a plugin package the compiler keeps @Wiki.Plugin.Internal.*@ out:
-- the package does not list the host library, so GHC hides its modules.
-- Every built-in plugin (the budget, the calendar, the errors and the
-- assistant) is such a package whole, its surface included, so the
-- packages and the compiler keep the boundary. The scan of wiki-app's
-- imports remains as a guard against a plugin's module returning to
-- wiki-app: a module under @Wiki.App.Plugin.\<Name\>@ (but the host's,
-- 'hostModules') is held to the rule of a plugin's imports, and the rest
-- of the application but the registry may not import it. The scan does
-- not refuse such a module outright.
module Test.PluginImports (spec) where

import Data.ByteString qualified as BS
import Data.Char (isAsciiUpper)
import Data.Text qualified as T
import Protolude
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (normalise, (</>))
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

-- | The interface's sub-library that holds the host's half of the
-- interface, @Wiki.Plugin.Internal.*@: @wiki-plugin-api:host@. wiki-app
-- lists it; a plugin package does not ('hostBreaks'), so GHC hides those
-- modules from a plugin's code.
hostLibrary :: Text
hostLibrary = "host"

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

-- | The plugin a module of the application would belong to: @Assistant@
-- for a module named @Wiki.App.Plugin.Assistant@ and the modules under
-- it. No plugin is in the application today; the name is an example.
appPluginOf :: Text -> Maybe Text
appPluginOf name = case T.splitOn "." <$> T.stripPrefix "Wiki.App.Plugin." name of
  Just (plugin : _) | plugin `notElem` hostModules -> Just plugin
  _ -> Nothing

-- | Whether a module of the application is under a name of the
-- interface's: @Wiki.App.Plugin.Internal@, @Wiki.App.Plugin.Capability@
-- or a module under either. A plugin in the application is never named
-- @Internal@ or @Capability@, as a plugin package is not ('misnamed').
misnamedModule :: Text -> Bool
misnamedModule name = case T.splitOn "." <$> T.stripPrefix "Wiki.App.Plugin." name of
  Just (part : _) -> part `elem` interfaceParts
  _ -> False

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
    -- What a plugin's module may import, wherever the module is. A
    -- module under a name of the interface's ('misnamedModule') has no
    -- package and no capability of its own: as its own it would import
    -- the interface's inside, or every capability.
    pluginMay plugin imported =
      imported == "Wiki.Plugin"
        || (plugin `notElem` interfaceParts && (imported == "Wiki.Plugin.Capability." <> plugin || ofPluginPackage plugin imported))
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

-- | The imports of a source: for each line whose first word, after any
-- spaces, is @import@ or starts with @import@ and a character that cannot
-- go on a name (@import{- x -}@), the module's name (@Right@), or the
-- line's number and text (@Left@) when the check cannot read the name.
-- The lines are found loosely and read strictly. After @import@ and an
-- optional @qualified@, the next word must be a module's name
-- ('isModuleName'). Anything else there (a comment, a package's name in
-- quotes, a pragma, the name on the next line) is an import this check
-- cannot read, and fails the test: this is no parser of Haskell, and an
-- import it read wrongly could get round the rule. The repository's
-- sources use neither package-qualified imports nor @{-# SOURCE #-}@.
importsOf :: Text -> [Either (Int, Text) Text]
importsOf source =
  [ maybe (Left (number, line)) Right (moduleOf (T.words rest))
  | (number, line) <- zip [1 ..] (T.lines source)
  , Just rest <- [T.stripPrefix "import" (T.stripStart line)]
  , maybe True (not . identifier . fst) (T.uncons rest)
  ]
  where
    identifier c = isAlphaNum c || c `elem` ['_', '\'']
    moduleOf = \case
      "qualified" : name : _ | isModuleName name -> Just name
      name : _ | isModuleName name -> Just name
      _ -> Nothing

-- | Whether a word is a module's name: words that start with a capital
-- letter and hold letters, digits, @_@ and @'@, joined by dots.
isModuleName :: Text -> Bool
isModuleName = all part . T.splitOn "."
  where
    part p = case T.uncons p of
      Just (c, cs) -> isAsciiUpper c && T.all (\x -> isAscii x && (isAlphaNum x || x `elem` ['_', '\''])) cs
      Nothing -> False

-- | Every Haskell source under a directory of sources (@src@), given by
-- the module names it holds (@["Wiki"]@, or @[]@ for all of it), with its
-- module's name and its path. Only a directory and a file whose name can
-- be part of a module's name are read, as Cabal finds a module: the
-- package's directory, a library's default source directory, holds
-- @test/@ and @dist-newstyle/@, which hold none of the library's modules.
modulesUnder :: FilePath -> [Text] -> IO [(Text, FilePath)]
modulesUnder dir0 parts = do
  let dir = normalise (foldl (</>) dir0 (map toS parts))
  entries <- sort <$> listDirectory dir
  fmap concat . for entries $ \entry -> do
    let path = dir </> entry
    isDir <- doesDirectoryExist path
    case T.stripSuffix ".hs" (toS entry) of
      _ | isDir -> if isModuleName (toS entry) then modulesUnder dir0 (parts <> [toS entry]) else pure []
      Just name | isModuleName name -> pure [(T.intercalate "." (parts <> [name]), path)]
      _ -> pure []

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

-- | The renamings and re-exports of a component ("Test.Cabal"'s
-- @aliases@, as the original module and the name) that take or give a
-- @Wiki.*@ module: all of them are refused, in every package. A rule that
-- followed a name back to its module would have to know every way Cabal
-- gives a module another name, in every package; refusing the renaming
-- keeps each import's name the module's own, which the rule of the
-- imports reads.
renamesWiki :: [(Text, Text)] -> [(Text, Text)]
renamesWiki = filter (\(original, alias) -> wiki original || wiki alias)
  where
    wiki m = "Wiki." `T.isPrefixOf` m

-- | The components of a package that use the legacy @build-tools@ field,
-- by name, with the programs it names: each is refused. Use
-- @build-tool-depends@.
legacyToolsOf :: [Component] -> [(Text, [Text])]
legacyToolsOf cs = [(c.name, c.legacyTools) | c <- cs, not (null c.legacyTools)]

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

-- | The components of a package that depend on the interface's host
-- library ('hostLibrary'), by name (@""@ for the main library), when the
-- package is a plugin package: each is refused. Cabal's parser reads
-- @wiki-plugin-api:host@ and @wiki-plugin-api:{wiki-plugin-api, host}@
-- alike ("Test.Cabal"'s @subLibraries@).
hostBreaks :: Text -> [Component] -> [Text]
hostBreaks package cs
  | isPluginPackage package = [c.name | c <- cs, (interfacePackage, hostLibrary) `elem` c.subLibraries]
  | otherwise = []

-- | The library modules of the interface's package or of a plugin
-- package: each module its libraries list, and each source under their
-- source directories (the package's directory when a library gives none),
-- with its path. A source directory two libraries share is read once:
-- "Test.Cabal" spells each directory one way. A module outside the
-- package's namespace fails the test, naming its library, and so does a
-- module the library lists whose source the scan did not find (its
-- imports would not be read).
packageModules :: Text -> IO [(Text, FilePath)]
packageModules package = do
  description <- readPackage package
  files <- fmap concat . for (filter (\c -> isLibrary c.kind) (components description)) $ \library -> do
    files <- concat <$> for library.sourceDirs (\dir -> modulesUnder (root </> toS package </> dir) [])
    (package, library.name, outsideNamespace package (ordNub (library.modules <> map fst files))) `shouldBe` (package, library.name, [])
    let reexported = map snd library.aliases
        unfound = [m | m <- library.modules, m `notElem` reexported, m `notElem` map fst files]
    (package, library.name, unfound) `shouldBe` (package, library.name, [])
    pure files
  pure (ordNub files)

spec :: Spec
spec = describe "the plugins' imports" $ do
  it "forbid a plugin another module of the application, wiki-api, the server, another plugin and its capabilities" $ do
    forbidden "Wiki.App.Plugin.Assistant" ["Protolude", "Wiki.Plugin", "Wiki.App.Plugin.Assistant.Parts", "Wiki.Core.Markdown.Problems", "Wiki.App.View.Editor", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Other", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.App.Plugins", "Wiki.App.Plugin"]
      `shouldBe` ["Wiki.App.View.Editor", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Other", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.App.Plugins", "Wiki.App.Plugin"]
    forbidden "Wiki.App.Plugin.Assistant.Parts" ["Wiki.App.Plugin.Assistant", "Wiki.App.Plugin.Other", "Wiki.Plugin.Capability.Budget", "Wiki.App.Plugin.Host"] `shouldBe` ["Wiki.App.Plugin.Other", "Wiki.Plugin.Capability.Budget", "Wiki.App.Plugin.Host"]
    forbidden "Wiki.App.Plugin.Assistant.Panel" ["Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Capability.Errors", "Wiki.Plugin.Capability"] `shouldBe` ["Wiki.Plugin.Capability.Errors", "Wiki.Plugin.Capability"]
    -- A reference to a page is the host's to make: a plugin that could
    -- make one could read any page ("Wiki.Plugin"'s @OwnPages@). An open
    -- chat likewise is the host's.
    forbidden "Wiki.App.Plugin.Assistant.Panel" ["Wiki.Plugin", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant", "Wiki.Plugin.Internal.Link"] `shouldBe` ["Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant", "Wiki.Plugin.Internal.Link"]

  it "let a plugin in the application import its own package, and no other plugin's" $ do
    forbidden "Wiki.App.Plugin.Assistant" ["Wiki.Plugin.Assistant", "Wiki.Plugin.Assistant.Parts", "Wiki.Plugin.Assistant.Machine", "Wiki.Plugin.AssistantX", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.Errors.Surface"]
      `shouldBe` ["Wiki.Plugin.AssistantX", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.Errors.Surface"]
    forbidden "Wiki.App.Plugin.Assistant.Panel" ["Wiki.Plugin.Budget.Sums"] `shouldBe` ["Wiki.Plugin.Budget.Sums"]

  it "forbid a plugin package's module the application, wiki-api, the server, another plugin and the interface's inside" $ do
    forbidden "Wiki.Plugin.Budget.Machine" ["Protolude", "Data.Map.Strict", "Wiki.Core.Id", "Wiki.Plugin.Budget", "Wiki.Plugin.Budget.Format", "Wiki.App.Plugin", "Wiki.App.Plugin.Assistant", "Wiki.App.Route", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.BudgetX"]
      `shouldBe` ["Wiki.App.Plugin", "Wiki.App.Plugin.Assistant", "Wiki.App.Route", "Wiki.Api.Types", "Wiki.Server.Api", "Wiki.Plugin.Calendar.Rows", "Wiki.Plugin.BudgetX"]
    forbidden "Wiki.Plugin.Budget.Surface" ["Wiki.Plugin", "Wiki.Plugin.Capability.Budget", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant"]
      `shouldBe` ["Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Internal.Assistant"]

  it "tell the interface's modules from a plugin's" $ do
    map isInterface ["Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget", "Wiki.Plugin.CapabilityX", "Wiki.App.Plugin", "Wiki.Plugins"]
      `shouldBe` [True, True, True, False, False, False, False]
    map packagePluginOf ["Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget.Sums", "Wiki.Plugin.CapabilityX"]
      `shouldBe` [Nothing, Nothing, Nothing, Just "Budget", Just "CapabilityX"]

  it "forbid the interface the application and a plugin" $
    forbidden "Wiki.Plugin" ["Protolude", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Ref", "Wiki.Core.Id", "Wiki.Api.Plugins", "Wiki.App.Route", "Wiki.App.Plugin.Assistant", "Wiki.Plugin.Budget.Format", "Wiki.Server.Api"]
      `shouldBe` ["Wiki.App.Route", "Wiki.App.Plugin.Assistant", "Wiki.Plugin.Budget.Format", "Wiki.Server.Api"]

  it "forbid the host a plugin, but the registry" $ do
    forbidden "Wiki.App.View.Editor" ["Wiki.Plugin", "Wiki.Plugin.Internal.Ref", "Wiki.App.Plugin.Registry", "Wiki.App.Plugin.Assistant", "Wiki.Plugin.Budget.Machine"] `shouldBe` ["Wiki.App.Plugin.Assistant", "Wiki.Plugin.Budget.Machine"]
    forbidden "Wiki.App.Plugin.Registry" ["Wiki.App.Plugin.Assistant", "Wiki.App.View.Common", "Wiki.Plugin.Budget.Format"] `shouldBe` []
    forbidden "Wiki.App.Plugin.Host" ["Wiki.Plugin", "Wiki.Plugin.Internal.Ref", "Wiki.App.Plugin.Assistant"] `shouldBe` ["Wiki.App.Plugin.Assistant"]

  it "read a module's imports from its source, and report an import it cannot read" $ do
    importsOf "module A where\n\nimport Data.Text qualified as T\nimport qualified Data.Map as M\nimport Protolude hiding (State)\nimport Data.Char' (ord)\n-- import Not.This\nimportant :: Int\nimport\tWiki.Core.Id\n"
      `shouldBe` [Right "Data.Text", Right "Data.Map", Right "Protolude", Right "Data.Char'", Right "Wiki.Core.Id"]
    -- The case of the third review of #426: a comment before the module's
    -- name was read as the name, and the import passed.
    importsOf "module A where\n\nimport {- x -} Wiki.Plugin.Internal.Ref\nimport\n  Wiki.Plugin.Internal.Link\nimport \"wiki-app\" Wiki.App.Route\nimport {-# SOURCE #-} Wiki.App.Loop\nimport qualified {- x -} Wiki.App.Other\nimport Wiki.App.Route(Route)\n"
      `shouldBe` [ Left (3, "import {- x -} Wiki.Plugin.Internal.Ref")
                 , Left (4, "import")
                 , Left (6, "import \"wiki-app\" Wiki.App.Route")
                 , Left (7, "import {-# SOURCE #-} Wiki.App.Loop")
                 , Left (8, "import qualified {- x -} Wiki.App.Other")
                 , Left (9, "import Wiki.App.Route(Route)")
                 ]
    -- The case of the fourth review of #426: a comment right after the
    -- word, with no space, hid the line from the check.
    importsOf "module A where\n\nimport{- x -} Wiki.Plugin.Internal.Ref\n  import{-x-}Wiki.Plugin.Internal.Link\n  import Data.Text\nimportSummary :: [Text]\nimport_x = 1\nimport'd = 2\nimport\"wiki-app\" Wiki.App.Route\n"
      `shouldBe` [ Left (3, "import{- x -} Wiki.Plugin.Internal.Ref")
                 , Left (4, "  import{-x-}Wiki.Plugin.Internal.Link")
                 , Right "Data.Text"
                 , Left (9, "import\"wiki-app\" Wiki.App.Route")
                 ]
    map isModuleName ["Wiki.Plugin", "A", "Data.Char'", "Wiki.App_X.Y2", "{-", "wiki.App", "Wiki..App", "Wiki.", "\"text\"", "Wiki.App.Route(Route)"]
      `shouldBe` [True, True, True, True, False, False, False, False, False, False]

  it "refuse a plugin in the application under a name of the interface's" $ do
    map misnamedModule ["Wiki.App.Plugin.Internal", "Wiki.App.Plugin.Internal.Ref", "Wiki.App.Plugin.Capability.Budget", "Wiki.App.Plugin.Assistant", "Wiki.App.Plugin.InternalX", "Wiki.App.Plugin", "Wiki.Plugin.Internal.Ref"]
      `shouldBe` [True, True, True, False, False, False, False]
    -- Taken for a plugin named Internal or Capability, such a module could
    -- import the interface's inside, or every capability, as its own.
    forbidden "Wiki.App.Plugin.Internal.X" ["Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Capability.Assistant"] `shouldBe` ["Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Capability.Assistant"]
    forbidden "Wiki.App.Plugin.Capability.X" ["Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Capability.Budget"] `shouldBe` ["Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Capability.Budget"]

  it "read a package's dependencies from its .cabal file, with versions, sub-libraries, conditions, common stanzas and build tools" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\ncommon shared\n  build-depends: wiki-api ^>=0.1\n\nlibrary\n  import: shared\n  exposed-modules: Wiki.Plugin.X\n  build-depends:\n      base,\n      -- wiki-smoke, said in a comment\n      text >= 2,\n      wiki-core,\n      wiki-server>=0.1\n\nlibrary inner\n  build-depends: wiki-plugin-z\n\ntest-suite t\n  type: exitcode-stdio-1.0\n  main-is: T.hs\n  build-depends: hspec, wiki-plugin-x, wiki-app:contract\n  if !arch(wasm32)\n    build-depends: wiki-plugin-y\n    build-tool-depends: wiki-smoke:wiki-smoke-waits\n"
    depends <- either panic (pure . dependsOf) (parsePackage cabal)
    sort depends `shouldBe` sort ["base", "text", "wiki-core", "wiki-api", "wiki-server", "wiki-plugin-z", "hspec", "wiki-plugin-x", "wiki-app", "wiki-plugin-y", "wiki-smoke"]
    let locals = ["wiki-api", "wiki-app", "wiki-core", "wiki-server", "wiki-smoke", "wiki-plugin-x", "wiki-plugin-y", "wiki-plugin-z"]
    sort (dependencyBreaks locals "wiki-plugin-x" depends) `shouldBe` ["wiki-api", "wiki-app", "wiki-plugin-y", "wiki-plugin-z", "wiki-server", "wiki-smoke"]

  it "refuse a plugin package the interface's host library, in either spelling and in any component" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n  build-depends: base, wiki-plugin-api:host\n\nlibrary inner\n  build-depends: wiki-plugin-api, wiki-app:contract\n\ntest-suite t\n  type: exitcode-stdio-1.0\n  main-is: T.hs\n  if !arch(wasm32)\n    build-depends: wiki-plugin-api:{wiki-plugin-api, host}\n"
    description <- either panic pure (parsePackage cabal)
    let visited = components description
    [(c.name, c.subLibraries) | c <- visited]
      `shouldBe` [("", [("wiki-plugin-api", "host")]), ("inner", [("wiki-app", "contract")]), ("t", [("wiki-plugin-api", "host")])]
    hostBreaks "wiki-plugin-x" visited `shouldBe` ["", "t"]
    -- The interface's main library alone, or another package's
    -- sub-library, passes; so does the host library in a package that is
    -- not a plugin's.
    hostBreaks "wiki-plugin-x" [c | c <- visited, c.name == "inner"] `shouldBe` []
    hostBreaks "wiki-app" visited `shouldBe` []

  it "refuse the legacy build-tools field, and read no package from it" $ do
    -- Cabal reads the field up to cabal-version 2.4 and refuses it from
    -- 3.0 on.
    let cabal = "cabal-version: 2.4\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n  build-tools: wiki-server, happy\n  build-tool-depends: wiki-smoke:wiki-smoke-waits\n"
    description <- either panic pure (parsePackage cabal)
    legacyToolsOf (components description) `shouldBe` [("", ["wiki-server", "happy"])]
    dependsOf description `shouldBe` ["wiki-smoke"]
    parsePackage ("cabal-version: 3.0" <> BS.drop (BS.length "cabal-version: 2.4") cabal) `shouldSatisfy` isLeft

  it "take a library's source directories as Cabal does: the package's directory by default, each spelt one way" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n\nlibrary a\n  hs-source-dirs: ./src/\n\nlibrary b\n  hs-source-dirs: src, src/, ./lib\n\nlibrary c\n  if !arch(wasm32)\n    hs-source-dirs: native\n"
    description <- either panic pure (parsePackage cabal)
    [(c.name, c.sourceDirs) | c <- components description] `shouldBe` [("", ["."]), ("a", ["src"]), ("b", ["src", "lib"]), ("c", [".", "native"])]
    -- The scan of a directory reads only what can hold a module: in the
    -- package's directory, neither src/ nor test/. Two spellings of one
    -- directory give the same paths.
    modulesUnder (root </> "wiki-plugin-budget") [] `shouldReturn` []
    budget <- modulesUnder (root </> "wiki-plugin-budget" </> "src") []
    budget `shouldSatisfy` elem "Wiki.Plugin.Budget.Machine" . map fst
    modulesUnder (root </> "wiki-plugin-budget" </> "./src/") [] `shouldReturn` budget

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

  it "refuse every renaming or re-export of a module of the wiki, in a re-export or a mixin" $ do
    let cabal =
          "cabal-version: 3.0\nname: wiki-plugin-x\nversion: 0.1\n\nlibrary\n  exposed-modules: Wiki.Plugin.X\n  mixins: wiki-plugin-api (Wiki.Plugin.Internal.Ref as Wiki.Plugin.X.Ref) requires (Wiki.Plugin.Capability.Y as Wiki.Plugin.X.Sig), text (Data.Text as T)\n\nlibrary inner\n  reexported-modules: wiki-plugin-api:Wiki.Plugin.Internal.Link as Wiki.Plugin.X.Link, wiki-core:Wiki.Core.Id, text:Data.Text as Wiki.Text, containers:Data.Map as M\n"
    description <- either panic pure (parsePackage cabal)
    let aliases = concatMap (\c -> c.aliases) (components description)
    aliases
      `shouldBe` [ ("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.X.Ref")
                 , ("Wiki.Plugin.Capability.Y", "Wiki.Plugin.X.Sig")
                 , ("Data.Text", "T")
                 , ("Wiki.Plugin.Internal.Link", "Wiki.Plugin.X.Link")
                 , ("Wiki.Core.Id", "Wiki.Core.Id")
                 , ("Data.Text", "Wiki.Text")
                 , ("Data.Map", "M")
                 ]
    renamesWiki aliases
      `shouldBe` [ ("Wiki.Plugin.Internal.Ref", "Wiki.Plugin.X.Ref")
                 , ("Wiki.Plugin.Capability.Y", "Wiki.Plugin.X.Sig")
                 , ("Wiki.Plugin.Internal.Link", "Wiki.Plugin.X.Link")
                 , ("Wiki.Core.Id", "Wiki.Core.Id")
                 , ("Data.Text", "Wiki.Text")
                 ]
    -- The case of the second review of #426: wiki-app renaming the host's
    -- module to a name outside the plugins' namespaces.
    renamesWiki [("Wiki.Plugin.Internal.Ref", "Wiki.Core.PluginRef")] `shouldBe` [("Wiki.Plugin.Internal.Ref", "Wiki.Core.PluginRef")]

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
    packages `shouldSatisfy` (\ps -> all (`elem` ps) ["wiki-core", "wiki-plugin-api", "wiki-plugin-budget", "wiki-plugin-calendar", "wiki-plugin-errors", "wiki-plugin-assistant", "wiki-api", "wiki-app", "wiki-server", "wiki-smoke"])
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
    -- No plugin's module is in the application any more: of wiki-app's,
    -- the host's are expected.
    let expected = ["Wiki.App.Plugin.Host", "Wiki.App.Plugin.Registry", "Wiki.Plugin", "Wiki.Plugin.Capability.Assistant", "Wiki.Plugin.Internal.Assistant", "Wiki.Plugin.Internal.Link", "Wiki.Plugin.Internal.Ref", "Wiki.Plugin.Budget.Amount", "Wiki.Plugin.Budget.Format", "Wiki.Plugin.Budget.Machine", "Wiki.Plugin.Budget.Sums", "Wiki.Plugin.Budget.Surface", "Wiki.Plugin.Calendar.Brief", "Wiki.Plugin.Calendar.Brief.Machine", "Wiki.Plugin.Calendar.Island", "Wiki.Plugin.Calendar.Options", "Wiki.Plugin.Calendar.Surface", "Wiki.Plugin.Errors.Surface", "Wiki.Plugin.Assistant.Agent", "Wiki.Plugin.Assistant.Icons", "Wiki.Plugin.Assistant.Options", "Wiki.Plugin.Assistant.Panel", "Wiki.Plugin.Assistant.Settings", "Wiki.Plugin.Assistant.Surface"]
    sort [name | (name, _) <- modules, name `elem` expected] `shouldBe` sort expected
    filter misnamedModule (map fst modules) `shouldBe` []
    scanned <- for modules $ \(name, path) -> do
      source <- decodeUtf8 <$> BS.readFile path
      pure (name, path, importsOf source)
    -- An import this check cannot read, with its file and line.
    [(path, number, line) | (_, path, imports) <- scanned, Left (number, line) <- imports] `shouldBe` []
    [(name, imported) | (name, _, imports) <- scanned, imported <- forbidden name (rights imports)] `shouldBe` []

  it "hold for the dependencies, the renamed modules and the names of every package of the project" $ do
    packages <- projectPackages
    for_ packages $ \package -> do
      depends <- dependsOf <$> readPackage package
      (package, dependencyBreaks packages package depends) `shouldBe` (package, [])
      aliases <- concatMap (\c -> c.aliases) . components <$> readPackage package
      (package, renamesWiki aliases) `shouldBe` (package, [])
      (package, misnamed package) `shouldBe` (package, False)
      legacy <- legacyToolsOf . components <$> readPackage package
      (package, legacy) `shouldBe` (package, [])
      host <- hostBreaks package . components <$> readPackage package
      (package, host) `shouldBe` (package, [])
      when (isPluginPackage package || package == interfacePackage) $
        (package, depends) `shouldSatisfy` (elem "wiki-core" . snd)
    -- wiki-app's library lists the host library: the reading of
    -- sub-libraries finds it where it is.
    app <- components <$> readPackage "wiki-app"
    [c.name | c <- app, (interfacePackage, hostLibrary) `elem` c.subLibraries] `shouldSatisfy` elem ""
