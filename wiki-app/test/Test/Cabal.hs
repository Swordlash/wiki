-- | The repository's packages, read with Cabal's own parser of @.cabal@
-- files (Cabal-syntax). "Test.Licence" and "Test.PluginImports" read the
-- packages' licences, dependencies and modules through it. Cabal's parser
-- reads every form cabal accepts: a version bound written against a
-- name (@wiki-api>=0.1@), a sub-library (@wiki-app:contract@), a field
-- under an @if@, a @common@ stanza a component imports. A hand-written
-- reading of the text would miss some of them.
module Test.Cabal
  ( root
  , cabalPackages
  , projectPackages
  , parsePackage
  , readPackage
  , Kind (..)
  , Component (..)
  , components
  , treeCount
  , dependsOf
  , isLibrary
  )
where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Distribution.ModuleName (ModuleName)
import Distribution.ModuleName qualified as ModuleName
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Types.Benchmark (benchmarkBuildInfo)
import Distribution.Types.BuildInfo (BuildInfo (..))
import Distribution.Types.CondTree (CondBranch (..), CondTree (..))
import Distribution.Types.Dependency (Dependency, depPkgName)
import Distribution.Types.Executable (buildInfo)
import Distribution.Types.ForeignLib (foreignLibBuildInfo)
import Distribution.Types.GenericPackageDescription (GenericPackageDescription (..))
import Distribution.Types.GenericPackageDescription.Lens (allCondTrees)
import Distribution.Types.Library (exposedModules, libBuildInfo)
import Distribution.Types.PackageDescription (setupBuildInfo)
import Distribution.Types.PackageName (unPackageName)
import Distribution.Types.SetupBuildInfo (setupDepends)
import Distribution.Types.TestSuite (testBuildInfo)
import Distribution.Types.UnqualComponentName (unUnqualComponentName)
import Distribution.Utils.Path (getSymbolicPath)
import Protolude
import System.Directory (doesFileExist, listDirectory)

-- | The repository's root, from the package's directory, where the suite
-- runs.
root :: FilePath
root = ".."

-- | The directories at the root that hold a package of the same name.
cabalPackages :: IO [Text]
cabalPackages = do
  entries <- sort <$> listDirectory root
  map toS <$> filterM (\d -> doesFileExist (root <> "/" <> d <> "/" <> d <> ".cabal")) entries

-- | The packages @cabal.project@'s @packages:@ field names: the
-- repository's packages that the builds, the tests and the deployment
-- build. The maker (@maker/@) is not among them: it has a project of its
-- own and is no part of the wiki.
projectPackages :: IO [Text]
projectPackages = do
  project <- decodeUtf8 <$> BS.readFile (root <> "/cabal.project")
  pure (packagesField project)
  where
    -- The field's first line and the lines indented under it, each a
    -- directory, until the next line that is not indented.
    packagesField text = case break ("packages:" `T.isPrefixOf`) (T.lines text) of
      (_, fieldLine : rest) ->
        concatMap T.words (T.drop (T.length "packages:") fieldLine : takeWhile indented rest)
      _ -> []
    indented l = " " `T.isPrefixOf` l || T.null l

-- | A package's @.cabal@ file, parsed. A file cabal refuses stops the
-- test with cabal's errors.
readPackage :: Text -> IO GenericPackageDescription
readPackage package = do
  let path = root <> "/" <> toS package <> "/" <> toS package <> ".cabal"
  bytes <- BS.readFile path
  either (\e -> panic (toS path <> ": " <> e)) pure (parsePackage bytes)

-- | The text of a @.cabal@ file, parsed, or cabal's errors.
parsePackage :: ByteString -> Either Text GenericPackageDescription
parsePackage bytes = case snd (runParseResult (parseGenericPackageDescription bytes)) of
  Right description -> Right description
  Left (_, errors) -> Left ("cabal refuses it: " <> show errors)

-- | The kinds of component a package has, one for each kind of stanza.
data Kind = MainLibrary | SubLibrary | ForeignLibrary | Executable | TestSuite | Benchmark
  deriving stock (Eq, Show)

-- | Whether a kind of component is a library: the package's own code,
-- rather than a program, a suite or a benchmark built from it.
isLibrary :: Kind -> Bool
isLibrary kind = kind `elem` [MainLibrary, SubLibrary]

-- | A component of a package, as the parser gives it, with what each
-- branch of its @if@ blocks adds to it: the packages it depends on (by
-- name, @wiki-app@ for @wiki-app:contract@), the modules it lists
-- (exposed and other), and its source directories.
data Component = Component
  { kind :: Kind
  , name :: Text
  , depends :: [Text]
  , modules :: [Text]
  , sourceDirs :: [FilePath]
  }
  deriving stock (Eq, Show)

-- | Every component of a package. This is the one place that lists the
-- kinds of component; 'treeCount', Cabal's own count of them, checks that
-- none is left out.
components :: GenericPackageDescription -> [Component]
components description =
  [component MainLibrary "" exposedModules libBuildInfo t | Just t <- [condLibrary description]]
    <> [component SubLibrary (named n) exposedModules libBuildInfo t | (n, t) <- condSubLibraries description]
    <> [component ForeignLibrary (named n) none foreignLibBuildInfo t | (n, t) <- condForeignLibs description]
    <> [component Executable (named n) none buildInfo t | (n, t) <- condExecutables description]
    <> [component TestSuite (named n) none testBuildInfo t | (n, t) <- condTestSuites description]
    <> [component Benchmark (named n) none benchmarkBuildInfo t | (n, t) <- condBenchmarks description]
  where
    named = toS . unUnqualComponentName
    none = const []

-- | A component from its tree of conditions: the fields of every node, the
-- one outside any @if@ and each branch's.
component :: Kind -> Text -> (a -> [ModuleName]) -> (a -> BuildInfo) -> CondTree v [Dependency] a -> Component
component kind name exposed info tree =
  Component
    { kind
    , name
    , depends = ordNub [dependencyName d | (_, ds) <- nodes, d <- ds]
    , modules = ordNub [dotted m | (a, _) <- nodes, m <- exposed a <> otherModules (info a)]
    , sourceDirs = ordNub [getSymbolicPath d | (a, _) <- nodes, d <- hsSourceDirs (info a)]
    }
  where
    nodes = nodesWith tree
    dotted = T.intercalate "." . map toS . ModuleName.components

-- | How many components the package has, as Cabal's own traversal of
-- every component's tree of conditions ('allCondTrees') counts them.
treeCount :: GenericPackageDescription -> Int
treeCount = length . getConst . allCondTrees (\_ -> Const [()])

-- | The packages a @.cabal@ file depends on, in every component and under
-- every condition, and in its @custom-setup@ stanza, by name, each once.
dependsOf :: GenericPackageDescription -> [Text]
dependsOf description =
  ordNub
    ( concatMap (\c -> c.depends) (components description)
        <> maybe [] (map dependencyName . setupDepends) (setupBuildInfo (packageDescription description))
    )

-- | A dependency's package, by name.
dependencyName :: Dependency -> Text
dependencyName = toS . unPackageName . depPkgName

-- | The data and the constraints (the dependencies) of every node of a
-- tree of conditions: the component's fields outside any @if@, and those
-- of each branch.
nodesWith :: CondTree v c a -> [(a, c)]
nodesWith (CondNode a c branches) =
  (a, c) : concatMap (\(CondBranch _ yes no) -> nodesWith yes <> maybe [] nodesWith no) branches
