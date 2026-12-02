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
  , parsePackage
  , readPackage
  , libraryOf
  , dependsOf
  , libraryModules
  , libraryDirs
  )
where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Distribution.ModuleName qualified as ModuleName
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Types.BuildInfo (BuildInfo (..))
import Distribution.Types.CondTree (CondBranch (..), CondTree (..))
import Distribution.Types.Dependency (depPkgName)
import Distribution.Types.GenericPackageDescription (GenericPackageDescription (..))
import Distribution.Types.Library (Library (..))
import Distribution.Types.PackageName (unPackageName)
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

-- | The package's main library, under every condition: the fields of each
-- branch of its @if@ blocks, as a list.
libraryOf :: GenericPackageDescription -> [Library]
libraryOf description = maybe [] nodes (condLibrary description)

-- | The packages a @.cabal@ file depends on, in every component (the
-- libraries, the executables, the test suites, the benchmarks) and under
-- every condition, by name (@wiki-app@ for @wiki-app:contract@), each once.
dependsOf :: GenericPackageDescription -> [Text]
dependsOf description =
  ordNub [toS (unPackageName (depPkgName d)) | ds <- everyComponent, d <- ds]
  where
    everyComponent =
      maybe [] constraintsOf (condLibrary description)
        <> concatMap (constraintsOf . snd) (condSubLibraries description)
        <> concatMap (constraintsOf . snd) (condForeignLibs description)
        <> concatMap (constraintsOf . snd) (condExecutables description)
        <> concatMap (constraintsOf . snd) (condTestSuites description)
        <> concatMap (constraintsOf . snd) (condBenchmarks description)
    constraintsOf = map snd . nodesWith

-- | The modules the main library lists, exposed and other, under every
-- condition.
libraryModules :: GenericPackageDescription -> [Text]
libraryModules description =
  ordNub
    [ T.intercalate "." (map toS (ModuleName.components m))
    | library <- libraryOf description
    , m <- exposedModules library <> otherModules (libBuildInfo library)
    ]

-- | The main library's source directories, under every condition.
libraryDirs :: GenericPackageDescription -> [FilePath]
libraryDirs description =
  ordNub [getSymbolicPath d | library <- libraryOf description, d <- hsSourceDirs (libBuildInfo library)]

-- | The data of every node of a tree of conditions: the component's fields
-- outside any @if@, and those of each branch.
nodes :: CondTree v c a -> [a]
nodes = map fst . nodesWith

-- | The data and the constraints (the dependencies) of every node of a
-- tree of conditions.
nodesWith :: CondTree v c a -> [(a, c)]
nodesWith (CondNode a c branches) =
  (a, c) : concatMap (\(CondBranch _ yes no) -> nodesWith yes <> maybe [] nodesWith no) branches
