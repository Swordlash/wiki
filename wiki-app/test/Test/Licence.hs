-- | The repository's licence as its packages declare it (WP5.1 of
-- docs/PLAN.md): every package's @.cabal@ file says @license: MIT@ and
-- names its licence file, and that file is the repository's @LICENSE@,
-- word for word. Each package carries a copy rather than pointing at the
-- root one, because cabal refuses a @license-file@ outside the package
-- (@cabal check@: "parent directory segment"), so the copies could drift
-- from the root without this. The @.cabal@ files are read with Cabal's
-- parser ("Test.Cabal").
module Test.Licence (spec) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Distribution.PackageDescription (licenseFiles, packageDescription)
import Distribution.Pretty (prettyShow)
import Distribution.Types.PackageDescription (license)
import Distribution.Utils.Path (getSymbolicPath)
import Protolude
import Test.Cabal (cabalPackages, readPackage, root)
import Test.Hspec

spec :: Spec
spec = describe "licence" $ do
  it "is the MIT licence, with the owner's copyright" $ do
    licence <- decodeUtf8 <$> BS.readFile (root <> "/LICENSE")
    T.lines licence `shouldSatisfy` (\ls -> take 1 ls == ["MIT License"])
    licence `shouldSatisfy` T.isInfixOf "Copyright (c) 2026 Mateusz Goślinowski\n"
    licence `shouldSatisfy` T.isInfixOf "THE SOFTWARE IS PROVIDED \"AS IS\""

  it "is found in every package of the repository" $ do
    packages <- cabalPackages
    -- Found by looking, so that a fifth package is checked too; the four
    -- known ones guard against a look that finds nothing.
    packages `shouldSatisfy` (\ps -> all (`elem` ps) ["wiki-api", "wiki-app", "wiki-core", "wiki-server"])

  it "is declared, and shipped word for word, by every package" $ do
    licence <- BS.readFile (root <> "/LICENSE")
    packages <- cabalPackages
    for_ packages $ \package -> do
      description <- packageDescription <$> readPackage package
      (package, prettyShow (license description)) `shouldBe` (package, "MIT")
      (package, map getSymbolicPath (licenseFiles description)) `shouldBe` (package, ["LICENSE"])
      copy <- BS.readFile (root <> "/" <> toS package <> "/LICENSE")
      (package, copy == licence) `shouldBe` (package, True)
