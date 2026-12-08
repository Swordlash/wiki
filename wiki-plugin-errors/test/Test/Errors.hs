-- | The errors of formulas and diagrams ("Wiki.Plugin.Errors.Surface"):
-- the problems the plugin gives for the islands that failed to draw are
-- the ones the editor marked before the plugins
-- ('Wiki.Core.Markdown.Problems.allProblems'). That the editor gets them
-- through the registry while the plugin is on is checked in wiki-app-test's
-- "Test.Plugins", which has the registry.
module Test.Errors (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Protolude
import Test.Hspec
import Test.QuickCheck
import Wiki.Core.Markdown.Problems (Checked (..), allProblems, checkText)
import Wiki.Core.Markdown.Render (IslandKey (..))
import Wiki.Core.PageKind (PageKind (..))
import Wiki.Plugin (Drawn (..), Manifest (..), Plugin (..), PluginId (..))
import Wiki.Plugin.Errors.Surface (errors, islandFailures)

-- | What a text's islands look like to the editor: the text checked, and
-- the failures given.
drawnOf :: Text -> Map IslandKey Text -> (Checked, Drawn)
drawnOf text failures =
  let checked = checkText Document text
   in (checked, Drawn {text, islands = checked.islands, failures})

-- | A page of formulas, diagrams, pictures and the parser's own problems,
-- in any order.
page :: Gen Text
page = T.intercalate "\n\n" <$> listOf (elements blocks)
  where
    blocks =
      [ "# Title"
      , "Text with $x^2$ and $y_$ inline."
      , "$$\n\\frac{1}{2\n$$"
      , "```mermaid\ngraph TD\nA-->B\n```"
      , "```mermaid\nnot a diagram\n```"
      , "```tikz\n\\draw (0,0) -- (1,1);\n```"
      , "[[!spoiler]]{a}(A)"
      , "> [!TIP]Title"
      , "- $a$ and $a$ again"
      , "Plain text."
      ]

-- | Failures of some of a text's islands, and of keys the text does not
-- have (an island the preview still shows from an older text).
failuresOf :: Checked -> Gen (Map IslandKey Text)
failuresOf checked = do
  kept <- sublistOf (Map.keys checked.islands)
  stale <- listOf (IslandKey <$> elements ["gone", "$z$"] <*> choose (0, 3))
  Map.fromList <$> traverse (\k -> (k,) <$> elements ["KaTeX parse error", "Parse error on line 1"]) (kept <> stale)

spec :: Spec
spec = describe "the errors of formulas and diagrams" $ do
  it "are the islands' problems the editor marked before the plugins" $
    property $
      forAll page $ \text ->
        let checked = checkText Document text
         in forAll (failuresOf checked) $ \failed ->
              let (_, drawn) = drawnOf text failed
               in sort (checked.problems <> islandFailures drawn) === allProblems checked failed
  it "are none for a failure whose island the text checked does not have" $
    islandFailures (snd (drawnOf "Plain.\n" (Map.fromList [(IslandKey "$x$" 0, "KaTeX parse error")]))) `shouldBe` []
  it "are the plugin called errors" $
    errors.manifest.id `shouldBe` PluginId "errors"
