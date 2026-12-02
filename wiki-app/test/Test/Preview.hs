-- | The editor's preview's parse of its draft ("Wiki.App.View.Preview"):
-- what a move of the cursor to another slide of a long presentation
-- costs, counted in the bytes it allocates rather than timed, so that a
-- slow or a busy machine changes nothing (decision 81 of docs/PLAN.md).
--
-- Each move of the cursor to another slide changes only which card the
-- preview shows. The preview parsed the whole deck again for it, and on a
-- deck of sixty slides of a hundred lines each parse held the page about a
-- second in the browser (c6f0ae82). The browser example that held that by
-- a bound in milliseconds failed on a slow machine; the parse is pure, so
-- its cost is held here instead.
--
-- Then the real component on the in-memory DOM ("Test.Harness.MemDom"):
-- the element around a presentation's cards carries the deck's classes,
-- the size of its text among them, for each text and in both of the
-- editor's ways of showing it (WP5.147).
module Test.Preview (spec) where

import Data.Set qualified as Set
import Data.Text qualified as T
import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Protolude hiding (find)
import System.Mem (getAllocationCounter, setAllocationCounter)
import Test.Harness.MemDom (find, setInput, settle, viewContext, withView)
import Test.Hspec
import Wiki.App.Backend (MonadWiki (..))
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.Body (Place (..))
import Wiki.App.View.Preview (Parsed (..), parse, reparsed)
import Wiki.App.View.Preview qualified as Preview
import Wiki.Core.Slides (Deck (..))
import Wiki.Core.Slug (mkSlug)
import Wiki.Core.Space (Space (..))

spec :: Spec
spec = do
  parsing
  mounted

mounted :: Spec
mounted = describe "Wiki.App.View.Preview, mounted on the in-memory DOM" $
  it "puts the deck's size of text on the element around its cards, for each text, slide by slide and whole" $ do
    wiki <- newMemWiki (demoState demoNow)
    let run :: MemWiki MemDOM a -> MemDOM a
        run = runMemWiki wiki
        orPanic = either (panic . show) identity
        slugs = mapMaybe (rightToMaybe . mkSlug)
    router <- runMemDOM (run (Router.newRouter "/" Unknown route))
    (docs, ps) <- runMemDOM . run $ do
      docs <- orPanic <$> getSpace (slugs ["docs"])
      ps <- orPanic <$> listPages docs.id
      pure (docs, ps)
    let readerContext = viewContext router 0
        place = Place {context = readerContext, space = docs, pages = ps, path = slugs ["deck"], attachments = [], urls = mempty, downloads = mempty, frames = mempty, people = mempty}
        -- The editor's pane: it measures its cards.
        inputOf shown body = Preview.Input {place, title = "Deck", body, titled = False, slides = Just shown, measureFits = True}
        deckIn size = "[[!style]]{theme=dark" <> size <> "}\n\n## One\n\nText.\n\n## Two\n"
        -- The classes of the element around the cards.
        classes view = fmap T.words . join <$> (find view ".slides-preview" >>= traverse (N.attribute "class"))
    withView run Preview.component (inputOf Preview.WholeDeck (deckIn " size=small")) $ \view -> do
      settle view
      cs <- classes view
      cs `shouldSatisfy` maybe False (\c -> all (`elem` c) ["slides-theme-dark", "slides-wide", "slides-size-small"])
      for_ [(Preview.SlideAt 1, " size=large", "slides-size-large"), (Preview.WholeDeck, " size=Large", "slides-size-large"), (Preview.SlideAt 0, "", "slides-size-normal"), (Preview.SlideAt 0, " size=huge", "slides-size-normal"), (Preview.WholeDeck, " size=small", "slides-size-small")] $ \(shown, size, wanted) -> do
        setInput view (inputOf shown (deckIn size))
        settle view
        cs' <- classes view
        (size, fmap (filter ("slides-size-" `T.isPrefixOf`)) cs') `shouldBe` (size, Just [wanted])
    Router.stop router

parsing :: Spec
parsing = describe "Wiki.App.View.Preview's parse of its draft" $ do
  it "keeps its parse of a long deck when only another slide is shown, and parses a new text once" $ do
    let kept = parse longDeck
        typed = longDeck <> "\nOne more line."
    -- The deck parsed, and both texts made, before anything is counted.
    _ <- evaluate (forced kept + T.length typed)
    again <- allocated (forced (reparsed longDeck kept))
    fresh <- allocated (forced (reparsed typed kept))
    -- The same text: the parse kept, which costs next to nothing (a
    -- comparison of the two texts). A new text: one parse, which is what a
    -- move to another slide cost before, and costs over 100 MB natively.
    again `shouldSatisfy` (< 1_000_000)
    fresh `shouldSatisfy` (> 100 * again)
    (forced (reparsed typed kept) > 0) `shouldBe` True

  it "finds the slides' lines, which the cursor's slide is looked up in, in the parse the deck is cut from: no second parse" $ do
    let kept = parse longDeck
    _ <- evaluate (forced kept)
    -- The lines read after the deck: what is left of the work, the parse
    -- done. A parse of its own would cost as much as the parse forced
    -- above, over 100 MB natively.
    whole <- allocated (forced (parse (longDeck <> "\n")))
    lines' <- allocated (length kept.spans)
    length kept.spans `shouldBe` 61
    lines' `shouldSatisfy` (< whole `div` 4)

-- | The bytes allocated in forcing a value: what its work costs, counted
-- rather than timed.
allocated :: Int -> IO Int64
allocated value = do
  setAllocationCounter 0
  _ <- evaluate value
  negate <$> getAllocationCounter

-- | A number that is known only once the deck is cut into slides and the
-- logins it mentions are found: the whole parse, forced.
forced :: Parsed -> Int
forced p = length p.deck.slides + Set.size p.mentioned + T.length p.text

-- | A presentation of sixty slides of a hundred lines, about 300,000
-- characters: paragraphs, a list, a code block and a formula on each, as
-- the browser example's ("Test.Browser.SlideEditor").
longDeck :: Text
longDeck = T.intercalate "\n" (["# Long", ""] <> concatMap slide [1 .. 60 :: Int])
  where
    slide n =
      (<> [""]) . take 99 $
        ["## Slide " <> show n, ""]
          <> para n 0 12
          <> para n 12 12
          <> map ("- " <>) (sentences n 24 10)
          <> ["", "```haskell"]
          <> ["step" <> show i <> " x = x * " <> show n <> " + " <> show i | i <- [0 .. 9 :: Int]]
          <> ["```", ""]
          <> ["$$\\int_0^{" <> show n <> "} x^2 \\, dx = \\frac{" <> show n <> "^3}{3}$$", ""]
          <> concat [para n k 12 | k <- [34, 46 .. 94]]
    para n start count = sentences n start count <> [""]
    sentences n start count = ["Line " <> show k <> " of slide " <> show n <> ": the quick brown fox jumps over the lazy dog." | k <- [start .. start + count - 1 :: Int]]
