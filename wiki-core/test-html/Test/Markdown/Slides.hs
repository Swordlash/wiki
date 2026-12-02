-- | A deck rendered: each slide's title, body and notes as HTML of their
-- own, rendered as one document.
module Test.Markdown.Slides (spec) where

import Data.Text qualified as T
import Halogen.HTML qualified as HH
import Protolude
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.Markdown.Html
import Test.QuickCheck (Gen, elements, forAll, ioProperty, listOf1, (===))
import Wiki.Core.Markdown
import Wiki.Core.Math (Macros (..))
import Wiki.Core.Slides

rendered :: Options page w i -> Text -> [RenderedSlide w i]
rendered opts source = either (panic . show) (renderDeck opts . deckOf) (parseMarkdown source)

-- | A deck with every writer of ids and of links to a place in itself:
-- headings, footnotes, the contents, raw HTML's ids and a label's for,
-- and links to them in Markdown and in raw HTML. (The page's HTML keeps no
-- anchor's name.)
everyId :: Text
everyId =
  T.intercalate
    "\n\n"
    [ "# Deck"
    , "[[!toc]]"
    , "## Details"
    , "A claim[^n] and [the target](#target) and [the details](#details)."
    , "<span id=\"target\">Here</span> <a href=\"#details\">back</a> <label for=\"field\">Name</label> <input id=\"field\">"
    , "## More"
    , "[Another page's place](/s/docs/p/x/#y)."
    , "[^n]: The note."
    ]

-- | The ids and the local links' targets of a rendered deck's HTML.
idsAndTargets :: Text -> ([Text], [Text])
idsAndTargets html = (valuesOf " id=\"" <> valuesOf " name=\"", [T.drop 1 h | h <- valuesOf " href=\"", "#" `T.isPrefixOf` h] <> concatMap T.words (valuesOf " for=\""))
  where
    valuesOf key = [T.takeWhile (/= '"') chunk | chunk <- drop 1 (T.splitOn key html)]

spec :: Spec
spec = describe "Slides.renderDeck" $ do
  it "gives every id and every link to a place of the deck the prefix, whatever wrote it, and the page none" $ do
    let deck = either (panic . show) deckOf (parseMarkdown everyId)
        htmlOf slides = T.concat <$> traverse (\s -> (<>) <$> renderHtml s.title <*> renderHtml s.body) slides
    prefixed <- htmlOf (renderDeckWithIds "v1-" defaultOptions deck)
    plain <- htmlOf (renderDeck defaultOptions deck)
    let (ids, targets) = idsAndTargets prefixed
    ids `shouldSatisfy` (not . null)
    filter (not . T.isPrefixOf "v1-") ids `shouldBe` []
    filter (`notElem` ids) targets `shouldBe` []
    prefixed `shouldSatisfy` T.isInfixOf "href=\"/s/docs/p/x/#y\""
    plain `shouldSatisfy` (not . T.isInfixOf "v1-")
    let (plainIds, plainTargets) = idsAndTargets plain
    filter (`notElem` plainIds) plainTargets `shouldBe` []

  it "renders each slide's title as its heading, its body and its notes apart" $ do
    let slides = rendered defaultOptions "## One\n\nFirst.\n\n[[!notes]]\nSay it.\n[[/notes]]\n\n# Two\n\nSecond."
    length slides `shouldBe` 2
    for slides (\s -> (,,) <$> renderHtml s.title <*> renderHtml s.body <*> renderHtml s.notes)
      `shouldReturn` [ ("<h2 id=\"one\">One<a aria-label=\"Link to this section\" class=\"heading-anchor\" href=\"#one\"></a></h2>", "<p>First.</p>", "<p>Say it.</p>")
                     , ("<h1 id=\"two\">Two<a aria-label=\"Link to this section\" class=\"heading-anchor\" href=\"#two\"></a></h1>", "<p>Second.</p>", "")
                     ]

  it "gives the islands of every slide keys unique in the deck" $ do
    let keyed k = HH.i_ [HH.text (T.strip k.source <> show k.occurrence)]
        opts = defaultOptions {codeBlock = \k _ _ _ _ -> keyed k, mathInline = \k _ _ -> keyed k}
        slides = rendered opts "$x$\n\n```\ncode\n```\n\n## Two\n\n$x$ and $x$\n\n[[!notes]]\n```\ncode\n```\n[[/notes]]"
    for slides (\s -> (,) <$> renderHtml s.body <*> renderHtml s.notes)
      `shouldReturn` [ ("<p><i>x0</i></p><i>code0</i>", "")
                     , ("<p><i>x1</i> and <i>x2</i></p>", "<i>code1</i>")
                     ]

  it "draws an html fence's frame on a slide in its theme's colours, and in its notes in the page's" $ do
    -- The document the frame would show, as its text.
    let opts = defaultOptions {htmlBlock = \_ _ _ document -> HH.text document}
        fence = "```html\n<p>x</p>\n```"
        deck theme = "[[!style]]{theme=" <> theme <> "}\n\n" <> fence <> "\n\n[[!notes]]\n" <> fence <> "\n[[/notes]]"
        schemes theme = for (rendered opts (deck theme)) $ \s -> do
          body <- renderHtml s.body
          notes <- renderHtml s.notes
          pure (bodyClass body, bodyClass notes)
        -- Written as text, its < escaped.
        bodyClass t = T.takeWhile (/= '"') (snd (T.breakOnEnd "&lt;body class=\"" t))
    schemes "dark" `shouldReturn` [("html-frame html-frame-dark", "html-frame")]
    schemes "light" `shouldReturn` [("html-frame html-frame-light", "html-frame")]
    schemes "beamer" `shouldReturn` [("html-frame html-frame-light", "html-frame")]

  it "sets a formula with the macros defined on the slides before it" $ do
    let opts = defaultOptions {mathInline = \_ (Macros ms) tex -> HH.text (tex <> ":" <> show (length ms))}
        slides = rendered opts "$\\newcommand{\\R}{\\mathbb{R}}$\n\n## Two\n\n$\\R$"
    traverse (\s -> renderHtml s.body) slides
      `shouldReturn` ["<p>\\newcommand{\\R}{\\mathbb{R}}:0</p>", "<p>\\R:1</p>"]

  it "numbers footnotes across the deck and shows each on its slide" $ do
    let slides = rendered defaultOptions "A[^a].\n\n## B\n\nB[^b].\n\n[^a]: Note a.\n\n[^b]: Note b.\n"
    bodies <- traverse (\s -> renderHtml s.body) slides
    bodies
      `shouldBe` [ "<p>A<sup class=\"footnote-ref\"><a href=\"#fn-1\" id=\"fnref-1\" title=\"Note a.\">1</a></sup>.</p>"
                     <> "<section class=\"footnotes\"><ol><li id=\"fn-1\"><p>Note a. <a class=\"footnote-back\" href=\"#fnref-1\">↩</a></p></li></ol></section>"
                 , "<p>B<sup class=\"footnote-ref\"><a href=\"#fn-2\" id=\"fnref-2\" title=\"Note b.\">2</a></sup>.</p>"
                     <> "<section class=\"footnotes\"><ol start=\"2\"><li id=\"fn-2\"><p>Note b. <a class=\"footnote-back\" href=\"#fnref-2\">↩</a></p></li></ol></section>"
                 ]

  it "titles a reference with its note when a pause puts the notes in a later step" $ do
    let slides = rendered defaultOptions "A.\n\n[[!pause]]\n\nB[^a].\n\n[^a]: Note a.\n"
    bodies <- traverse (\s -> renderHtml s.body) slides
    bodies `shouldSatisfy` any (T.isInfixOf "<div class=\"slide-step\"><section class=\"footnotes\">")
    bodies `shouldSatisfy` any (T.isInfixOf "title=\"Note a.\"")

  it "hides a footnote, number and all, until the step of the text that refers to it, and the separator until the first footnote's" $ do
    let deck = either (panic . show) deckOf (parseMarkdown "A.\n\n[[!pause]]\n\nB[^a].\n\n[[!pause]]\n\nC[^b].\n\n[^a]: Note a.\n\n[^b]: Note b.\n")
        shown k = deck {slides = map (showingStep k) deck.slides}
        notesAt k = traverse (\s -> snd . T.breakOn "<div class=\"slide-step" . snd . T.breakOn "C<sup" <$> renderHtml s.body) (renderDeck defaultOptions (shown k))
        noteItem n hidden = "<li id=\"fn-" <> show n <> "\"><div class=\"slide-step-item" <> hidden <> "\"></div><p>Note " <> (if n == (1 :: Int) then "a" else "b") <> ". <a class=\"footnote-back\" href=\"#fnref-" <> show n <> "\">↩</a></p></li>"
    -- The separator is the section's top border: hidden with the box
    -- around the section. The first footnote has no mark of its own: it is
    -- shown from the step of that box.
    notesAt 1 `shouldReturn` ["<div class=\"slide-step slide-step-later\"><section class=\"footnotes\"><ol><li id=\"fn-1\"><p>Note a. <a class=\"footnote-back\" href=\"#fnref-1\">↩</a></p></li>" <> noteItem 2 " slide-step-later" <> "</ol></section></div>"]
    notesAt 2 `shouldReturn` ["<div class=\"slide-step\"><section class=\"footnotes\"><ol><li id=\"fn-1\"><p>Note a. <a class=\"footnote-back\" href=\"#fnref-1\">↩</a></p></li>" <> noteItem 2 " slide-step-later" <> "</ol></section></div>"]
    notesAt 3 `shouldReturn` ["<div class=\"slide-step\"><section class=\"footnotes\"><ol><li id=\"fn-1\"><p>Note a. <a class=\"footnote-back\" href=\"#fnref-1\">↩</a></p></li>" <> noteItem 2 "" <> "</ol></section></div>"]

  prop "counts as drawn exactly the references to footnotes the rendered HTML has" $
    forAll (listOf1 aPieceWithRefs) $ \pieces -> ioProperty $ do
      let source = T.intercalate "\n\n" pieces <> "\n\n[^a]: Note a.\n\n[^b]: Note b.\n"
      html <- markdown source
      pure (sort (either (const []) drawnFootnoteRefs (parseMarkdown source)) === sort (referencesIn html))

  it "renders a slide's steps in place, the later ones in the class that hides them" $ do
    let deck = either (panic . show) deckOf (parseMarkdown "One\n\n[[!pause]]\n\n[[!incremental]]\n- a\n- b\n[[/incremental]]\n")
        shown k = deck {slides = map (showingStep k) deck.slides}
    traverse (\s -> renderHtml s.body) (renderDeck defaultOptions (shown 1))
      `shouldReturn` [ "<p>One</p><div class=\"slide-step slide-step-later\"><div class=\"incremental\"><ul>"
                         <> "<li>a</li><li>b<div class=\"slide-step-item slide-step-later\"></div></li></ul></div></div>"
                     ]
    traverse (\s -> renderHtml s.body) (renderDeck defaultOptions (shown 3))
      `shouldReturn` [ "<p>One</p><div class=\"slide-step\"><div class=\"incremental\"><ul>"
                         <> "<li>a</li><li>b<div class=\"slide-step-item\"></div></li></ul></div></div>"
                     ]

  it "shows a list of tasks item by item as any list, with its boxes" $ do
    let deck = either (panic . show) deckOf (parseMarkdown "[[!incremental]]\n- [x] a\n- [ ] b\n[[/incremental]]\n")
        shown k = deck {slides = map (showingStep k) deck.slides}
    traverse (\s -> renderHtml s.body) (renderDeck defaultOptions (shown 1))
      `shouldReturn` [ "<div class=\"incremental\"><ul class=\"task-list\">"
                         <> "<li class=\"task-list-item task-done\"><input aria-label=\"a\" checked disabled type=\"checkbox\"> <span class=\"task-text\">a</span></li>"
                         <> "<li class=\"task-list-item\"><input aria-label=\"b\" disabled type=\"checkbox\"> <span class=\"task-text\">b</span><div class=\"slide-step-item slide-step-later\"></div></li></ul></div>"
                     ]

-- | The footnote each reference in some rendered HTML is to: a reference
-- is a footnote's number with the id @fnref-N@, or @fnref-N-2@ and on for
-- the second and later. The link back from a footnote has the address
-- @#fnref-N@, not the id.
referencesIn :: Text -> [Int]
referencesIn html = [n | chunk <- drop 1 (T.splitOn " id=\"fnref-" html), Just n <- [readMaybe (T.unpack (T.takeWhile isDigit chunk))]]

-- | A piece of a page that refers to the footnotes @a@ and @b@ from every
-- place the renderer reads one: a paragraph, emphasis, a link, a heading,
-- a table, a box's title, a spoiler's description, raw HTML among the
-- words (an element the allowlist keeps, one it drops with what it
-- holds, a link), an embed's text, and a spoiler left open, which shows
-- its marker line instead of its description.
aPieceWithRefs :: Gen Text
aPieceWithRefs =
  elements
    [ "Text[^a]."
    , "*Em[^b]* and [a link[^a]](https://example.com)."
    , "### Heading[^b]"
    , "| Head[^a] |\n| --- |\n| Cell[^b] |"
    , "> [!TIP] Tip[^a]\n> Body[^b]."
    , "[[!spoiler]]{s}(Description[^a])\nInside[^b].\n[[/spoiler]]"
    , "A <b>bold[^a]</b> word."
    , "A <svg>dropped[^a]</svg> word[^b]."
    , "A <script>dropped[^b]</script> word."
    , "A <a href=\"https://example.com\">link[^a]</a>."
    , "![Photo[^a]](p.png) and text[^b]."
    , "[[!spoiler]]{t}(Left open[^a])\nInside[^b]."
    ]
