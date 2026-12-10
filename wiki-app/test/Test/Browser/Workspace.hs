{-# LANGUAGE TemplateHaskell #-}

-- | The room to write in (WP5.36 of docs/PLAN.md): the sidebar folded away
-- and kept folded, the Markdown's font made smaller and larger and kept so,
-- the side by side preview scrolled to the block of the cursor's line and
-- spacing the blocks as the page does, and
-- the preview in a window of its own, which follows the editor of its page
-- on the channel between the wiki's windows, a presentation's slides
-- included. The other window is played by
-- @jsbits/test-live.js@, on the same channel in this page.
module Test.Browser.Workspace (spec) where

import Control.Monad.UUID (MonadUUID)
import Data.Aeson (Value (..), decodeStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text qualified as T
import Halogen.JSBits (Inert (..), JSText, Safety (..), browserJS, fromJSText, inBrowser, toJSText)
import Halogen.JSBits.Promise (Promise (..), wait)
import Halogen.VDom.DOM.Monad.Class (MonadBrowserDOM)
import Protolude hiding (find, wait)
import Test.Browser.Mount (makePresentation, slugs, start, startAgain, startOn, startWith)
import Test.Browser.Outside (untilAttribute)
import Test.Browser.Text (editorSelection, editorText, markdown, setMarkdown)
import Test.Hspec.Halogen
import Web.Storage.Storage (StorageKind (..))
import Web.Storage.Storage qualified as Storage
import Wiki.App.Assistant (MonadAssistant)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Route (Route (..))

$( browserJS
     ["jsbits/test-live.js", "jsbits/test-style.js", "jsbits/test-files.js", "jsbits/test-layout.js", "jsbits/test-slides.js"]
     [ ("js_live_start", "wiki_test_live_start", Safe, [t|IO ()|])
     , ("js_live_stop", "wiki_test_live_stop", Safe, [t|IO ()|])
     , ("js_live_hello", "wiki_test_live_hello", Safe, [t|IO JSText|])
     , ("js_live_heard", "wiki_test_live_heard", Safe, [t|IO JSText|])
     , ("js_live_heard_all", "wiki_test_live_heard_all", Safe, [t|IO JSText|])
     , ("js_live_send", "wiki_test_live_send", Safe, [t|JSText -> JSText -> Int -> IO ()|])
     , ("js_live_send_slides", "wiki_test_live_send_slides", Safe, [t|JSText -> JSText -> Int -> JSText -> IO ()|])
     , ("js_live_caret", "wiki_test_live_caret", Safe, [t|Int -> IO ()|])
     , ("js_live_close", "wiki_test_live_close", Safe, [t|IO ()|])
     , ("js_live_repage", "wiki_test_live_repage", Safe, [t|JSText -> IO ()|])
     , ("js_live_focus", "wiki_test_live_focus", Safe, [t|IO ()|])
     , ("js_live_focused", "wiki_test_live_focused", Safe, [t|JSText -> IO Bool|])
     , ("js_live_to_end", "wiki_test_live_to_end", Safe, [t|IO Double|])
     , ("js_live_card_top", "wiki_test_live_card_top", Safe, [t|Int -> IO Double|])
     , ("js_live_cursor", "wiki_test_live_cursor", Safe, [t|Int -> IO ()|])
     , ("js_history_back", "wiki_test_history_back", Safe, [t|IO ()|])
     , ("js_scrolled", "wiki_test_live_scrolled", Safe, [t|JSText -> IO Double|])
     , ("js_computed_style", "wiki_test_computed_style", Safe, [t|JSText -> JSText -> IO JSText|])
     , ("js_choose_filePromise", "wiki_test_choose_file", Safe, [t|JSText -> JSText -> JSText -> JSText -> IO (Promise ())|])
     , ("js_scroll_toPromise", "wiki_test_scroll_to", Safe, [t|Int -> IO (Promise ())|])
     , ("js_box", "wiki_test_box", Safe, [t|JSText -> IO JSText|])
     , ("js_block_gaps", "wiki_test_block_gaps", Safe, [t|JSText -> IO JSText|])
     , ("js_rect", "wiki_test_rect", Safe, [t|JSText -> IO JSText|])
     , ("js_fit_watches", "wiki_test_fit_watches", Safe, [t|IO Int|])
     ]
 )

js_scroll_to :: Int -> IO ()
js_scroll_to a1 = if inBrowser then wait =<< js_scroll_toPromise a1 else pure inert

js_choose_file :: JSText -> JSText -> JSText -> JSText -> IO ()
js_choose_file a1 a2 a3 a4 = if inBrowser then wait =<< js_choose_filePromise a1 a2 a3 a4 else pure inert

spec :: forall m -> (Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m) => Spec
spec m = do
  it "folds the sidebar away and back, and keeps it folded" $ runPage $ do
    ui <- start m (Just "user-editor") hello
    _ <- find ui ".wiki-sidebar"
    find ui ".sidebar-fold" >>= click
    eventually $ computedStyle ".wiki-sidebar" "display" `shouldReturn` "none"
    find ui ".sidebar-fold" >>= (`shouldHaveText` "»")
    -- The browser keeps it folded (a mount here starts with nothing kept).
    storedBool "sidebar-folded" `shouldReturn` Just True
    find ui ".sidebar-fold" >>= click
    eventually $ computedStyle ".wiki-sidebar" "display" `shouldReturn` "block"
    storedBool "sidebar-folded" `shouldReturn` Just False
    unmount ui

  it "lays pages out compact or at full width, as chosen in the page's bar, and keeps the choice" $ runPage $ do
    ui <- start m (Just "user-editor") (Page (slugs ["blog"]) (slugs ["hello-world"]))
    view <- find ui ".page-view"
    classes view >>= (`shouldSatisfy` elem "page-width-compact")
    compact <- find ui ".page-actions .page-width-switch [role=radio].page-width-option-compact"
    getAttribute compact "aria-checked" `shouldReturn` Just "true"
    find ui ".page-actions .page-width-option-full" >>= click
    eventually $ find ui ".page-view" >>= classes >>= (`shouldSatisfy` elem "page-width-full")
    eventually $ find ui ".page-width-option-full" >>= \o -> getAttribute o "aria-checked" `shouldReturn` Just "true"
    storedText "page-width" `shouldReturn` Just "full"
    -- Every page is laid out so, and so it is after a reload.
    find ui ".wiki-sidebar .page-tree a[href$='#/s/blog/p/notes-on-haskell/']" >>= click
    eventually $ find ui ".page-view" >>= classes >>= (`shouldSatisfy` elem "page-width-full")
    unmount ui
    again <- startAgain m (Just "user-editor") (Page (slugs ["blog"]) (slugs ["hello-world"]))
    eventually $ find again ".page-view" >>= classes >>= (`shouldSatisfy` elem "page-width-full")
    find again ".page-width-option-compact" >>= click
    eventually $ find again ".page-view" >>= classes >>= (`shouldSatisfy` elem "page-width-compact")
    storedText "page-width" `shouldReturn` Just "compact"
    unmount again

  it "makes the Markdown's font smaller and larger, and keeps its size" $ runPage $ do
    ui <- start m (Just "user-editor") helloEditor
    _ <- editorText ui
    computedStyle ".editor-cm .cm-scroller" "font-size" `shouldReturn` "14.4px"
    find ui ".editor-font-smaller" >>= click
    eventually $ computedStyle ".editor-cm .cm-scroller" "font-size" `shouldReturn` "13.6px"
    storedInt "editor-font-step" `shouldReturn` Just 3
    -- Out of the editor and back into it: the size is the browser's.
    find ui ".editor-cancel" >>= click
    find ui ".page-view .actions a[href$='/edit/']" >>= click
    _ <- editorText ui
    eventually $ computedStyle ".editor-cm .cm-scroller" "font-size" `shouldReturn` "13.6px"
    find ui ".editor-font-larger" >>= click
    find ui ".editor-font-larger" >>= click
    eventually $ computedStyle ".editor-cm .cm-scroller" "font-size" `shouldReturn` "16px"
    unmount ui

  it "scrolls the side by side preview to the block of the cursor's line" $ runPage $ do
    ui <- start m (Just "user-editor") helloEditor
    find ui ".editor-side-by-side" >>= click
    find ui ".editor-preview" >>= shouldBeVisible
    setMarkdown ui titled
    eventually $ length <$> findAll ui ".editor-preview .page-body h2" `shouldReturn` 60
    unsafeIOToPageM (js_live_cursor (T.length titled))
    eventually $ scrolled ".editor-preview" >>= (`shouldSatisfy` (> 500))
    -- Back at the top: the title's block.
    unsafeIOToPageM (js_live_cursor 0)
    eventually $ scrolled ".editor-preview" >>= (`shouldSatisfy` (< 100))
    -- The cursor moved while the pane is hidden: shown again, the pane
    -- goes to its line.
    find ui ".editor-side-by-side" >>= click
    find ui ".editor-side-by-side" >>= \b -> getAttribute b "aria-pressed" `shouldReturn` Just "false"
    unsafeIOToPageM (js_live_cursor (T.length titled))
    find ui ".editor-side-by-side" >>= click
    eventually $ scrolled ".editor-preview" >>= (`shouldSatisfy` (> 500))
    -- "Show preview" shows the whole page, not the pane beside the text.
    find ui ".editor-show-preview" >>= click
    eventually $ computedStyle ".editor-preview" "overflow-y" `shouldReturn` "visible"
    unmount ui

  it "spaces a text's blocks in the side by side preview as the page does" $ runPage $ do
    ui <- start m (Just "user-editor") helloEditor
    find ui ".editor-side-by-side" >>= click
    find ui ".editor-preview" >>= shouldBeVisible
    setMarkdown ui blocks
    eventually $ find ui ".editor-preview .page-body" >>= textContent >>= (`shouldSatisfy` T.isSuffixOf "Last paragraph.")
    -- The preview has an empty marker before each block, for following the
    -- cursor's line; the gaps are those between the blocks themselves.
    -- They are compared from the first paragraph on, the six gaps of the
    -- seven blocks after the title: the page shows its byline under the
    -- title, which the preview has not.
    inPreview <- textGaps ".editor-preview .page-body"
    find ui ".editor-save-close" >>= click
    find ui ".page-view .page-body" >>= textContent >>= (`shouldSatisfy` T.isSuffixOf "Last paragraph.")
    onPage <- textGaps ".page-view .page-body"
    length onPage `shouldBe` 6
    (inPreview, onPage) `shouldSatisfy` \(ps, gs) -> length ps == length gs && and (zipWith (\a b -> abs (a - b) < 0.5) ps gs)
    unmount ui

  it "keeps the title on the text's first line, with its # in place, shows it as text, and goes to that line when it is clicked" $ runPage $ do
    ui <- start m (Just "user-editor") helloEditor
    text <- editorText ui
    -- Shown as text, not as a field.
    length <$> findAll ui ".editor-title input" `shouldReturn` 0
    title <- find ui ".editor-title-text"
    title `shouldHaveText` "Hello, world"
    -- Typed on the first line, the title changes with it.
    setMarkdown ui "# Hello, world\n\nText."
    unsafeIOToPageM (js_live_cursor 14)
    typeText text " again"
    markdown ui `shouldReturn` "# Hello, world again\n\nText."
    eventually $ find ui ".editor-title-text" >>= (`shouldHaveText` "Hello, world again")
    -- A click on the title puts the caret at the end of the first line,
    -- in the text, which has the focus.
    setMarkdown ui "# Hello\n\nText."
    unsafeIOToPageM (js_live_cursor 12)
    find ui ".editor-title-line" >>= click
    eventually $ editorSelection ui `shouldReturn` (7, 7)
    press "!"
    markdown ui `shouldReturn` "# Hello!\n\nText."
    setMarkdown ui "# Hello, world again\n\nText."
    -- The # stays: Backspace just after it does nothing, the cursor
    -- cannot go before it, and all of the text deleted leaves it.
    unsafeIOToPageM (js_live_cursor 2)
    press "Backspace"
    press "Backspace"
    markdown ui `shouldReturn` "# Hello, world again\n\nText."
    press "Home"
    press "x"
    markdown ui `shouldReturn` "# xHello, world again\n\nText."
    press "Backspace"
    -- A word deleted back over the "# " leaves it, and the cursor after it.
    unsafeIOToPageM (js_live_cursor 2)
    press "Control+Backspace"
    press "y"
    markdown ui `shouldReturn` "# yHello, world again\n\nText."
    press "Backspace"
    press "Control+a"
    press "Delete"
    markdown ui `shouldReturn` "# "
    -- A page needs a title: an empty one is not saved.
    find ui ".editor-save" >>= click
    find ui ".editor-notices .error" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "write it after the #")
    typeText text "Back again"
    markdown ui `shouldReturn` "# Back again"
    unmount ui

  it "leaves a template its own name, and the heading it gives the pages made from it" $ runPage $ do
    ui <- start m (Just "user-admin") (EditPage (slugs ["team"]) (slugs ["weekly-sync"]))
    text <- editorText ui
    markdown ui >>= (`shouldSatisfy` T.isPrefixOf "# {{title}}\n")
    -- The title field is the template's name, typed there.
    title <- find ui ".editor-title input"
    getAttribute title "readonly" `shouldReturn` Nothing
    getProperty title "value" `shouldReturn` "Weekly sync"
    focus text
    press "Control+End"
    typeText text "\n\nMore."
    find ui ".editor-save-close" >>= click
    find ui ".page-view" >>= shouldBeVisible
    find ui ".breadcrumbs [aria-current=page]" >>= (`shouldHaveText` "Weekly sync")
    unmount ui

  it "shows the preview alone at the block being edited, the bar still there, and Back returns to the text" $ runPage $ do
    ui <- start m (Just "user-editor") helloEditor
    _ <- editorText ui
    setMarkdown ui titled
    unsafeIOToPageM (js_live_cursor (T.length titled))
    -- Where the window is with the text. The preview is asked for with its
    -- key, which, unlike a click, does not scroll the window first.
    settle
    before <- scrolled ""
    press "Control+Alt+p"
    form <- find ui ".editor-form"
    eventually $ getAttribute form "class" >>= (`shouldSatisfy` maybe False (T.isInfixOf "previewing"))
    -- The window at the last block, far down the rendered page.
    eventually $ scrolled "" >>= (`shouldSatisfy` (> before + 500))
    -- Save and the way back stay at the top, under the header.
    find ui ".editor-top .editor-back" >>= shouldBeVisible
    find ui ".editor-top .editor-save" >>= shouldBeVisible
    -- The browser's Back returns to the text, with the window where it was:
    -- give or take a line, since the text, focused again, brings its cursor
    -- fully into view.
    unsafeIOToPageM js_history_back
    eventually $ getAttribute form "class" >>= (`shouldSatisfy` maybe False (not . T.isInfixOf "previewing"))
    eventually $ scrolled "" >>= \y -> (before, y) `shouldSatisfy` (\(b, a) -> abs (a - b) < 100)
    -- "Back to editing" does the same, and leaves the history as it was.
    find ui ".editor-show-preview" >>= click
    eventually $ getAttribute form "class" >>= (`shouldSatisfy` maybe False (T.isInfixOf "previewing"))
    find ui ".editor-back" >>= click
    eventually $ getAttribute form "class" >>= (`shouldSatisfy` maybe False (not . T.isInfixOf "previewing"))
    unmount ui

  it "tells the window of its page what is typed and where" $ runPage $ do
    unsafeIOToPageM js_live_start
    (ui, wiki) <- startWith m (Just "user-editor") helloEditor
    _ <- editorText ui
    setMarkdown ui "# Typed here\n\nand here"
    unsafeIOToPageM (js_live_cursor 14)
    eventually $ do
      heard <- unsafeIOToPageM (fromJSText <$> js_live_heard)
      let message = decodeStrict (encodeUtf8 heard) :: Maybe Value
      (field "text" =<< message, field "line" =<< message, field "caret" =<< message, field "slides" =<< message)
        `shouldBe` (Just (String "# Typed here\n\nand here"), Just (Number 3), Just (Number 3), Nothing)
    find ui ".editor-detach" >>= \detach -> getAttribute detach "target" `shouldReturn` Just "wiki-live-preview"
    -- The title, which is the first line's, goes with it.
    eventually $ (field "title" =<<) . lastMay <$> heardAll `shouldReturn` Just (String "Typed here")
    setMarkdown ui "# Retitled\n\nand here"
    eventually $ (field "title" =<<) . lastMay <$> heardAll `shouldReturn` Just (String "Retitled")
    -- The page the text is of goes with it: the page the editor was
    -- attached for, even after the host's attribute names another page
    -- (Codex's sixth round on #440: the host is kept when the editor
    -- reloads for another page at the same path, and the old editor's
    -- last text goes out after the attribute changed).
    original <- (field "page" =<<) . lastMay <$> heardAll
    isJust original `shouldBe` True
    unsafeIOToPageM (js_live_repage (toJSText "another-page"))
    setMarkdown ui "# Retitled\n\nand there"
    eventually $ (field "text" =<<) . lastMay <$> heardAll `shouldReturn` Just (String "# Retitled\n\nand there")
    (field "page" =<<) . lastMay <$> heardAll `shouldReturn` original
    -- A file uploaded: the window is told to fetch the attachments again.
    unsafeIOToPageM (evaluate =<< js_choose_file (toJSText ".editor-attach input") (toJSText "dot.png") (toJSText "image/png") (toJSText dotPng))
    settle
    eventually $ (any ((== Just (Bool True)) . field "attachments") <$> heardAll) `shouldReturn` True
    -- Typed and closed at once, within the pause the text waits for: the
    -- text is sent before the window is told the editor has gone.
    setMarkdown ui "# Typed here\n\nand the last words"
    unmount ui
    eventually $ do
      heard <- heardAll
      map (field "closed") (take 1 (reverse heard)) `shouldBe` [Just (Bool True)]
      (field "text" =<< lastMay (filter (isJust . field "text") heard)) `shouldBe` Just (String "# Typed here\n\nand the last words")
    -- A presentation's editor sends, with its text, how its preview
    -- shows it: slide by slide, one slide, the cursor's, which the window
    -- finds from the text and the line.
    makePresentation wiki deckText
    deck <- startOn m wiki helloEditor
    eventually $ (field "slides" =<<) . lastMay . filter (isJust . field "text") <$> heardAll `shouldReturn` Just (String "slide")
    unmount deck
    unsafeIOToPageM js_live_stop

  it "shows the page in a window of its own, following its editor until it goes" $ runPage $ do
    unsafeIOToPageM js_live_start
    (ui, wiki) <- startWith m (Just "user-editor") helloWindow
    find ui ".live-preview-state" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The page as saved")
    find ui ".live-preview .page-body h1" >>= (`shouldHaveText` "Hello, world")
    eventually $ unsafeIOToPageM (fromJSText <$> js_live_hello) >>= (`shouldSatisfy` T.isSuffixOf "/hello-world")
    unsafeIOToPageM (js_live_send (toJSText long) (toJSText "Retitled") 1)
    find ui ".live-preview-state" >>= (`shouldHaveText` "Following the editor.")
    eventually $ length <$> findAll ui ".live-preview .page-body h2" `shouldReturn` 60
    find ui ".live-preview .page-title" >>= (`shouldHaveText` "Retitled")
    unsafeIOToPageM (js_live_send (toJSText long) (toJSText "") 230)
    eventually $ scrolled "" >>= (`shouldSatisfy` (> 500))
    -- The panel marks the section being read (jsbits/toc.js). Scrolled
    -- from the top until the end of the text is just in the window, with
    -- the page going on under it, the last section is the one read, though
    -- its heading never reached the line a quarter of the way down the
    -- window, nor the window the end of the page. The wait is for
    -- jsbits/toc.js's mark on the section's link, which it makes when the
    -- browser's IntersectionObserver calls it, outside the program.
    unsafeIOToPageM (js_scroll_to 0)
    endTop <- boxTop ".page-text-end"
    height <- windowHeight
    unsafeIOToPageM (js_scroll_to (round (endTop - height + 10)))
    boxTop ".page-text-end" >>= \t -> t `shouldSatisfy` (\x -> abs (x - (height - 10)) < 1)
    untilAttribute ".page-contents .toc-list a[href='#section-60']" "data-current" (Just "")
    current ui `shouldReturn` [Just "#section-60"]
    unsafeIOToPageM js_live_close
    eventually $ find ui ".live-preview-state" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The editor was closed")
    length <$> findAll ui ".live-preview .page-body h2" `shouldReturn` 60
    unmount ui
    -- A presentation: as saved, every slide, as wide as the page's column,
    -- with no "Contents" panel; then the slide the editor's preview shows.
    -- The window measures no card, and marks none with its fit: the cards
    -- are sized by the stylesheet alone (jsbits/slide-fit.js runs no
    -- measuring for it).
    watching <- unsafeIOToPageM js_fit_watches
    makePresentation wiki deckText
    deck <- startOn m wiki helloWindow
    eventually $ length <$> findAll deck ".live-preview .slides-preview .slide-frame" `shouldReturn` 3
    -- No editor has spoken: the deck as saved has no caret's slide.
    find deck ".live-preview .slides-preview" >>= (`getAttribute` "data-cursor-slide") >>= (`shouldBe` Just "")
    length <$> findAll deck ".live-preview .slide-offstage" `shouldReturn` 0
    length <$> findAll deck ".live-preview .page-contents" `shouldReturn` 0
    unsafeIOToPageM js_fit_watches `shouldReturn` watching
    fromJSText <$> unsafeIOToPageM (js_computed_style (toJSText ".live-preview .slide-fit") (toJSText "display")) `shouldReturn` "none"
    column <- rect ".live-preview .slides-preview"
    slide <- rect ".live-preview .slide-frame[data-slide='1'] .slide"
    case (column, slide) of
      ([cl, _, cr, _], [sl, st, sr, sb]) -> do
        (sl - cl, sr - cr) `shouldSatisfy` (\(a, b) -> abs a < 1 && abs b < 1)
        -- The deck's shape, wide: 16 by 9.
        (sr - sl) / (sb - st) `shouldSatisfy` (\r -> abs (r - 16 / 9) < 0.01)
      _ -> expectationFailure ("no column or slide: " <> show (column, slide))
    unsafeIOToPageM (js_live_send_slides (toJSText (deckText <> "\n\nMore.")) (toJSText "Deck") 7 (toJSText "\"slide\""))
    find deck ".live-preview-state" >>= (`shouldHaveText` "Following the editor.")
    eventually $ length <$> findAll deck ".live-preview .slide-offstage" `shouldReturn` 2
    find deck ".live-preview .slide-frame[data-slide='2']" >>= \card -> getAttribute card "class" >>= (`shouldSatisfy` maybe False (not . T.isInfixOf "slide-offstage"))
    -- Long notes under each slide: the window scrolls. Scrolled down to the
    -- foot of the notes, a change on the slide shown leaves the window where
    -- it is; the caret on another slide brings that slide's card to the top.
    unsafeIOToPageM (js_live_send_slides (toJSText noted) (toJSText "Deck") (lineIn noted "First.") (toJSText "\"slide\""))
    eventually $ find deck ".live-preview .slide-frame[data-slide='2'] .slide-notes" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Note 40 of One")
    unsafeIOToPageM (js_scroll_to 100000)
    bottom <- scrolled ""
    bottom `shouldSatisfy` (> 300)
    let again = T.replace "First." "First, again." noted
    unsafeIOToPageM (js_live_send_slides (toJSText again) (toJSText "Deck") (lineIn again "First, again.") (toJSText "\"slide\""))
    eventually $ find deck ".live-preview .slide-frame[data-slide='2']" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "First, again.")
    settle
    scrolled "" `shouldReturn` bottom
    unsafeIOToPageM (js_live_caret (lineIn again "## Two"))
    eventually $ find deck ".live-preview .slide-frame[data-slide='3']" >>= \card -> getAttribute card "class" >>= (`shouldSatisfy` maybe False (not . T.isInfixOf "slide-offstage"))
    settle
    -- Laid out (a card not shown has an empty box), its top in the window.
    box ".live-preview .slide-frame[data-slide='3']" >>= \case
      [cardTop, cardBottom, windowSize] -> (cardTop, cardBottom, windowSize) `shouldSatisfy` (\(t, b, h) -> b > t && t >= (0 :: Double) && t < h)
      found -> expectationFailure ("no card of the third slide: " <> show found)
    -- The same with the whole deck shown: the window, scrolled down to the
    -- notes of the caret's slide, goes to the top of the next slide when
    -- the caret goes there.
    unsafeIOToPageM (js_live_send_slides (toJSText notesDeck) (toJSText "Deck") (lineOf "[[/notes]]") (toJSText "\"deck\""))
    -- The new text shown this way, the caret in the second slide.
    eventually $ do
      length <$> findAll deck ".live-preview .slide-notes" `shouldReturn` 2
      length <$> findAll deck ".live-preview .slide-offstage" `shouldReturn` 0
      find deck ".live-preview .slides-preview" >>= (`getAttribute` "data-cursor-slide") >>= (`shouldBe` Just "2")
    settle
    unsafeIOToPageM js_live_to_end >>= (`shouldSatisfy` (> 0))
    -- Scrolled past the top of the cursor's slide.
    unsafeIOToPageM (js_live_card_top 2) >>= (`shouldSatisfy` (< 0))
    unsafeIOToPageM (js_live_send_slides (toJSText notesDeck) (toJSText "Deck") (lineOf "## Two") (toJSText "\"deck\""))
    -- The message is heard outside the program: once the preview has
    -- rendered the caret's new slide, the card is read once, which a
    -- render's own changes to the cards bring into sight.
    eventually $ find deck ".live-preview .slides-preview" >>= (`getAttribute` "data-cursor-slide") >>= (`shouldBe` Just "3")
    settle
    unsafeIOToPageM (js_live_card_top 3) >>= (`shouldSatisfy` (\t -> t >= -1 && t < 360))
    -- The caret in that slide's notes, the window scrolled down to them,
    -- and the slide's title renamed: the same slide, so the window stays
    -- where it is.
    let lastLine = 1 + T.count "\n" notesDeck
        renamed = T.replace "## Two" "## Two, renamed" notesDeck
    unsafeIOToPageM (js_live_caret lastLine)
    settle
    unsafeIOToPageM js_live_to_end >>= (`shouldSatisfy` (> 0))
    inNotes <- unsafeIOToPageM (js_live_card_top 3)
    inNotes `shouldSatisfy` (< 0)
    unsafeIOToPageM (js_live_send_slides (toJSText renamed) (toJSText "Deck") lastLine (toJSText "\"deck\""))
    eventually $ find deck ".live-preview .slide-frame[data-slide='3'] .slide-title" >>= (`shouldHaveText` "Two, renamed")
    settle
    unsafeIOToPageM (js_live_card_top 3) >>= (`shouldSatisfy` (\t -> abs (t - inNotes) < 1))
    -- The editor turns to one slide, the caret where it was: the slide's
    -- number is the same, and its card is brought to the top.
    unsafeIOToPageM (js_live_send_slides (toJSText renamed) (toJSText "Deck") lastLine (toJSText "\"slide\""))
    eventually $ length <$> findAll deck ".live-preview .slide-offstage" `shouldReturn` 2
    settle
    unsafeIOToPageM (js_live_card_top 3) >>= (`shouldSatisfy` (\t -> t >= -1 && t < 360))
    -- And back to the whole deck, scrolled down to the notes again.
    unsafeIOToPageM js_live_to_end >>= (`shouldSatisfy` (> 0))
    unsafeIOToPageM (js_live_card_top 3) >>= (`shouldSatisfy` (< 0))
    unsafeIOToPageM (js_live_send_slides (toJSText renamed) (toJSText "Deck") lastLine (toJSText "\"deck\""))
    eventually $ length <$> findAll deck ".live-preview .slide-offstage" `shouldReturn` 0
    settle
    unsafeIOToPageM (js_live_card_top 3) >>= (`shouldSatisfy` (\t -> t >= -1 && t < 360))
    unmount deck
    unsafeIOToPageM js_live_stop

  -- Round 2 of #428's review: the first slides the window draws from an
  -- editor's text, the caret already on a slide far down. The follow of
  -- the caret's slide took the slides it started with as followed, and
  -- the window stayed at the first slide until the caret moved. The text
  -- here replaces the page as saved, a document; the editor's first message
  -- reaching a window that has not drawn the page yet starts the follow on
  -- such slides in the same way. (Seen failing so.)
  it "brings the caret's slide into view in a window of its own when the first slides it draws come from the editor" $ runPage $ do
    unsafeIOToPageM js_live_start
    (ui, _) <- startWith m (Just "user-editor") helloWindow
    find ui ".live-preview .page-body h1" >>= (`shouldHaveText` "Hello, world")
    eventually $ unsafeIOToPageM (fromJSText <$> js_live_hello) >>= (`shouldSatisfy` T.isSuffixOf "/hello-world")
    unsafeIOToPageM (js_live_send_slides (toJSText notesDeck) (toJSText "Deck") (lineOf "## Two") (toJSText "\"deck\""))
    eventually $ find ui ".live-preview .slides-preview" >>= (`getAttribute` "data-cursor-slide") >>= (`shouldBe` Just "3")
    settle
    unsafeIOToPageM (js_live_card_top 3) >>= (`shouldSatisfy` (\t -> t >= -1 && t < 360))
    unmount ui
    unsafeIOToPageM js_live_stop

  -- Round 3 of #436's review: the editor's text taking the focus brings
  -- the window back to the caret's slide, which may disable the button
  -- that had the focus there. The browser then gave the focus to the
  -- page's body, and the arrows no longer reached the preview.
  it "keeps the focus in the preview of a window of its own, for the arrows, when the editor's text takes the focus and the caret's slide disables the button that had it" $ runPage $ do
    unsafeIOToPageM js_live_start
    (ui, _) <- startWith m (Just "user-editor") helloWindow
    find ui ".live-preview .page-body h1" >>= (`shouldHaveText` "Hello, world")
    eventually $ unsafeIOToPageM (fromJSText <$> js_live_hello) >>= (`shouldSatisfy` T.isSuffixOf "/hello-world")
    -- One slide, the caret's: the third and last ("Second.", line 11).
    unsafeIOToPageM (js_live_send_slides (toJSText deckText) (toJSText "Deck") 11 (toJSText "\"slide\""))
    let shown = find ui ".live-preview .slides-preview" >>= (`getAttribute` "data-cursor-slide")
        focusedOn selector = unsafeIOToPageM (js_live_focused (toJSText selector))
        back = find ui ".live-preview .slides-preview-controls .deck-embed-back"
        forward = find ui ".live-preview .slides-preview-controls .deck-embed-forward"
    eventually $ shown `shouldReturn` Just "3"
    settle
    -- Back two slides, then on one: the button "after" has the focus.
    back >>= click
    settle
    back >>= click
    settle
    forward >>= click
    settle
    shown `shouldReturn` Just "2"
    focusedOn ".deck-embed-forward" `shouldReturn` True
    -- The caret's slide again, the last, where "after" is disabled: the
    -- preview's box has the focus, and the left arrow steps back.
    unsafeIOToPageM js_live_focus
    eventually $ shown `shouldReturn` Just "3"
    settle
    focusedOn ".slides-preview-box" `shouldReturn` True
    press "ArrowLeft"
    settle
    shown `shouldReturn` Just "2"
    unmount ui
    unsafeIOToPageM js_live_stop

  -- Round 4 of #436's review: a new text that leaves the slide shown as it
  -- was leaves the focus where it was. The box took the focus from a link
  -- in the slide at each new text (seen failing so).
  it "leaves the focus on a link in the slide a window of its own shows alone when a new text shows the same slide" $ runPage $ do
    unsafeIOToPageM js_live_start
    (ui, _) <- startWith m (Just "user-editor") helloWindow
    find ui ".live-preview .page-body h1" >>= (`shouldHaveText` "Hello, world")
    eventually $ unsafeIOToPageM (fromJSText <$> js_live_hello) >>= (`shouldSatisfy` T.isSuffixOf "/hello-world")
    -- One slide, the caret's: the second ("First.", line 7), with a link.
    let linked = T.replace "First." "[First](https://example.org/one)." deckText
        again = T.replace "Second." "Second, again." linked
        focusedOn selector = unsafeIOToPageM (js_live_focused (toJSText selector))
        theLink = ".live-preview .slide-frame[data-slide='2'] .slide-body a"
    unsafeIOToPageM (js_live_send_slides (toJSText linked) (toJSText "Deck") 7 (toJSText "\"slide\""))
    eventually $ find ui ".live-preview .slides-preview" >>= (`getAttribute` "data-cursor-slide") >>= (`shouldBe` Just "2")
    settle
    find ui theLink >>= focus
    focusedOn theLink `shouldReturn` True
    -- The editor's text changed on the third slide, the caret where it was.
    unsafeIOToPageM (js_live_send_slides (toJSText again) (toJSText "Deck") 7 (toJSText "\"slide\""))
    eventually $ find ui ".live-preview .slide-frame[data-slide='3']" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Second, again.")
    settle
    focusedOn theLink `shouldReturn` True
    unmount ui
    unsafeIOToPageM js_live_stop
  where
    hello = Page (slugs ["blog"]) (slugs ["hello-world"])
    helloEditor = EditPage (slugs ["blog"]) (slugs ["hello-world"])
    helloWindow = LivePreview (slugs ["blog"]) (slugs ["hello-world"])
    -- A presentation of three slides: its title's, and two more.
    deckText = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second."]
    -- The same slides, each with forty paragraphs of notes.
    noted = T.intercalate "\n" (["# Deck", "", "By me.", ""] <> concat [["## " <> t, "", body, "", "[[!notes]]", ""] <> concat [["Note " <> show n <> " of " <> t <> ".", ""] | n <- [1 .. 40 :: Int]] <> ["[[/notes]]", ""] | (t, body) <- [("One", "First."), ("Two", "Second."), ("Three", "Third.")]])
    -- The number of the first line of a text that is this one.
    lineIn text l = 1 + length (takeWhile (/= l) (T.splitOn "\n" text))
    -- A presentation of three slides whose second and third have notes
    -- taller than the window.
    notesDeck = T.intercalate "\n" (["# Deck", "", "## One", "", "First."] <> notes <> ["", "## Two", "", "Second."] <> notes)
    -- The line, from 1, a text starts on in 'notesDeck', the first time.
    lineOf line = 1 + T.count "\n" (fst (T.breakOn line notesDeck))
    notes = ["", "[[!notes]]"] <> intersperse "" (replicate 24 "Two paths that end at the same price can pay very different amounts, depending on where the price was along the way.") <> ["[[/notes]]"]
    -- Sixty sections, each a heading and a paragraph: four lines each.
    long = T.concat ["## Section " <> show n <> "\n\nSome text of section " <> show n <> ".\n\n" | n <- [1 .. 60 :: Int]]
    -- The same under the page's title line, which the editor keeps.
    titled = "# Hello, world\n\n" <> long
    -- Eight blocks of different kinds under the title line: paragraphs, a
    -- list, a heading, code and a box.
    blocks = "# Hello, world\n\nFirst paragraph.\n\nSecond paragraph:\n- one\n- two\n\n## A heading\n\n```\ncode\n```\n\n> [!NOTE]\n> In a box.\n\nLast paragraph.\n"
    -- The gaps between the successive blocks of rendered Markdown
    -- ('wiki_test_block_gaps'), the last six: those between the seven
    -- blocks of 'blocks' after its title.
    textGaps :: Text -> PageM s [Double]
    textGaps selector = reverse . take 6 . reverse . mapMaybe (readMaybe . T.unpack) . T.words . fromJSText <$> unsafeIOToPageM (js_block_gaps (toJSText selector))
    heardAll :: PageM s [Value]
    heardAll =
      unsafeIOToPageM (fromJSText <$> js_live_heard_all) <&> \raw -> case decodeStrict (encodeUtf8 raw) of
        Just (Array messages) -> toList messages
        _ -> []
    -- A PNG of one pixel, as base64.
    dotPng :: Text
    dotPng = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg=="
    -- The links marked as the section being read in the "Contents" panel.
    current ui = traverse (`getAttribute` "href") =<< findAll ui ".page-contents .toc-list a[data-current]"
    -- The box of the first element a selector finds: left, top, right
    -- and bottom.
    rect :: Text -> PageM s [Double]
    rect selector = mapMaybe (readMaybe . T.unpack) . T.words . fromJSText <$> unsafeIOToPageM (js_rect (toJSText selector))
    -- Where the top of the first element a selector finds is in the
    -- window, and the window's height.
    box selector = mapMaybe (readMaybe . T.unpack) . T.words . fromJSText <$> unsafeIOToPageM (js_box (toJSText selector))
    boxTop selector =
      box selector >>= \case
        [top, _, _] -> pure (top :: Double)
        _ -> expectationFailure ("nothing at " <> toS selector) >> pure 0
    windowHeight =
      box ".page-text-end" >>= \case
        [_, _, h] -> pure (h :: Double)
        _ -> expectationFailure "no end of the text" >> pure 0
    scrolled :: Text -> PageM s Double
    scrolled selector = unsafeIOToPageM (js_scrolled (toJSText selector))
    -- What the application keeps in the browser's local storage, read as
    -- it reads it.
    storedBool :: Text -> PageM s (Maybe Bool)
    storedBool key = (rightToMaybe =<<) <$> unsafeIOToPageM (runTest (Storage.getItem LocalStorage key :: m (Maybe (Either _ Bool))))
    storedText :: Text -> PageM s (Maybe Text)
    storedText key = (rightToMaybe =<<) <$> unsafeIOToPageM (runTest (Storage.getItem LocalStorage key :: m (Maybe (Either _ Text))))
    storedInt :: Text -> PageM s (Maybe Int)
    storedInt key = (rightToMaybe =<<) <$> unsafeIOToPageM (runTest (Storage.getItem LocalStorage key :: m (Maybe (Either _ Int))))
    computedStyle :: Text -> Text -> PageM s Text
    computedStyle selector property = unsafeIOToPageM (fromJSText <$> js_computed_style (toJSText selector) (toJSText property))
    field :: Text -> Value -> Maybe Value
    field key = \case
      Object o -> KeyMap.lookup (Key.fromText key) o
      _ -> Nothing
