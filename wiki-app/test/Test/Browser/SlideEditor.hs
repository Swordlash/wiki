{-# LANGUAGE TemplateHaskell #-}

-- | The editor of a presentation (WP5.97 and WP5.103 of docs/PLAN.md), in
-- a browser, in the shell, over the demo's wiki with its "Hello, world"
-- made a presentation: slide by slide, a list of rows, the cursor's open as
-- the editor opens, each opened and closed by its header and several open
-- at once, each open row an editor of its own over one text with one
-- history (an undo in one row of a change in another opens that row and
-- closes the row left); rows split and joined as headings are typed and
-- taken away; a row's problems, fits and spoilers' folds; the headers
-- before CodeMirror is there, and the Markdown without it; the switch to
-- the raw Markdown and back, which the browser keeps and which changes no
-- byte, of a text with carriage returns too; the preview, which shows
-- the cursor's slide, or the whole deck, and a text with carriage returns'
-- fits; and the editor's search over the whole text slide by slide (WP5.103b):
-- the closed rows' counts, a step that opens a closed row and closes none,
-- the marks in an open row, Replace and Replace all. The preview draws
-- a slide's text at the size the deck's look gives (WP5.147), or the
-- slide's heading, or a box on it. The preview's buttons and arrows flip
-- through the slides, and a click in the text brings the cursor's slide
-- back (WP5.149).
module Test.Browser.SlideEditor (spec) where

import Control.Monad.UUID (MonadUUID)
import Data.Aeson (FromJSON (..), decodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.IORef (IORef)
import Data.Text qualified as T
import Data.Time (diffUTCTime, getCurrentTime)
import Halogen.JSBits (Inert (..), JSText, Safety (..), browserJS, fromJSText, inBrowser, toJSText)
import Halogen.JSBits.Promise (Promise (..), wait)
import Halogen.VDom.DOM.Monad.Class (MonadBrowserDOM)
import Protolude hiding (find, wait)
import Test.Browser.Mount (makePresentation, slugs, startOn, startWith)
import Test.Browser.Text (completing, editorSelection, editorText, inputsSeen, insertText, markdown, problemsMarked, proposeText, selectText, setMarkdown, watchEditor)
import Test.Hspec.Halogen
import Wiki.App.Assistant (MonadAssistant)
import Wiki.App.Backend.Mem.State (MemState)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Route (Route (..))
import Wiki.App.Shell qualified as Shell
import Wiki.Core.SlideRows (Row (..), RowKey (..), Rows (..), assemble, cutRows, deleteRow, newRow)
import Wiki.Core.SlideRows qualified as SlideRows
import Wiki.Core.Slides (moveSlide)

$( browserJS
     ["jsbits/test-slides.js", "jsbits/test-files.js", "jsbits/test-search.js"]
     [ ("js_slide_fits", "wiki_test_slide_fits", Safe, [t|IO JSText|])
     , ("js_slide_focus", "wiki_test_slide_focus", Safe, [t|IO JSText|])
     , ("js_mermaid", "wiki_test_mermaid", Safe, [t|JSText -> IO ()|])
     , ("js_publications_start", "wiki_test_publications_start", Safe, [t|IO ()|])
     , ("js_slide_invariants", "wiki_test_slide_invariants", Safe, [t|IO JSText|])
     , ("js_slide_drag", "wiki_test_slide_drag", Safe, [t|Int -> Int -> Int -> Int -> Int -> Bool -> IO Int|])
     , ("js_open_rows", "wiki_test_open_rows", Safe, [t|IO JSText|])
     , ("js_row_count", "wiki_test_row_count", Safe, [t|IO Int|])
     , ("js_master_layout", "wiki_test_master_layout", Safe, [t|IO JSText|])
     , ("js_master_problems", "wiki_test_master_problems", Safe, [t|IO ()|])
     , ("js_publications", "wiki_test_publications", Safe, [t|IO Int|])
     , ("js_row_cursor_seen", "wiki_test_slide_row_cursor_seen", Safe, [t|Int -> IO Bool|])
     , ("js_row_caret", "wiki_test_slide_row_caret", Safe, [t|Int -> IO JSText|])
     , ("js_row_middle", "wiki_test_slide_row_middle", Safe, [t|Int -> IO Int|])
     , ("js_cm_selection", "wiki_test_cm_selection", Safe, [t|JSText -> IO JSText|])
     , ("js_cm_drag", "wiki_test_cm_drag", Safe, [t|JSText -> Int -> Int -> Int -> IO JSText|])
     , ("js_cm_double_click", "wiki_test_cm_double_click", Safe, [t|JSText -> JSText -> IO Bool|])
     , ("js_preview_to_end", "wiki_test_preview_to_end", Safe, [t|IO Double|])
     , ("js_preview_pane", "wiki_test_preview_pane", Safe, [t|Int -> IO JSText|])
     , ("js_row_key_then_click", "wiki_test_slide_row_key_then_click", Safe, [t|Int -> JSText -> Int -> IO JSText|])
     , ("js_preview_scaledPromise", "wiki_test_preview_scaled", Safe, [t|IO (Promise ())|])
     , ("js_preview_followedPromise", "wiki_test_preview_followed", Safe, [t|IO (Promise ())|])
     , ("js_preview_followed_last", "wiki_test_preview_followed_last", Safe, [t|IO Int|])
     , ("js_cursor_slides_start", "wiki_test_cursor_slides_start", Safe, [t|IO ()|])
     , ("js_cursor_slides", "wiki_test_cursor_slides", Safe, [t|IO JSText|])
     , ("js_input_shapes_start", "wiki_test_input_shapes_start", Safe, [t|IO ()|])
     , ("js_resize_loops_start", "wiki_test_resize_loops_start", Safe, [t|IO ()|])
     , ("js_resize_loops", "wiki_test_resize_loops", Safe, [t|IO Int|])
     , ("js_input_shapes", "wiki_test_input_shapes", Safe, [t|IO JSText|])
     , ("js_insert_then_click", "wiki_test_insert_then_click", Safe, [t|Int -> JSText -> Int -> JSText -> IO ()|])
     , ("js_preview_closed_width", "wiki_test_preview_closed_width", Safe, [t|IO Int|])
     , ("js_preview_no_anchoring", "wiki_test_preview_no_anchoring", Safe, [t|IO ()|])
     , ("js_preview_cards_width", "wiki_test_preview_cards_width", Safe, [t|IO Int|])
     , ("js_preview_alone", "wiki_test_preview_alone", Safe, [t|Int -> IO JSText|])
     , ("js_drop_filePromise", "wiki_test_drop_file", Safe, [t|JSText -> JSText -> JSText -> JSText -> IO (Promise ())|])
     , ("js_pastePromise", "wiki_test_paste", Safe, [t|JSText -> JSText -> JSText -> JSText -> JSText -> IO (Promise Bool)|])
     , ("js_row_text", "wiki_test_slide_row_text", Safe, [t|Int -> IO JSText|])
     , ("js_row_completion_ready", "wiki_test_slide_row_completion_ready", Safe, [t|Int -> IO Bool|])
     , ("js_row_select", "wiki_test_slide_row_select", Safe, [t|Int -> Int -> Int -> IO Bool|])
     , ("js_rows_late", "wiki_test_rows_late", Safe, [t|Int -> IO ()|])
     , ("js_row_selection", "wiki_test_slide_row_selection", Safe, [t|Int -> IO JSText|])
     , ("js_row_focused", "wiki_test_slide_row_focused", Safe, [t|Int -> IO Bool|])
     , ("js_stale_rows", "wiki_test_stale_rows", Safe, [t|JSText -> IO JSText|])
     , ("js_editor_script", "wiki_test_editor_script", Safe, [t|JSText -> IO ()|])
     , ("js_editor_arrives_rows_heldPromise", "wiki_test_editor_arrives_rows_held", Safe, [t|IO (Promise ())|])
     , ("js_rows_held", "wiki_test_rows_held", Safe, [t|IO Int|])
     , ("js_rows_release", "wiki_test_rows_release", Safe, [t|IO ()|])
     , ("js_fit_log_start", "wiki_test_fit_log_start", Safe, [t|IO ()|])
     , ("js_fit_log", "wiki_test_fit_log", Safe, [t|IO JSText|])
     , ("js_slide_cut", "wiki_test_slide_cut", Safe, [t|Int -> IO JSText|])
     , ("js_fit_hold", "wiki_test_fit_hold", Safe, [t|Bool -> IO ()|])
     , ("js_fit_releasePromise", "wiki_test_fit_release", Safe, [t|IO (Promise ())|])
     , ("js_viewport_rules", "wiki_test_viewport_rules", Safe, [t|IO JSText|])
     , ("js_search_focus", "wiki_test_search_focus", Safe, [t|IO JSText|])
     , ("js_search_marks", "wiki_test_search_marks", Safe, [t|IO JSText|])
     , ("js_search_panel_seen", "wiki_test_search_panel_seen", Safe, [t|IO Bool|])
     , ("js_card_sizes", "wiki_test_card_sizes", Safe, [t|Int -> IO JSText|])
     , ("js_card_listing", "wiki_test_card_listing", Safe, [t|Int -> IO JSText|])
     , ("js_card_paragraphs", "wiki_test_card_paragraphs", Safe, [t|Int -> IO JSText|])
     ]
 )

js_editor_arrives_rows_held :: IO ()
js_editor_arrives_rows_held = if inBrowser then wait =<< js_editor_arrives_rows_heldPromise else pure inert

js_drop_file :: JSText -> JSText -> JSText -> JSText -> IO ()
js_drop_file a1 a2 a3 a4 = if inBrowser then wait =<< js_drop_filePromise a1 a2 a3 a4 else pure inert

js_paste :: JSText -> JSText -> JSText -> JSText -> JSText -> IO Bool
js_paste a1 a2 a3 a4 a5 = if inBrowser then wait =<< js_pastePromise a1 a2 a3 a4 a5 else pure inert

js_fit_release :: IO ()
js_fit_release = if inBrowser then wait =<< js_fit_releasePromise else pure inert

-- | Let the preview's measures held back through, and wait until the
-- program has done with them: the measures are taken in an animation
-- frame, outside the program, and told to it then (test-slides.js's
-- wiki_test_fit_release settles after them); what the program makes of
-- them is 'waitQuiet''s.
fitRelease :: PageM s ()
fitRelease = unsafeIOToPageM js_fit_release >> waitQuiet

spec :: forall m -> (Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m) => Spec
-- The reads look once, with the program idle. Idle and not quiet: every
-- change of the text starts the draft's counted pause of two seconds
-- ("Wiki.App.View.Editor"'s draftDelay), which a quiet read would wait
-- for. What needs more than idle waits for quiet where it is read
-- ('waitQuiet'): a row's CodeMirror, which comes in a fork the program
-- waits for ('Wiki.App.Editor.Browser.whileAttaching'); the rows cut
-- again, the problems and the preview, which follow the check's and the
-- preview's counted pauses after the typing.
spec m = readsOnce Idle $ do
  it "lists the slides as rows, the cursor's open as the editor opens, each opened and closed by its header, several at once" $ runPage $ do
    -- The slides measured late, as on a slow machine: the headers found
    -- before are the ones there after.
    unsafeIOToPageM (js_fit_hold True)
    (ui, _) <- openDeck deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    (findAll ui ".editor-slides .slide-row-number" >>= traverse textContent) `shouldReturn` ["1.", "2.", "3.", "4."]
    -- The cursor starts under the title line, in the title slide's row.
    openTitles ui `shouldReturn` ["Deck"]
    headers <- findAll ui ".editor-slides .slide-row-toggle"
    editorFits `shouldReturn` replicate 4 "unmeasured"
    fitRelease
    editorFits `shouldReturn` replicate 4 "fits"
    traverse isAttached headers `shouldReturn` replicate 4 True
    watchEditor ui
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowHeader ui "Two" >>= (`getAttribute` "aria-expanded") >>= (`shouldBe` Just "true")
    rowHeader ui "Deck" >>= click
    openTitles ui `shouldReturn` ["Two"]
    -- Two's CodeMirror comes once the program is quiet.
    waitQuiet
    length <$> findAll ui ".editor-slides .cm-editor" `shouldReturn` 1
    rowHeader ui "Deck" >>= (`getAttribute` "aria-expanded") >>= (`shouldBe` Just "false")
    -- Rows change what is shown, never the text.
    inputsSeen ui `shouldReturn` 0
    markdown ui `shouldReturn` deck

  it "switches to the raw Markdown and back, which the browser keeps, changing no byte and opening the rows open before, of a text with carriage returns too" $ runPage $ do
    (ui, wiki) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    watchEditor ui
    modeButton ui "Raw" >>= click
    length <$> findAll ui ".editor-slides" `shouldReturn` 0
    editorText ui >>= shouldBeVisible
    modeButton ui "Raw" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    inputsSeen ui `shouldReturn` 0
    markdown ui `shouldReturn` deck
    -- The browser keeps the mode: the editor opened again is in it.
    again <- startOn m wiki helloEditor
    _ <- editorText again
    modeButton again "Raw" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    length <$> findAll again ".editor-slides" `shouldReturn` 0
    unmount again
    -- Back slide by slide: the rows open before open again.
    modeButton ui "Slides" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    markdown ui `shouldReturn` deck
    -- A text with carriage returns is cut into rows too, and either mode
    -- leaves every byte of it as it is.
    let returns = T.replace "\n" "\r\n" deck
    setMarkdown ui returns
    watchEditor ui
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    modeButton ui "Raw" >>= click
    modeButton ui "Slides" >>= click
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    inputsSeen ui `shouldReturn` 0
    markdown ui `shouldReturn` returns

  it "completes in the raw Markdown after a visit to the rows, and in a row slide by slide, one list in each mode" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    modeButton ui "Raw" >>= click
    editorText ui >>= shouldBeVisible
    selectText ui (lineEnd deck 7) (lineEnd deck 7)
    editorText ui >>= (`typeText` " :smi")
    -- CodeMirror opens its list after a delay of its own, on its own clock.
    eventually $ completing ui `shouldReturn` "active"
    length <$> findAll ui ".cm-tooltip-autocomplete" `shouldReturn` 1
    press "Escape"
    modeButton ui "Slides" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    text <- markdown ui
    rowSelect 1 (T.length (rowTextOf text 1)) (T.length (rowTextOf text 1))
    rowContent ui "One" >>= (`typeText` " :smi")
    -- CodeMirror opens its list after a delay of its own, on its own clock.
    eventually $ length <$> findAll ui ".editor-slides .cm-tooltip-autocomplete" `shouldReturn` 1
    length <$> findAll ui ".cm-tooltip-autocomplete" `shouldReturn` 1
    completing ui `shouldReturn` ""

  it "has one history: Ctrl+Z in a row takes back a change in another, which opens, and the row left closes; the others stay" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    -- Typed at the end of "First.".
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "x")
    let typed = T.replace "First." "First.x" deck
    markdown ui `shouldReturn` typed
    -- From row "Three", Ctrl+Z: the change in "One" is undone there, which
    -- takes the focus, "Three" closes, and "Deck" stays open.
    rowHeader ui "Three" >>= click
    openTitles ui `shouldReturn` ["Deck", "One", "Three"]
    rowSelect 3 2 2
    press "Control+z"
    markdown ui `shouldReturn` deck
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowFocused 1 `shouldReturn` True
    -- An undo inside the row with the focus closes nothing.
    rowContent ui "One" >>= (`typeText` "y")
    press "Control+z"
    markdown ui `shouldReturn` deck
    openTitles ui `shouldReturn` ["Deck", "One"]
    -- To a row that is closed: it opens, with the focus and the cursor at
    -- the change.
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "z")
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck"]
    rowSelect 0 2 2
    press "Control+z"
    markdown ui `shouldReturn` deck
    openTitles ui `shouldReturn` ["One"]
    -- One's CodeMirror, the row opened again by the undo, comes once the
    -- program is quiet.
    waitQuiet
    rowFocused 0 `shouldReturn` False
    rowSelection 1 `shouldReturn` (14, 14)
    -- The assistant writing in another row opens it, and closes none.
    proposeText ui (lineStart deck 15) (lineStart deck 15) "Proposed. "
    openTitles ui `shouldReturn` ["One", "Three"]
    rowFocused 1 `shouldReturn` True
    -- Ctrl+Z on a header is the history's too.
    rowHeader ui "One" >>= focus
    press "Control+z"
    markdown ui `shouldReturn` deck

  it "splits a row where a heading is typed and joins it again when the heading goes, after a pause, the editor with the focus kept, past an emoji" $ runPage $ do
    let titled = T.replace "# Deck" "# Deck 😀" deck
    (ui, _) <- openDeck titled
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    -- One's CodeMirror comes once the program is quiet.
    waitQuiet
    editor <- find ui ".editor-slides > li:nth-child(2) .cm-editor"
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "\n## Mid")
    let split = T.replace "First." "First.\n## Mid" titled
    markdown ui `shouldReturn` split
    -- The rows are cut again after the check's pause.
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck 😀", "One", "Mid", "Two", "Three"]
    -- The part above the cursor is a new row, open; the cursor's part has
    -- the editor it was typed in, still with the focus.
    openTitles ui `shouldReturn` ["Deck 😀", "One", "Mid"]
    find ui ".editor-slides > li:nth-child(3) .cm-editor" >>= (`shouldBeSameElement` editor)
    rowFocused 2 `shouldReturn` True
    rowText 2 `shouldReturn` "## Mid\n"
    -- Undone: the heading goes, and the rows join, in the same editor.
    undoUntil ui titled
    -- The rows are joined after the check's pause.
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck 😀", "One", "Two", "Three"]
    find ui ".editor-slides > li:nth-child(2) .cm-editor" >>= (`shouldBeSameElement` editor)
    -- The row above went from the list: the editor kept the focus.
    rowFocused 1 `shouldReturn` True

  it "keeps the rows below a row that leaves a code block, a spoiler or an HTML comment open, their editors and cursors, and says the presentation takes them in" $ runPage $ do
    (ui, _) <- openDeck deck
    for_ ["One", "Two", "Three"] $ \title -> rowHeader ui title >>= click
    openTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    -- The rows' CodeMirrors come once the program is quiet.
    waitQuiet
    two <- find ui ".editor-slides > li:nth-child(3) .cm-editor"
    three <- find ui ".editor-slides > li:nth-child(4) .cm-editor"
    rowSelect 3 3 5
    for_ ["```", "[[!spoiler]]{x}(Q)", "<!--"] $ \block -> do
      rowSelect 1 14 14
      rowContent ui "One" >>= (`typeText` ("\n\n" <> block))
      -- The rows' notes follow the check's pause.
      waitQuiet
      (findAll ui ".editor-slides .slide-row-part" >>= traverse textContent) `shouldReturn` ["part of slide 2", "part of slide 2"]
      rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
      find ui ".editor-slides > li:nth-child(3) .cm-editor" >>= (`shouldBeSameElement` two)
      find ui ".editor-slides > li:nth-child(4) .cm-editor" >>= (`shouldBeSameElement` three)
      rowText 2 `shouldReturn` rowTextOf deck 2
      rowText 3 `shouldReturn` rowTextOf deck 3
      rowSelection 3 `shouldReturn` (3, 5)
      markdown ui `shouldReturn` T.replace "First." ("First.\n\n" <> block) deck
      -- Marked on the line that opens the block, and there alone.
      let typed = T.replace "First." ("First.\n\n" <> block) deck
          opening = T.length (fst (T.breakOn block typed))
          openingEnd = opening + T.length (T.takeWhile (/= '\n') block)
      marked <- problemsMarked ui
      [(a, b) | (a, b, message) <- marked, "A code block, a box or an HTML block on this slide is not closed" `T.isPrefixOf` message] `shouldBe` [(opening, openingEnd)]
      -- Undone ('undoUntil': a loaded machine made four entries of the
      -- history of what is three on a fast one).
      undoUntil ui deck
      -- The notes go after the check's pause.
      waitQuiet
      length <$> findAll ui ".editor-slides .slide-row-part" `shouldReturn` 0

  it "has one history in both modes: Ctrl+Z in the raw Markdown takes back a change made in a row, and in a row one made in the raw Markdown" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "x")
    markdown ui `shouldReturn` T.replace "First." "First.x" deck
    modeButton ui "Raw" >>= click
    editorText ui >>= shouldBeVisible
    selectText ui 0 0
    press "Control+z"
    markdown ui `shouldReturn` deck
    selectText ui (lineEnd deck 11) (lineEnd deck 11)
    editorText ui >>= (`typeText` "y")
    markdown ui `shouldReturn` T.replace "Second." "Second.y" deck
    modeButton ui "Slides" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 3 3
    press "Control+z"
    markdown ui `shouldReturn` deck

  it "drops a cut of an older text and keeps the typing, the next cut coming after it" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "x")
    -- A cut of the text before the keystroke, arriving late: not taken.
    perform (fromJSText <$> js_stale_rows (toJSText deck)) `shouldReturn` "[false,false]"
    let typed = T.replace "First." "First.x" deck
    markdown ui `shouldReturn` typed
    rowContent ui "One" >>= (`typeText` "\n## Late")
    -- The rows are cut again after the check's pause.
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "One", "Late", "Two", "Three"]
    markdown ui `shouldReturn` T.replace "First." "First.x\n## Late" deck

  it "counts a row's problems on its header, and takes the cursor to a problem in a closed row, which opens, past an emoji" $ runPage $ do
    let broken = T.intercalate "\n" ["# Deck 😀", "", "## One", "", "Fine.", "", "## Two", "", "Half: $\\frac{1}$ here.", "", "## Three", "", "Fine."]
    (ui, _) <- openDeck broken
    (findAll ui ".editor-slides .slide-row-problems" >>= traverse textContent) `shouldReturn` ["1 problem"]
    -- The cursor starts in "One", under the title line.
    openTitles ui `shouldReturn` ["One"]
    find ui ".editor-problems" >>= click
    openTitles ui `shouldReturn` ["One", "Two"]
    -- Two's CodeMirror, the row opened, takes the focus once the program is
    -- quiet.
    waitQuiet
    rowFocused 2 `shouldReturn` True
    (a, b) <- rowSelection 2
    shown <- rowText 2
    T.take (b - a) (T.drop a shown) `shouldSatisfy` T.isInfixOf "frac"

  it "folds a spoiler's section and a block spoiler in an open row, and unfolds them" $ runPage $ do
    let quiz = T.intercalate "\n" ["# Deck", "", "## Quiz", "", "### [[!spoiler]] Question", "", "Hidden answer.", "", "[[!spoiler]]{a}(The answer)", "Forty-two.", "[[/spoiler]]{a}", "", "## Next", "", "Text."]
    (ui, _) <- openDeck quiz
    -- The cursor starts in "Quiz", which is open.
    openTitles ui `shouldReturn` ["Quiz"]
    let markers = do
          found <- findAll ui ".editor-slides .cm-foldGutter .cm-wiki-fold-open"
          length found `shouldBe` 2
          pure found
    -- The block spoiler, by its marker, and open again by its mark.
    markers >>= traverse_ click . (`atMay` 1)
    length <$> findAll ui ".editor-slides .cm-wiki-folded" `shouldReturn` 1
    rowContent ui "Quiz" >>= textContent >>= (`shouldSatisfy` (not . T.isInfixOf "Forty-two."))
    find ui ".editor-slides .cm-wiki-folded" >>= click
    length <$> findAll ui ".editor-slides .cm-wiki-folded" `shouldReturn` 0
    -- The heading spoiler's section.
    markers >>= traverse_ click . head
    rowContent ui "Quiz" >>= textContent >>= (`shouldSatisfy` (not . T.isInfixOf "Hidden answer."))
    find ui ".editor-slides .cm-wiki-folded" >>= click
    rowContent ui "Quiz" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Hidden answer.")
    markdown ui `shouldReturn` quiz

  it "draws the rows' headers before CodeMirror is there, not to be opened, and without the editor's script shows the Markdown with a note" $ runPage $ do
    unsafeIOToPageM (js_editor_script (toJSText "hold"))
    (ui, wiki) <- openDeckWith False deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    (findAll ui ".editor-slides .slide-row-toggle" >>= traverse (`getProperty` "disabled")) `shouldReturn` replicate 4 "true"
    perform (js_editor_script (toJSText "as-is"))
    -- The test let the held editor through: its arrival, which the program was
    -- given no promise of, is told to it by an event.
    eventually $ (findAll ui ".editor-slides .slide-row-toggle" >>= traverse (`getProperty` "disabled")) `shouldReturn` replicate 4 "false"
    openTitles ui `shouldReturn` ["Deck"]
    unmount ui
    unsafeIOToPageM (js_editor_script (toJSText "absent"))
    bare <- startOn m wiki helloEditor
    find bare ".editor-slides-note" >>= (`shouldHaveText` "Slide by slide needs the editor's script, which this page has not loaded: the presentation is shown as its Markdown.")
    length <$> findAll bare ".editor-slides" `shouldReturn` 0
    find bare ".editor-text" >>= shouldBeVisible
    unsafeIOToPageM (js_editor_script (toJSText "as-is"))

  it "shows the cursor's slide in the preview, and in the raw Markdown the whole deck or one slide" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    find ui ".editor-side-by-side" >>= click
    -- The preview follows.
    waitQuiet
    cardTitles ui `shouldReturn` ["Deck"]
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowSelect 2 1 1
    waitQuiet
    cardTitles ui `shouldReturn` ["Two"]
    find ui ".editor-preview .slide-frame:not(.slide-offstage) .slide-number" >>= (`shouldHaveText` "3 / 4")
    modeButton ui "Raw" >>= click
    waitQuiet
    cardTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    find ui ".editor-one-slide" >>= click
    waitQuiet
    cardTitles ui `shouldReturn` ["Two"]

  -- WP5.149. Each step is followed as a move of the cursor is (the card
  -- brought into view: slide-fit.js's follow, outside the program), and
  -- measures no card again, though the slides' notes, and so the height
  -- of the preview's cards, differ (round 1 of #436's review: the cards'
  -- element growing measured every card; seen failing so, with three
  -- measures).
  it "flips through the slides in the preview with its buttons and the arrows, nothing else changing, and shows the cursor's slide again when the text takes the focus" $ runPage $ do
    (ui, _) <- openDeck browseDeck
    find ui ".editor-side-by-side" >>= click
    waitQuiet
    cardTitles ui `shouldReturn` ["Deck"]
    text <- markdown ui
    selection <- editorSelection ui
    let forward = find ui ".editor-preview .slides-preview-controls .deck-embed-forward"
        position = find ui ".editor-preview .slides-preview-controls .deck-embed-position"
    unsafeIOToPageM js_fit_log_start
    followedAfter (forward >>= click) `shouldReturn` 2
    followedAfter (forward >>= click) `shouldReturn` 3
    cardTitles ui `shouldReturn` ["Two"]
    position >>= (`shouldHaveText` "3 / 4")
    -- The last slide: "after" disabled, and the arrows still work.
    forward >>= click
    cardTitles ui `shouldReturn` ["Three"]
    forward >>= (`getProperty` "disabled") >>= (`shouldBe` "true")
    followedAfter (press "ArrowLeft") `shouldReturn` 3
    cardTitles ui `shouldReturn` ["Two"]
    position >>= (`shouldHaveText` "3 / 4")
    -- Nothing else changed: the text, the cursor, the rows open, the
    -- measures.
    markdown ui `shouldReturn` text
    editorSelection ui `shouldReturn` selection
    openTitles ui `shouldReturn` ["Deck"]
    fitTimes `shouldReturn` []
    -- A click in the open row's text, in the cursor's slide: that slide
    -- again, brought into view.
    followedAfter (find ui ".editor-slides .slide-row.open .cm-content" >>= click) `shouldReturn` 1
    cardTitles ui `shouldReturn` ["Deck"]
    position >>= (`shouldHaveText` "1 / 4")
    -- A key typed there, then a step before the preview shows the new
    -- text: the new text keeps the slide browsed to.
    press "x"
    followedAfter (forward >>= click) `shouldReturn` 2
    cardTitles ui `shouldReturn` ["One"]
    position >>= (`shouldHaveText` "2 / 4")
    -- In the raw Markdown, one slide, the cursor's (the title's): a step,
    -- then a click in the text's first line, in the same slide, brings it
    -- back. The master's text took the focus.
    modeButton ui "Raw" >>= click
    find ui ".editor-one-slide" >>= click
    waitQuiet
    cardTitles ui `shouldReturn` ["Deck"]
    followedAfter (forward >>= click) `shouldReturn` 2
    cardTitles ui `shouldReturn` ["One"]
    followedAfter (find ui ".editor-cm .cm-content .cm-line" >>= click) `shouldReturn` 1
    cardTitles ui `shouldReturn` ["Deck"]
    -- The focus on a link in the slide shown: each arrow is a step, though
    -- the step hides the link (round 1 of #436's review: the focus went
    -- to the page's body, and the second arrow did nothing).
    followedAfter (forward >>= click) `shouldReturn` 2
    find ui ".editor-preview .slide-frame:not(.slide-offstage) .slide-body a" >>= focus
    followedAfter (press "ArrowRight") `shouldReturn` 3
    followedAfter (press "ArrowRight") `shouldReturn` 4
    cardTitles ui `shouldReturn` ["Three"]

  it "disables the toolbar's commands while no row is open, and runs them in the row with the cursor" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowHeader ui "Deck" >>= click
    openTitles ui `shouldReturn` []
    bold <- find ui ".editor-toolbar button.tool[aria-label=\"Bold\"]"
    getProperty bold "disabled" `shouldReturn` "true"
    rowHeader ui "Two" >>= click
    getProperty bold "disabled" `shouldReturn` "false"
    rowSelect 2 8 15
    click bold
    markdown ui `shouldReturn` T.replace "Second." "**Second.**" deck
    rowText 2 `shouldReturn` "## Two\n\n**Second.**\n"

  it "moves a slide with Alt+Up and Alt+Down from its header and from its text, one step each that one undo takes back, the editors, cursors and focus kept, the title slide staying first" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    -- From the header.
    rowHeader ui "Two" >>= focus
    press "Alt+ArrowUp"
    let up = moveSlide 2 1 deck
    markdown ui `shouldReturn` up
    rowTitles ui `shouldReturn` ["Deck", "Two", "One", "Three"]
    openTitles ui `shouldReturn` ["Deck", "Two"]
    status ui `shouldReturn` "Slide 2, 'Two' moved to 2 of 4"
    -- Up again would put it above the title slide: no move.
    press "Alt+ArrowUp"
    markdown ui `shouldReturn` up
    press "Alt+ArrowDown"
    markdown ui `shouldReturn` deck
    press "Control+z"
    markdown ui `shouldReturn` up
    press "Control+z"
    markdown ui `shouldReturn` deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    -- From the text, with "Three" open below: the moved row keeps its
    -- editor, its cursor and the focus, and so does the other.
    rowHeader ui "Three" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two", "Three"]
    -- Three's CodeMirror comes once the program is quiet.
    waitQuiet
    two <- find ui ".editor-slides > li:nth-child(3) .cm-editor"
    three <- find ui ".editor-slides > li:nth-child(4) .cm-editor"
    rowSelect 3 2 4
    rowSelect 2 3 5
    press "Alt+ArrowDown"
    let down = moveSlide 2 3 deck
    markdown ui `shouldReturn` down
    rowTitles ui `shouldReturn` ["Deck", "One", "Three", "Two"]
    find ui ".editor-slides > li:nth-child(4) .cm-editor" >>= (`shouldBeSameElement` two)
    find ui ".editor-slides > li:nth-child(3) .cm-editor" >>= (`shouldBeSameElement` three)
    rowFocused 3 `shouldReturn` True
    rowSelection 3 `shouldReturn` (3, 5)
    rowSelection 2 `shouldReturn` (2, 4)
    -- Undone in the row: back, the same editors.
    press "Control+z"
    markdown ui `shouldReturn` deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    find ui ".editor-slides > li:nth-child(3) .cm-editor" >>= (`shouldBeSameElement` two)
    -- And redone from the raw Markdown's history.
    modeButton ui "Raw" >>= click
    selectText ui 0 0
    press "Control+y"
    markdown ui `shouldReturn` down
    modeButton ui "Slides" >>= click
    rowTitles ui `shouldReturn` ["Deck", "One", "Three", "Two"]

  it "moves a slide dragged by its handle before or after the row it is dropped on, and gives no handle to the title slide" $ runPage $ do
    (ui, _) <- openDeck deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    handles <- do
      found <- findAll ui ".editor-slides .slide-row-handle"
      length found `shouldBe` 3
      pure found
    -- Dropped on the upper half of a header: before that row.
    target <- rowHeader ui "Three"
    traverse_ (`dragTo` target) (head handles)
    markdown ui `shouldReturn` moveSlide 1 2 deck
    press "Control+z"
    markdown ui `shouldReturn` deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    -- Dropped low on a row: after it.
    below <- find ui ".editor-slides > li:nth-child(4) .slide-row-add"
    findAll ui ".editor-slides .slide-row-handle" >>= traverse_ (`dragTo` below) . head
    markdown ui `shouldReturn` moveSlide 1 3 deck
    length <$> findAll ui ".editor-slides .drop-before, .editor-slides .drop-after" `shouldReturn` 0

  it "deletes a slide without asking, one step: the next row's header takes the focus, and Ctrl+Z brings the row back, open as it was" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowDelete ui "Two" >>= click
    let cut = fst (cutRows (RowKey 0) deck)
        deleted = maybe deck (assemble . fst) (deleteRow 2 cut)
    markdown ui `shouldReturn` deleted
    rowTitles ui `shouldReturn` ["Deck", "One", "Three"]
    status ui `shouldReturn` "Slide 3, 'Two' deleted. Ctrl+Z brings it back."
    -- The focus on "Three"'s header: Ctrl+Z there. The rows read once the
    -- program is quiet, as in the example below that brings a slide back
    -- through many undos.
    press "Control+z"
    markdown ui `shouldReturn` deck
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    openTitles ui `shouldReturn` ["Deck", "Two"]
    -- The title slide has no delete button.
    length <$> findAll ui ".editor-slides .slide-row-delete" `shouldReturn` 3

  it "adds a slide after the row last typed in, and at the end by a row's +, open with its title selected and the focus in it" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 3 3
    find ui ".editor-new-slide" >>= click
    let cut = fst (cutRows (RowKey 0) deck)
        added = assemble (fst (newRow (RowKey 9) "New slide" 2 cut))
    markdown ui `shouldReturn` added
    rowTitles ui `shouldReturn` ["Deck", "One", "New slide", "Two", "Three"]
    openTitles ui `shouldReturn` ["Deck", "One", "New slide"]
    -- The new row's CodeMirror takes the focus once the program is quiet.
    waitQuiet
    rowFocused 2 `shouldReturn` True
    status ui `shouldReturn` "Slide 3, 'New slide' added."
    openRowContent ui >>= (`typeText` "Mine")
    markdown ui `shouldReturn` T.replace "## New slide" "## Mine" added
    -- The typing taken back, then the new slide.
    undoUntil ui deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    -- At the end, by the last row's "+".
    find ui ".editor-slides > li:nth-child(4) .slide-row-add" >>= click
    markdown ui `shouldReturn` assemble (fst (newRow (RowKey 9) "New slide" 4 cut))
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three", "New slide"]

  it "says in its live region where an undo took the cursor" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "x")
    rowSelect 0 2 2
    press "Control+z"
    status ui `shouldReturn` "Undo in slide 2, 'One'"

  it "keeps a draft through a reopened editor in either mode" $ runPage $ do
    (ui, wiki) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "x")
    let typed = T.replace "First." "First.x" deck
    keepDraft ui
    again <- startOn m wiki helloEditor
    -- CodeMirror comes in a fork the program waits for.
    waitQuiet
    markdown again `shouldReturn` typed
    rowTitles again `shouldReturn` ["Deck", "One", "Two", "Three"]
    modeButton again "Raw" >>= click
    selectText again (lineEnd typed 11) (lineEnd typed 11)
    editorText again >>= (`typeText` "y")
    let both = T.replace "Second." "Second.y" typed
    keepDraft again
    third <- startOn m wiki helloEditor
    waitQuiet
    markdown third `shouldReturn` both
    modeButton third "Slides" >>= click
    rowTitles third `shouldReturn` ["Deck", "One", "Two", "Three"]
    rowHeader third "Two" >>= click
    -- Two's CodeMirror comes once the program is quiet.
    waitQuiet
    rowText 2 `shouldReturn` "## Two\n\nSecond.y\n"

  it "mounts no row's editor for sixty slides but the one the cursor starts in, and one more for each header clicked" $ runPage $ do
    let sixty = T.intercalate "\n\n" ("# Sixty" : concat [["## Slide " <> show n, "Text " <> show n <> "."] | n <- [1 .. 59 :: Int]])
    (ui, _) <- openDeck sixty
    length <$> rowTitles ui `shouldReturn` 60
    openTitles ui `shouldReturn` ["Slide 1"]
    length <$> findAll ui ".editor-slides .cm-editor" `shouldReturn` 1
    length <$> findAll ui ".editor-form .cm-editor" `shouldReturn` 2
    rowHeader ui "Slide 1" >>= click
    length <$> findAll ui ".editor-slides .cm-editor" `shouldReturn` 0
    rowHeader ui "Slide 40" >>= click
    -- Slide 40's CodeMirror comes once the program is quiet.
    waitQuiet
    length <$> findAll ui ".editor-slides .cm-editor" `shouldReturn` 1

  it "keeps the title line's mark in the first row" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowSelect 0 0 0
    press "Backspace"
    press "Delete"
    press "Delete"
    markdown ui >>= (`shouldSatisfy` T.isPrefixOf "# ")
    rowText 0 >>= (`shouldSatisfy` T.isPrefixOf "# ")

  it "keeps the title line's mark in the row that starts the text, whichever row that is after a split or a join, and nowhere else" $ runPage $ do
    -- The rows' editors come late, as on a slow machine: a row is shown
    -- open before its CodeMirror is there to select in.
    unsafeIOToPageM (js_rows_late 300)
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    -- A heading typed under the title: after the pause the editor it was
    -- typed in holds the new slide, which no longer starts the text.
    rowSelect 0 14 14
    rowContent ui "Deck" >>= (`typeText` "\n## New")
    -- The rows are cut again after the check's pause.
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "New", "One", "Two", "Three"]
    rowFocused 1 `shouldReturn` True
    openRowContent ui >>= (`typeText` "s")
    markdown ui `shouldReturn` T.replace "By me." "By me.\n## News" deck
    unsafeIOToPageM (js_rows_late 0)
    unmount ui
    -- "One" joined to the title slide, its heading taken away in its own
    -- editor, which then starts the text and keeps the mark.
    (joined, _) <- openDeck deck
    rowHeader joined "Deck" >>= click
    rowHeader joined "One" >>= click
    openTitles joined `shouldReturn` ["One"]
    -- One's CodeMirror comes once the program is quiet.
    waitQuiet
    editor <- find joined ".editor-slides > li:nth-child(2) .cm-editor"
    rowSelect 1 0 7
    press "Backspace"
    -- The rows are joined after the check's pause.
    waitQuiet
    rowTitles joined `shouldReturn` ["Deck", "Two", "Three"]
    find joined ".editor-slides > li:nth-child(1) .cm-editor" >>= (`shouldBeSameElement` editor)
    rowSelect 0 0 0
    press "Backspace"
    press "Delete"
    press "Delete"
    markdown joined >>= (`shouldSatisfy` T.isPrefixOf "# ")
    rowText 0 >>= (`shouldSatisfy` T.isPrefixOf "# ")

  it "leaves a file dropped or pasted in a row to the editor, which attaches it at the cursor, and puts in neither the file's text nor its name; names the row's text by its slide's title" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowSelect 0 14 14
    -- CodeMirror would read the dropped file, put its text where it was
    -- dropped and select it, and the editor's link would take its place
    -- there, not at the cursor.
    perform (dropFile ".editor-slides .slide-row.open .cm-content" "notes.txt" "text/plain" "aGVsbG8K")
    let dropped = T.replace "By me." "By me.[notes.txt](attachment:notes.txt)" deck
    -- The file stored, and its link written.
    waitQuiet
    markdown ui `shouldReturn` dropped
    settle
    markdown ui `shouldReturn` dropped
    prevented <- perform (pasteFile ".editor-slides .slide-row.open .cm-content" "pasted.txt" "pasted.txt" "text/plain" "aGVsbG8K")
    prevented `shouldBe` True
    let pasted = T.replace "By me." "By me.[notes.txt](attachment:notes.txt)[pasted.txt](attachment:pasted.txt)" deck
    waitQuiet
    markdown ui `shouldReturn` pasted
    settle
    markdown ui `shouldReturn` pasted
    named <- find ui ".editor-slides .slide-row.open .cm-content" >>= (`getAttribute` "aria-labelledby")
    find ui ("#" <> fromMaybe "none" named) >>= (`shouldHaveText` "Deck")

  it "marks in a row without the focus the editor's selection, the one the assistant is given, and not a selection the row kept from before" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    let kept = T.concat <$> (findAll ui ".editor-slides .cm-wiki-kept-selection" >>= traverse textContent)
    rowSelect 0 2 6
    find ui ".editor-new-slide" >>= focus
    -- The marks follow the focus by CodeMirror's own timer (below).
    eventually $ kept `shouldReturn` "Deck"
    -- Selected in "One" since: "Deck" keeps its own selection, which is
    -- no longer the editor's.
    rowSelect 1 8 14
    find ui ".editor-new-slide" >>= focus
    eventually $ kept `shouldReturn` "First."
    -- In the text again, the browser shows the selection itself. The
    -- marks follow the focus by CodeMirror's own timer (it tells its
    -- plugins of a change of the focus ten milliseconds after it), which
    -- nothing of the program's or the browser's signals: a named wait.
    rowSelect 1 8 14
    eventually $ kept `shouldReturn` ""

  it "takes back a selection with Ctrl+U in a row, from the one history, and indents with Tab" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowSelect 0 8 8
    rowSelect 0 10 12
    press "Control+u"
    rowSelection 0 `shouldReturn` (8, 8)
    press "Tab"
    markdown ui `shouldReturn` T.replace "By me." "  By me." deck
    rowFocused 0 `shouldReturn` True

  -- The completion of the wiki's own markers is Test.Browser.Complete's,
  -- in the raw Markdown; a row asks the master's text where its cursor is,
  -- and offers a presentation's markers.
  it "completes a presentation's marker in a row, writing its end marker with the cursor between" $ runPage $ do
    (ui, _) <- openDeck deck
    -- A row below the first, whose lines are not the master's.
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 14 14
    row <- openRowContent ui
    typeText row "\n\n[[!no"
    -- CodeMirror opens its list after a delay of its own, on its own clock.
    eventually $ (findAll ui ".editor-slides .cm-tooltip-autocomplete .cm-completionLabel" >>= traverse textContent) `shouldReturn` ["[[!notes]]"]
    -- The list takes keys once shown a moment (CodeMirror's interactionDelay).
    eventually $ unsafeIOToPageM (js_row_completion_ready 1) `shouldReturn` True
    press "Enter"
    typeText row "Say hello."
    markdown ui `shouldReturn` T.replace "First." "First.\n\n[[!notes]]\nSay hello.\n[[/notes]]" deck

  it "completes a link to a page in a row, as in the raw Markdown" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 14 14
    row <- openRowContent ui
    typeText row " See [[not"
    -- CodeMirror opens its list after a delay of its own, on its own clock.
    eventually $ (findAll ui ".editor-slides .cm-tooltip-autocomplete .cm-completionLabel" >>= traverse textContent) `shouldReturn` ["Notes on Haskell"]
    -- The list takes keys once shown a moment (CodeMirror's interactionDelay).
    eventually $ unsafeIOToPageM (js_row_completion_ready 1) `shouldReturn` True
    press "Enter"
    typeText row " too."
    markdown ui `shouldReturn` T.replace "First." "First. See [[Notes on Haskell]] too." deck

  -- The cases of Enter in a list and a box are Test.Browser.Editor's, in
  -- the raw Markdown; a row binds the same Enter.
  it "continues a list on Enter in a row, and leaves it on Enter on an empty item" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowSelect 0 14 14
    row <- openRowContent ui
    typeText row "\n\n- one"
    press "Enter"
    typeText row "two"
    traverse_ press ["Enter", "Enter", "Enter"]
    typeText row "After."
    markdown ui `shouldReturn` T.replace "By me." "By me.\n\n- one\n- two\n\nAfter." deck

  -- A row's own text does not hold a fence a row above left open; the
  -- master's does, and Enter reads it there.
  it "breaks the line alone on Enter in a row that a fence left open above makes code" $ runPage $ do
    let quoted = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "> ", "", "- code"]
    (ui, _) <- openDeck quoted
    for_ ["One", "Two"] $ \title -> rowHeader ui title >>= click
    openTitles ui `shouldReturn` ["Deck", "One", "Two"]
    rowSelect 1 14 14
    rowContent ui "One" >>= (`typeText` "\n\n```")
    -- The rows' notes follow the check's pause.
    waitQuiet
    (findAll ui ".editor-slides .slide-row-part" >>= traverse textContent) `shouldReturn` ["part of slide 2"]
    -- At the end of "> ", and after "- code", in "Two".
    rowSelect 2 10 10
    press "Enter"
    rowSelect 2 19 19
    press "Enter"
    markdown ui `shouldReturn` T.replace "- code" "- code\n" (T.replace "> \n" "> \n\n" (T.replace "First." "First.\n\n```" quoted))

  it "scrolls to the cursor of the row an undo takes it to, the editor's own text being hidden" $ runPage $ do
    let long = T.intercalate "\n\n" ("# Long" : concat [["## S" <> show i, T.intercalate "\n\n" (replicate 8 "A paragraph of its own.")] | i <- [1 .. 30 :: Int]])
    (ui, _) <- openDeck long
    rowHeader ui "S30" >>= click
    openTitles ui `shouldReturn` ["S1", "S30"]
    -- S30's CodeMirror comes once the program is quiet.
    waitQuiet
    end <- T.length <$> (rowText 30 >>= \t -> t <$ (t `shouldSatisfy` (not . T.null)))
    rowSelect 30 end end
    openRowContent ui >>= (`typeText` "x")
    markdown ui `shouldReturn` long <> "x"
    rowContent ui "S1" >>= click
    rowCursorSeen 30 `shouldReturn` False
    press "Control+z"
    markdown ui `shouldReturn` long
    rowCursorSeen 30 `shouldReturn` True

  it "gives the focus to the row an undo or a redo takes the cursor to when it takes away the row the focus was in, opening it when it is closed" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    rowSelect 1 3 3
    find ui ".editor-new-slide" >>= click
    let added = ["Deck", "One", "New slide", "Two", "Three"]
    rowTitles ui `shouldReturn` added
    -- The new row's CodeMirror takes the focus once the program is quiet.
    waitQuiet
    slideFocus `shouldReturn` "text 2"
    -- From the keyboard alone: each key reaches the history.
    press "Control+z"
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    slideFocus `shouldReturn` "text 1"
    press "Control+y"
    rowTitles ui `shouldReturn` added
    -- The new row back, which takes the focus once its CodeMirror is there.
    waitQuiet
    slideFocus >>= (`shouldSatisfy` T.isPrefixOf "text ")
    press "Control+z"
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    markdown ui `shouldReturn` deck
    slideFocus >>= (`shouldSatisfy` T.isPrefixOf "text ")
    -- The redo of a delete, with the focus in the deleted row's text: the
    -- row the cursor goes to is closed, and opens with the focus.
    rowHeader ui "One" >>= click
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowDelete ui "Two" >>= click
    rowTitles ui `shouldReturn` ["Deck", "One", "Three"]
    -- The undo takes the cursor back to "One", where it was before the
    -- delete: that row opens with the focus, and "Two" comes back open.
    press "Control+z"
    -- The rows come back, and One's CodeMirror, the row opened by the
    -- undo, takes the focus once the program is quiet.
    waitQuiet
    openTitles ui `shouldReturn` ["Deck", "One", "Two"]
    slideFocus `shouldReturn` "text 1"
    rowContent ui "Two" >>= click
    press "Control+y"
    rowTitles ui `shouldReturn` ["Deck", "One", "Three"]
    waitQuiet
    slideFocus >>= (`shouldSatisfy` T.isPrefixOf "text ")
    press "Control+z"
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]

  it "brings a slide deleted open back open through any number of undos and redos, and back closed when it was closed as it went" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowDelete ui "Two" >>= click
    rowTitles ui `shouldReturn` ["Deck", "One", "Three"]
    -- Each step's rows read once the program is quiet. Read at idle right
    -- after Ctrl+Z, on a loaded machine, "Two" was once back in the list
    -- but closed, with three fibers waiting. The cause is not known: a
    -- row's open state is the editor's ('openRows'), not its CodeMirror's
    -- attach, so it was not a row on its way to open. Thirty undos and
    -- redos back to back, read at idle, did not show it again.
    for_ [1 :: Int, 2, 3] $ \_ -> do
      press "Control+z"
      waitQuiet
      openTitles ui `shouldReturn` ["Deck", "Two"]
      press "Control+y"
      waitQuiet
      rowTitles ui `shouldReturn` ["Deck", "One", "Three"]
    press "Control+z"
    waitQuiet
    openTitles ui `shouldReturn` ["Deck", "Two"]
    -- Closed, then taken away by the redo: it comes back closed.
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck"]
    press "Control+y"
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "One", "Three"]
    press "Control+z"
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    openTitles ui `shouldReturn` ["Deck"]

  it "shows the textarea until CodeMirror is in place, the typing there cut into rows, and the Markdown with the note when CodeMirror's module fails to load" $ runPage $ do
    unsafeIOToPageM (js_editor_script (toJSText "hold"))
    (ui, wiki) <- openDeckWith False deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    area <- find ui ".editor-text"
    shouldBeVisible area
    focus area
    press "Control+End"
    typeText area "\n\n## Four"
    perform (js_editor_script (toJSText "as-is"))
    -- The test let the held editor through: its arrival, which the program was
    -- given no promise of, is told to it by an event.
    eventually $ rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three", "Four"]
    markdown ui `shouldReturn` deck <> "\n\n## Four"
    unmount ui
    unsafeIOToPageM (js_editor_script (toJSText "fail"))
    failed <- startOn m wiki helloEditor
    -- The editor's module fails to load, which the program waits for.
    waitQuiet
    find failed ".editor-slides-note" >>= (`shouldHaveText` "Slide by slide needs the editor's script, which this page has not loaded: the presentation is shown as its Markdown.")
    length <$> findAll failed ".editor-slides" `shouldReturn` 0
    find failed ".editor-text" >>= shouldBeVisible
    unsafeIOToPageM (js_editor_script (toJSText "as-is"))

  it "opens a closed row that an undo or a toolbar command takes the cursor to, though its text had the focus last" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowSelect 2 15 15
    openRowContent ui >>= (`typeText` "x")
    markdown ui `shouldReturn` T.replace "Second." "Second.x" deck
    -- Closed by its header, which keeps the focus: Ctrl+Z there.
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck"]
    press "Control+z"
    markdown ui `shouldReturn` deck
    openTitles ui `shouldReturn` ["Deck", "Two"]
    -- Two's CodeMirror, the row opened by the undo, takes the focus once the
    -- program is quiet.
    waitQuiet
    rowFocused 2 `shouldReturn` True
    -- Selected, closed, and made bold from the toolbar.
    rowSelect 2 8 15
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck"]
    find ui ".editor-toolbar button.tool[aria-label=\"Bold\"]" >>= click
    markdown ui `shouldReturn` T.replace "Second." "**Second.**" deck
    openTitles ui `shouldReturn` ["Deck", "Two"]

  it "opens a closed row that the next problem is in, though its text had the focus last" $ runPage $ do
    let broken = T.intercalate "\n" ["# Deck", "", "## One", "", "Fine.", "", "## Two", "", "Half: $\\frac{1}$ here.", "", "## Three", "", "Fine."]
    (ui, _) <- openDeck broken
    openTitles ui `shouldReturn` ["One"]
    find ui ".editor-problems" >>= (`shouldHaveText` "1 problem")
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["One", "Two"]
    rowSelect 2 0 0
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["One"]
    find ui ".editor-problems" >>= click
    openTitles ui `shouldReturn` ["One", "Two"]
    -- Two's CodeMirror, the row opened, takes the focus once the program is
    -- quiet.
    waitQuiet
    rowFocused 2 `shouldReturn` True

  it "counts on its row a diagram's failure that comes after the slides were measured, and no longer once the diagram is fixed" $ runPage $ do
    let drawn = T.intercalate "\n" ["# Deck", "", "## One", "", "```mermaid", "graph LR", "  a -->", "```", "", "## Two", "", "Second."]
        rowProblems ui = findAll ui ".editor-slides .slide-row-problems" >>= traverse textContent
    unsafeIOToPageM (js_mermaid (toJSText "hold"))
    (ui, _) <- openDeck drawn
    editorFits >>= (`shouldSatisfy` \fits -> length fits == 3 && all (/= "unmeasured") fits)
    rowProblems ui `shouldReturn` []
    unsafeIOToPageM (js_mermaid (toJSText "as-is"))
    -- Mermaid's bundle is fetched the first time a diagram is drawn.
    -- The diagram held is drawn by the test's own call, which the program does
    -- not wait for.
    eventuallyWithin 15000 $ find ui ".editor-problems" >>= (`shouldHaveText` "1 problem")
    rowProblems ui `shouldReturn` ["1 problem"]
    -- Fixed in its row.
    openTitles ui `shouldReturn` ["One"]
    rowSelect 1 35 35
    openRowContent ui >>= (`typeText` " b")
    markdown ui `shouldReturn` T.replace "  a -->" "  a --> b" drawn
    -- The diagram drawn again, which the program waits for, and the check
    -- after the typing.
    waitQuiet
    rowProblems ui `shouldReturn` []
    length <$> findAll ui ".editor-problems" `shouldReturn` 0

  it "measures a slide again when its diagram draws after the slides were measured, with nothing else changing" $ runPage $ do
    -- A diagram tall enough to cut its slide, held until every slide is
    -- measured without it: the slide fits then.
    let tall = T.intercalate "\n" ["# Deck", "", "## Diagram", "", "Above it.", "", "```mermaid", "graph TD", T.intercalate "\n" ["  N" <> show i <> " --> N" <> show (i + 1) | i <- [1 .. 12 :: Int]], "```"]
    unsafeIOToPageM js_fit_log_start
    unsafeIOToPageM (js_mermaid (toJSText "hold"))
    (ui, _) <- openDeck tall
    previewFits ui `shouldReturn` ["fits", "fits"]
    editorFits `shouldReturn` ["fits", "fits"]
    before <- fitLog
    [d.drawn | d <- before, d.diagrams > 0] `shouldSatisfy` (\drawn -> not (null drawn) && all (== 0) drawn)
    -- The diagram drawn, and nothing else: no keystroke, no other slide
    -- shown. The watch of the cards measures again by itself.
    unsafeIOToPageM (js_mermaid (toJSText "as-is"))
    -- The diagram held is drawn by the test's own call, which the program does
    -- not wait for.
    eventuallyWithin 15000 $ length <$> findAll ui ".editor-preview .wiki-mermaid svg" `shouldReturn` 1
    -- The slides measured again: the measure is taken in a frame and told to
    -- the program.
    waitQuiet
    after <- fitLog
    lastMay [d.drawn | d <- after, d.diagrams > 0] `shouldBe` Just 1
    previewFits ui `shouldReturn` ["fits", "overflowing"]
    editorFits `shouldReturn` ["fits", "overflowing"]

  it "puts every key typed through a split and a join where the caret is, keys coming as the rows are cut again" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowSelect 0 14 14
    -- Each key after a pause about as long as the one after which the
    -- rows are cut again, so that some arrive while a cut is on its way.
    let paced keys = for_ (zip keys (cycle [150_000, 190_000, 200_000, 210_000, 230_000, 260_000])) $ \(key, pause) -> do
          unsafeIOToPageM (threadDelay pause)
          press key
    paced ["Enter", "#", "#", " ", "M", "i", "d", "a", "b", "c", "d", "e", "f"]
    let split = T.replace "By me." "By me.\n## Midabcdef" deck
    markdown ui `shouldReturn` split
    -- The rows are cut again after the check's pause.
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "Midabcdef", "One", "Two", "Three"]
    -- Taken away again, key by key: the rows join. The last Backspace
    -- comes at the start of the row before the rows have joined, and
    -- takes the line break above it all the same.
    paced (replicate 13 "Backspace")
    markdown ui `shouldReturn` deck
    waitQuiet
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    -- Delete at a row's end takes the line break after it.
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck", "One"]
    -- One's CodeMirror comes once the program is quiet.
    waitQuiet
    end <- T.length <$> (rowText 1 >>= \t -> t <$ (t `shouldSatisfy` (not . T.null)))
    rowSelect 1 end end
    press "Delete"
    markdown ui `shouldReturn` T.replace "First.\n\n## Two" "First.\n## Two" deck

  it "changes nothing when the mode already chosen is chosen again, and makes two slides of a double click on New slide" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    modeButton ui "Slides" >>= click
    settle
    openTitles ui `shouldReturn` ["Deck", "Two"]
    modeButton ui "Raw" >>= click
    length <$> findAll ui ".editor-slides" `shouldReturn` 0
    modeButton ui "Raw" >>= click
    settle
    modeButton ui "Slides" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    -- Two slides, each with a key of its own.
    newSlide <- find ui ".editor-new-slide"
    click newSlide
    click newSlide
    length <$> findAll ui ".editor-slides .slide-row" `shouldReturn` 6
    keys <- findAll ui ".editor-slides .slide-row" >>= traverse (`getAttribute` "data-row-key")
    length (ordNub keys) `shouldBe` 6

  it "writes nothing at the cursor while no row is open: the toolbar's buttons and menus disabled, saying why, and the shortcuts on a header" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    rowHeader ui "Deck" >>= click
    openTitles ui `shouldReturn` []
    let writing = ["Bold", "Italic", "Link to a page", "Image or attachment", "Colour", "Emoji", "Box", "HTML"]
    for_ writing $ \label -> do
      control <- find ui (".editor-toolbar button.tool[aria-label=\"" <> label <> "\"]")
      getProperty control "disabled" `shouldReturn` "true"
      getAttribute control "title" >>= (`shouldSatisfy` maybe False (T.isSuffixOf "open a slide to write in it"))
    -- The math macros write the page's block, at its own place: not
    -- disabled.
    find ui ".editor-toolbar .editor-macros-toggle" >>= (`getProperty` "disabled") >>= (`shouldBe` "false")
    -- A shortcut on a header is the browser's.
    header <- rowHeader ui "Two"
    focus header
    for_ ["Control+b", "Control+i", "Control+k", "Control+e", "Control+Shift+K", "Control+Shift+7", "Tab"] press
    settle
    markdown ui `shouldReturn` deck
    openTitles ui `shouldReturn` []
    -- A row open again: the menus write in it.
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Two"]
    rowSelect 2 8 15
    find ui ".editor-toolbar button.tool[aria-label=\"HTML\"]" >>= click
    find ui ".toolbar-menu [role=menuitem]" >>= click
    markdown ui >>= (`shouldSatisfy` (/= deck))

  it "stays responsive while a row leaves a fence open with 500 lines after it" $ runPage $ do
    let code = T.intercalate "\n" (["# Deck", "", "## Code", "", "```haskell"] <> ["x = " <> show k | k <- [1 .. 500 :: Int]] <> ["```", "", "## After", "", "Text."])
    (ui, _) <- openDeck code
    -- The cursor starts in "Code", under the title line.
    openTitles ui `shouldReturn` ["Code"]
    shown <- rowText 1
    shown `shouldSatisfy` T.isInfixOf "x = 500"
    -- The closing fence taken away: the fence is left open, and takes in
    -- "After".
    let (before, _) = T.breakOnEnd "\n```" shown
    rowSelect 1 (T.length before - 3) (T.length before)
    -- The line of the block left open was found by parsing the row again
    -- for each of its lines, which held the page for twenty seconds. That
    -- cost is held natively, in bytes allocated in proportion to the row
    -- ("Test.SlideRows": a fence left open with thousands of lines after
    -- it); here, that the page takes the key and the next one, and says
    -- what is wrong, each action waited for by the driver, as any other.
    press "Backspace"
    -- The check after the pause, and the slide measured again. Its row
    -- counts two problems: the block left open, and the slide cut, its
    -- 500 lines too many for it. (Read again and again, the count was
    -- taken at one problem, before the program had come to rest.)
    waitQuiet
    (findAll ui ".editor-slides .slide-row-problems" >>= traverse textContent) `shouldReturn` ["2 problems"]
    marked <- problemsMarked ui
    let kinds = ["A code block, a box or an HTML block on this slide is not closed", "This slide is cut when presented"]
    [length [() | (_, _, message) <- marked, kind `T.isPrefixOf` message] | kind <- kinds] `shouldBe` [1, 1]
    -- A keystroke in the open fence, and the pause after it.
    openRowContent ui >>= (`typeText` "y")
    waitQuiet
    rowText 1 >>= (`shouldSatisfy` T.isInfixOf "x = 500\ny")

  -- What a move to another slide and a keystroke cost on a long deck is
  -- held natively, in bytes allocated: the preview parses a draft once for
  -- each text ("Test.Preview"), the rows and the slides' measures grow with
  -- the text and no faster ("Test.SlideRows", "Test.Slides"). This example
  -- held it in milliseconds on sixty slides of a hundred lines, and failed
  -- on a slow machine. What is left here needs the page, and is counted:
  -- the cards measured and the problems published to CodeMirror.
  it "moves the cursor to far slides without measuring a card again, and publishes a keystroke's problems once for its check and once for its measures" $ runPage $ do
    -- A line of slide 10 that becomes a marker of an unknown block when
    -- its first character goes: a problem the check finds in the new text.
    let typing = T.intercalate "\n" [if n == shortSlideLine 10 + 2 then "x[[!nothing]]" else l | (n, l) <- zip [1 :: Int ..] (T.splitOn "\n" shortDeck)]
    (ui, _) <- openDeckWith False typing
    -- Settled: CodeMirror in place, the rows cut and every slide measured.
    waitQuiet
    _ <- editorText ui
    let problemsOf10 = findAll ui ".editor-slides .slide-row" >>= \rows -> maybe (pure "") (\r -> findAllIn r ".slide-row-problems" >>= fmap T.concat . traverse textContent) (atMay rows 10)
    length <$> rowTitles ui `shouldReturn` 13
    (fromJSText <$> unsafeIOToPageM js_slide_fits) >>= (`shouldSatisfy` (not . T.isInfixOf "unmeasured"))
    -- The master's selection set in a slide, as a search's step or the
    -- next problem sets it: the slide's row opens and the preview shows
    -- its card.
    let jumpTo n = do
          let at = lineStart typing (shortSlideLine n + 2)
          selectText ui at at
          -- The preview follows, and the row's CodeMirror comes.
          waitQuiet
          cardTitles ui `shouldReturn` ["Slide " <> show n]
          openTitles ui >>= (`shouldSatisfy` elem ("Slide " <> show n))
    -- Another slide shown is only another card in sight: the cards, laid
    -- out the same, are not measured again (c6f0ae82 measured them, and
    -- parsed the deck, at each move).
    unsafeIOToPageM js_fit_log_start
    jumpTo 12
    jumpTo 2
    fitTimes `shouldReturn` []
    -- Slide 10 open, the caret after the "x" in the row's own text ("##
    -- Slide 10", a blank line, then the line).
    rowHeader ui "Slide 10" >>= click
    rowSelect 10 14 14
    waitQuiet
    cardTitles ui `shouldReturn` ["Slide 10"]
    -- One keystroke, and the pause after it: the text checked, and the
    -- rows' headers and the problems published for the new text once, by
    -- the check after its re-cut; then once more when the new text's
    -- measures come, which are held back until then so that the two come
    -- in this order. The pause published three times before 55e65db9
    -- (after the measures, after the re-cut, after the check), each time
    -- parsing the whole text again.
    unsafeIOToPageM (js_fit_hold True >> js_publications_start)
    press "Backspace"
    waitQuiet
    problemsOf10 `shouldReturn` "1 problem"
    unsafeIOToPageM js_publications `shouldReturn` 1
    fitRelease
    unsafeIOToPageM js_publications `shouldReturn` 2

  it "takes the emoji or the mention chosen with the arrows in a row, though the hidden editor changes before Enter, with another row open" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    let chooseIn typed = do
          rowSelect 0 14 14
          openRowContent ui >>= (`typeText` ("\n\n" <> typed))
          -- CodeMirror opens its list after a delay of its own, on its own
          -- clock.
          eventually $ length <$> findAll ui ".editor-slides .cm-tooltip-autocomplete" `shouldReturn` 1
          -- The list takes keys only once it has been shown a moment (the
          -- library's interactionDelay).
          unsafeIOToPageM (threadDelay 200_000)
          press "ArrowDown"
          (findAll ui ".editor-slides .cm-tooltip-autocomplete li[aria-selected]" >>= traverse (`getAttribute` "id")) >>= (`shouldSatisfy` ((== 1) . length))
          -- The check's problems, told to the hidden editor after a pause.
          perform js_master_problems
          press "Enter"
          length <$> findAll ui ".editor-slides .cm-tooltip-autocomplete" `shouldReturn` 0
          T.takeWhile (/= '\n') . snd . T.breakOnEnd "By me.\n\n" <$> markdown ui
    -- One letter: Enter chooses an emoji only once the arrows moved.
    emoji <- chooseIn ":s"
    emoji `shouldSatisfy` (\line -> T.length line > 3 && ":" `T.isPrefixOf` line && ":" `T.isSuffixOf` line)
    mention <- chooseIn "@ad"
    mention `shouldSatisfy` (\line -> T.length line > 3 && "@" `T.isPrefixOf` line && " " `T.isSuffixOf` line)
    openTitles ui `shouldReturn` ["Deck", "Two"]

  it "opens no mention's list in a link whose label another slide defines, in a row as in the raw Markdown" $ runPage $ do
    let linked = T.intercalate "\n" ["# Deck", "", "## One", "", "First.", "", "[ref]: https://example.com", "", "## Two", "", "[x][ref] and [y][ref] here."]
    (ui, _) <- openDeck linked
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["One", "Two"]
    -- In the row: after the bracket of [x][ref].
    rowSelect 2 9 9
    openRowContent ui >>= (`typeText` "@ad")
    unsafeIOToPageM (threadDelay 1_000_000)
    length <$> findAll ui ".cm-tooltip-autocomplete" `shouldReturn` 0
    press "Enter"
    markdown ui `shouldReturn` T.replace "[x]" "[@ad\nx]" linked
    -- In the raw Markdown: after the bracket of [y][ref].
    modeButton ui "Raw" >>= click
    editorText ui >>= shouldBeVisible
    typedRow <- markdown ui
    let at = T.length (fst (T.breakOn "[y]" typedRow)) + 1
    selectText ui at at
    editorText ui >>= (`typeText` "@ad")
    unsafeIOToPageM (threadDelay 1_000_000)
    length <$> findAll ui ".cm-tooltip-autocomplete" `shouldReturn` 0
    press "Enter"
    markdown ui `shouldReturn` T.replace "[y]" "[@ad\ny]" typedRow
    -- A list does open there where no slide defines the label.
    modeButton ui "Slides" >>= click
    openTitles ui `shouldReturn` ["One", "Two"]
    rowSelect 2 0 0
    rowText 2 >>= \t -> rowSelect 2 (T.length t) (T.length t)
    openRowContent ui >>= (`typeText` " [@ad][nowhere]")
    rowText 2 >>= \t -> rowSelect 2 (T.length t - 10) (T.length t - 10)
    unsafeIOToPageM (threadDelay 300_000)
    openRowContent ui >>= (`typeText` "m")
    -- CodeMirror opens its list after a delay of its own, on its own clock.
    eventually $ length <$> findAll ui ".editor-slides .cm-tooltip-autocomplete" `shouldReturn` 1

  it "opens no mention's list in a row that a fence left open above takes into its code" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowSelect 0 14 14
    openRowContent ui >>= (`typeText` "\n\n```")
    -- The rows' notes follow the check's pause.
    waitQuiet
    (findAll ui ".editor-slides .slide-row-part" >>= traverse textContent) >>= (`shouldSatisfy` (not . null))
    end <- T.length <$> rowText 2
    rowSelect 2 end end
    openRowContent ui >>= (`typeText` " @ad")
    unsafeIOToPageM (threadDelay 1_000_000)
    length <$> findAll ui ".cm-tooltip-autocomplete" `shouldReturn` 0

  it "hands the focus from the textarea to the cursor's row when CodeMirror arrives, nothing typed lost, the caret after it" $ runPage $ do
    unsafeIOToPageM (js_editor_script (toJSText "hold"))
    (ui, _) <- openDeckWith False deck
    rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    area <- find ui ".editor-text"
    focus area
    press "Control+End"
    typeText area "\n\nAbc"
    unsafeIOToPageM (js_editor_script (toJSText "as-is"))
    -- Typing on at once, as the editor arrives.
    traverse_ press ["d", "e", "f"]
    let typed = deck <> "\n\nAbcdef"
    -- The test let the held editor through: its arrival, which the program was
    -- given no promise of, is told to it by an event.
    eventually $ markdown ui `shouldReturn` typed
    -- The cursor's row takes the focus once its CodeMirror is in place.
    waitQuiet
    slideFocus `shouldReturn` "text 3"
    let end = T.length (rowTextOf typed 3)
    rowSelection 3 `shouldReturn` (end, end)
    press "g"
    markdown ui `shouldReturn` typed <> "g"

  -- The same hand-off with a key typed in the middle of it, in that order
  -- every time. CodeMirror takes the textarea's place and tells the
  -- component ("wiki-ready"); the component cuts the rows and asks for the
  -- cursor's row, which takes the focus once it is made. The textarea is
  -- hidden from the first step, and the master is hidden slide by slide,
  -- so a key typed before the row is made went to no text and was lost.
  -- The program reaches the third step some tasks after the first (a
  -- trace under load put 200 to 460 ms between them, with "d" lost in
  -- every run that lost one). Here the row is held until the key is typed.
  it "keeps a key typed between CodeMirror's arrival and the cursor's row taking the focus" $ runPage $ do
    unsafeIOToPageM (js_editor_script (toJSText "hold"))
    (ui, _) <- openDeckWith False deck
    eventually $ rowTitles ui `shouldReturn` ["Deck", "One", "Two", "Three"]
    area <- find ui ".editor-text"
    focus area
    press "Control+End"
    typeText area "\n\nAbc"
    unsafeIOToPageM js_editor_arrives_rows_held
    -- The program has taken the master's news and asked for the row.
    settle
    unsafeIOToPageM js_rows_held `shouldReturn` 1
    press "d"
    unsafeIOToPageM js_rows_release
    settle
    traverse_ press ["e", "f"]
    waitQuiet
    let typed = deck <> "\n\nAbcdef"
    markdown ui `shouldReturn` typed
    slideFocus `shouldReturn` "text 3"
    let end = T.length (rowTextOf typed 3)
    rowSelection 3 `shouldReturn` (end, end)
    press "g"
    waitQuiet
    markdown ui `shouldReturn` typed <> "g"

  -- WP5.145: a click in a row's text left the row with the focus and no
  -- caret drawn, until an arrow key moved it. The row sent the click's
  -- selection on to the hidden editor marked as a click's, and CodeMirror
  -- wrote the page's selection into that editor's own hidden text. A key
  -- typed then went where that editor put it, and a click in a row without
  -- the focus did not move the row's cursor. Each click is a real click of
  -- the driver's pointer, on the middle of the row's text, which is where
  -- the cursor must go: the driver marks the element it clicks with an
  -- attribute, and CodeMirror takes such an attribute off a line it draws
  -- again, as any change of the row's selection makes it, but not off the
  -- text's own element.
  it "draws the caret where a click puts it in a row's text: in a row a click on its header opened, again in that row, and in another open row" $ runPage $ do
    (ui, _) <- openDeck deck
    openTitles ui `shouldReturn` ["Deck"]
    -- A closed row opened by its header, the way a reader opens it; its
    -- CodeMirror comes once the program is quiet. The header keeps the
    -- focus, so that the keys can open and close it; then a click in the
    -- row's text.
    rowHeader ui "Two" >>= click
    waitQuiet
    middle <- rowMiddle 2
    middle `shouldSatisfy` (> 0)
    rowContent ui "Two" >>= click
    rowCaret 2 `shouldReturn` Caret {focus = True, head = middle, faults = []}
    -- A click in the row that has the focus, the cursor moved away first.
    press "Control+Home"
    (\c -> c.head) <$> rowCaret 2 `shouldReturn` 0
    rowContent ui "Two" >>= click
    rowCaret 2 `shouldReturn` Caret {focus = True, head = middle, faults = []}
    press "X"
    let typed = insertAt (twoStart + middle) "X" deck
    markdown ui `shouldReturn` typed
    -- A click in another open row while this one has the focus.
    deckMiddle <- rowMiddle 0
    rowContent ui "Deck" >>= click
    rowCaret 0 `shouldReturn` Caret {focus = True, head = deckMiddle, faults = []}
    press "Y"
    markdown ui `shouldReturn` insertAt deckMiddle "Y" typed

  -- The same fault, seen with the pointer's other ways of selecting: a
  -- double click's word was selected in the row but not drawn, and a drag
  -- drew nothing while it lasted and ended with the cursor somewhere else.
  -- The editor's own CodeMirror, of a document or of a presentation in the
  -- raw Markdown, never had it; the two examples after this one say so.
  it "selects a word on a double click and a range dragged with the pointer in a row, and draws them" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    waitQuiet
    selectsByPointer ".editor-slides > li:nth-child(3) .cm-content" "Second" (8, 14) (T.length "## Two", T.length "## Two\n\nSecond.")

  it "selects a word on a double click and a range dragged with the pointer in a document's editor, and draws them" $ runPage $ do
    (ui, _) <- startWith m (Just "user-editor") helloEditor
    waitQuiet
    setMarkdown ui deck
    selectsByPointer masterText "Second" (secondStart, secondStart + 6) (twoStart + T.length "## Two", secondStart + T.length "Second.")

  it "selects a word on a double click and a range dragged with the pointer in a presentation's raw Markdown, and draws them" $ runPage $ do
    (ui, _) <- openDeck deck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectsByPointer masterText "Second" (secondStart, secondStart + 6) (twoStart + T.length "## Two", secondStart + T.length "Second.")

  -- The preview beside the text keeps the cursor's slide in sight. Slide
  -- by slide it shows that slide alone: scrolled down to a slide's notes,
  -- it kept that place when the cursor went to another slide, and the
  -- cards not shown, laid out off the pane from its top, let it scroll
  -- past the card shown, so that the author saw the foot of the slide, or
  -- nothing. In the raw Markdown it shows the whole deck, and did not
  -- follow the cursor at all: the slides have no marks of their lines,
  -- which the follow of a document looks for.
  it "shows the cursor's slide from its top in the preview beside the text when the cursor goes to another slide, slide by slide and in the raw Markdown" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
    (ui, _) <- openDeck notesDeck
    find ui ".editor-side-by-side" >>= click
    -- The cursor starts in the second slide, under the title line.
    openTitles ui `shouldReturn` ["Notes"]
    rowSelect 1 3 3
    waitQuiet
    (\p -> p.shown) <$> previewPane 2 `shouldReturn` [2]
    -- The pane scrolled to the slide's notes, as the author scrolls it.
    unsafeIOToPageM js_preview_to_end >>= (`shouldSatisfy` (> 0))
    rowHeader ui "Four" >>= click
    rowSelect 3 3 3
    waitQuiet
    pane <- previewPane 4
    pane.shown `shouldBe` [4]
    pane.top `shouldSatisfy` (\t -> t >= -1 && t <= 1)
    pane.past `shouldSatisfy` (<= pane.margin + 1)
    -- The room of the pane's scrollbar is kept, so that the cards' scale,
    -- which follows the width inside the pane, does not change as the
    -- scrollbar comes and goes: at the threshold where the cards' height
    -- makes the pane scroll, it changed at every frame (WP5.145). This
    -- reads the rule only. The suite's browser hides its scrollbars, which
    -- then take no room, so the loop itself cannot happen here, and a
    -- pane without the rule passes everything else this example checks.
    pane.gutter `shouldBe` "stable"
    -- The whole deck, in the raw Markdown: the cursor in the second
    -- slide, the pane scrolled to its end, then the cursor on the fourth
    -- slide's heading.
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "Body.") (lineAt "Body.")
    waitQuiet
    (\p -> p.shown) <$> previewPane 2 `shouldReturn` [1, 2, 3, 4, 5]
    unsafeIOToPageM js_preview_to_end >>= (`shouldSatisfy` (> 0))
    selectText ui (lineAt "## Four") (lineAt "## Four")
    waitQuiet
    (\p -> p.top) <$> previewPane 4 >>= (`shouldSatisfy` (\t -> t >= -1 && t <= 1))
    -- The last slide is short: its card cannot come to the pane's top, and
    -- no room is added under it. The pane goes as far as it can, which
    -- shows the card. It is out of sight before, under the fourth slide's
    -- notes.
    before <- previewPane 5
    before.top `shouldSatisfy` (> before.height)
    selectText ui (lineAt "## Five") (lineAt "## Five")
    waitQuiet
    after <- previewPane 5
    after.end `shouldSatisfy` (<= 1)
    after.top `shouldSatisfy` (\t -> t >= 0 && t < after.height)

  -- The preview beside the text is laid out off the screen while it is
  -- not shown, where its cards are measured, and nothing is scrolled
  -- there. When the pane comes to be shown, the cursor's card is brought
  -- into view once, at the open pane's scale.
  it "shows the cursor's slide from its top in the preview beside the text when it is opened after the cursor went to another slide" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "## Three") (lineAt "## Three")
    waitQuiet
    followedAfter (find ui ".editor-side-by-side" >>= click) `shouldReturn` 3
    pane <- previewPane 3
    pane.shown `shouldBe` [1, 2, 3, 4, 5]
    pane.top `shouldSatisfy` (\t -> t >= -1 && t <= 1)

  -- Round 1 of #428's review: the pane opened by the click that also
  -- shows the text typed just before it, whose cursor is in another
  -- slide. The render of that text changes the cursor's slide as the pane
  -- opens, before the measure scales the cards to the open pane, a frame
  -- later or, on a slow machine, more: the scroll made then, at the closed
  -- pane's scale, left the card far from the pane's top once the cards
  -- were scaled. The measures are held back until the scroll is made, as
  -- a slow machine holds them. Chromium's scroll anchoring moved the card
  -- back to the top as the cards above it shrank, which a browser need not
  -- do: the pane has none here. (Seen failing so, and passing with the
  -- anchoring.)
  it "shows the cursor's slide from its top at the open pane's scale when the pane opens with text typed but not shown yet" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
        added = "## Added\n\nNew.\n\n"
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "Body.") (lineAt "Body.")
    waitQuiet
    -- A slide put before the third, the cursor on the heading of the
    -- fourth, now the fifth, and the pane opened in the same moment: the
    -- text is shown with the pane, and the cursor's slide changes from the
    -- second to the fifth as the pane opens.
    let cursor = lineAt "## Four" + T.length added
    unsafeIOToPageM (js_preview_no_anchoring >> js_fit_hold True)
    followed <- unsafeIOToPageM js_preview_followedPromise
    unsafeIOToPageM (js_insert_then_click (lineAt "## Three") (toJSText added) cursor (toJSText ".editor-side-by-side"))
    waitQuiet
    unsafeIOToPageM (wait followed)
    fitRelease
    unsafeIOToPageM (js_preview_scaledPromise >>= wait)
    unsafeIOToPageM js_preview_followed_last `shouldReturn` 5
    pane <- previewPane 5
    pane.shown `shouldBe` [1, 2, 3, 4, 5, 6]
    pane.top `shouldSatisfy` (\t -> t >= -1 && t <= 1)

  -- Round 1 of #428's review: the pane opened with nothing else changed,
  -- not even its size. The pane closed is as wide as the cards' layout,
  -- and an open pane of that width opens with no change that a measure
  -- hears: the scroll waited for such a measure, and was never made.
  -- (Seen failing so: no card was brought into view.)
  it "shows the cursor's slide from its top in the preview beside the text when it opens without a change of size" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "## Four") (lineAt "## Four")
    waitQuiet
    closed <- unsafeIOToPageM js_preview_closed_width
    followedAfter (find ui ".editor-side-by-side" >>= click) `shouldReturn` 4
    -- The cards laid out as wide open as closed.
    unsafeIOToPageM js_preview_cards_width `shouldReturn` closed
    (\p -> p.top) <$> previewPane 4 >>= (`shouldSatisfy` (\t -> t >= -1 && t <= 1))

  -- Round 1 of #428's review: the cursor went from a slide to another and
  -- back while the pane was closed. The pane had last been scrolled to
  -- that slide, then down to its notes; the scroll waited for when the
  -- pane opened was of a slide equal to the one last scrolled to, and was
  -- not made. (Seen failing so.)
  it "shows the cursor's slide from its top in the preview beside the text when the cursor left it and came back while the pane was closed" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "Body.") (lineAt "Body.")
    waitQuiet
    followedAfter (find ui ".editor-side-by-side" >>= click) `shouldReturn` 2
    followedAfter (selectText ui (lineAt "## Four") (lineAt "## Four")) `shouldReturn` 4
    unsafeIOToPageM js_preview_to_end >>= (`shouldSatisfy` (> 0))
    (\p -> p.top) <$> previewPane 4 >>= (`shouldSatisfy` (< 0))
    find ui ".editor-side-by-side" >>= click
    waitQuiet
    selectText ui (lineAt "Body.") (lineAt "Body.")
    waitQuiet
    selectText ui (lineAt "## Four") (lineAt "## Four")
    waitQuiet
    followedAfter (find ui ".editor-side-by-side" >>= click) `shouldReturn` 4
    (\p -> p.top) <$> previewPane 4 >>= (`shouldSatisfy` (\t -> t >= -1 && t <= 1))

  -- Round 1 of #428's review: the preview shown alone scrolls with the
  -- window, under the header and the editor's top, which stay at the top
  -- of the window. The card of the cursor's slide stops below them, not
  -- under them. (Seen failing so: the card's top was at the window's top.)
  it "shows the cursor's slide below the bars at the top of the window when the preview is shown alone" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "## Four") (lineAt "## Four")
    waitQuiet
    followedAfter (find ui ".editor-show-preview" >>= click) `shouldReturn` 4
    belowBars 4

  -- Round 2 of #428's review: the preview beside the text gives way to the
  -- preview alone. The cards stay shown, and the cursor's slide and the
  -- way of showing stay the same, but what scrolls them changes from the
  -- pane to the window, and the card was left where the pane had it, below
  -- the window's view. (Seen failing so: no card was brought into view.)
  --
  -- Round 4: the cards' element changes size then, and the follow scaled
  -- the cards in its ResizeObserver's callback, which changed the size of
  -- the element observed again: Chromium reported a ResizeObserver loop
  -- as an error of the window. (Seen failing so: one error.)
  it "shows the cursor's slide below the bars at the top of the window when the preview beside the text gives way to the preview alone" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "Body.") (lineAt "Body.")
    waitQuiet
    followedAfter (find ui ".editor-side-by-side" >>= click) `shouldReturn` 2
    followedAfter (selectText ui (lineAt "## Four") (lineAt "## Four")) `shouldReturn` 4
    (\p -> p.top) <$> previewPane 4 >>= (`shouldSatisfy` (\t -> t >= -1 && t <= 1))
    unsafeIOToPageM js_resize_loops_start
    followedAfter (find ui ".editor-show-preview" >>= click) `shouldReturn` 4
    belowBars 4
    unsafeIOToPageM js_resize_loops `shouldReturn` 0

  -- Round 2 of #428's review: "Show preview" with text typed but not shown
  -- yet, whose cursor is in another slide. The render that shows the text
  -- and hides the editor's toolbar brings the card into view before the
  -- height of the bars that stay at the window's top is measured again
  -- into the stylesheet's variables: a card placed by those variables
  -- stopped as far below the bars as the toolbar was tall. (Seen failing
  -- so.)
  it "shows the cursor's slide below the bars at the top of the window when the preview is shown alone with text typed but not shown yet" $ runPage $ do
    let lineAt line = T.length (fst (T.breakOn line notesDeck))
        added = "## Added\n\nNew.\n\n"
    (ui, _) <- openDeck notesDeck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui (lineAt "Body.") (lineAt "Body.")
    waitQuiet
    followedAfter (unsafeIOToPageM (js_insert_then_click (lineAt "## Three") (toJSText added) (lineAt "## Four" + T.length added) (toJSText ".editor-show-preview"))) `shouldReturn` 5
    belowBars 5

  -- Round 1 of #428's review: the preview is given the cursor's line with
  -- the text it shows. A line break typed just before the next slide's
  -- heading puts the cursor on the line that heading has in the text
  -- shown until the pause after typing: given the cursor's line of the
  -- text typed, the preview named the next slide, then the cursor's own
  -- again. (Seen failing so: the numbers were 2, 3, 2.)
  it "names the cursor's slide, not the next one, while a line break typed before the next slide's heading waits to be shown" $ runPage $ do
    let beforeTwo = T.length (fst (T.breakOn "## Two" deck)) - 1
    (ui, _) <- openDeck deck
    modeButton ui "Raw" >>= click
    waitQuiet
    selectText ui beforeTwo beforeTwo
    waitQuiet
    unsafeIOToPageM js_cursor_slides_start
    unsafeIOToPageM js_input_shapes_start
    insertText ui beforeTwo "\n"
    waitQuiet
    json <- unsafeIOToPageM (fromJSText <$> js_cursor_slides)
    (decodeStrict (encodeUtf8 json) :: Maybe [Text]) `shouldSatisfy` maybe False (\seen -> not (null seen) && all (== "2") seen)
    -- The text typed came as wiki-input's detail, a string, as a program
    -- of an older release reads it, and the cursor's line beside it.
    shapes <- unsafeIOToPageM (fromJSText <$> js_input_shapes)
    (decodeStrict (encodeUtf8 shapes) :: Maybe [Text]) `shouldSatisfy` maybe False (\seen -> not (null seen) && all (== "string number") seen)

  -- The history of selections that Undo Selection (Ctrl+U) walks back is
  -- the hidden editor's, which groups two moves of the cursor made within
  -- half a second when they are marked alike. A row marked its clicks as
  -- arrow keys are marked, so an arrow key and a click right after it were
  -- one move to undo, and Undo Selection went back past the arrow key's
  -- move. The key and the click are made in one call, so that they come
  -- within the half second however busy the machine is.
  it "undoes the selection of a click in a row's text, and then of an arrow key just before it, one at a time" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    waitQuiet
    middle <- rowMiddle 2
    rowContent ui "Two" >>= click
    rowCaret 2 `shouldReturn` Caret {focus = True, head = middle, faults = []}
    -- The click goes to "##| Two", away from where the arrow key leaves
    -- the cursor.
    let clicked = 2
    middle - 1 `shouldNotBe` clicked
    rowKeyThenClick 2 "ArrowLeft" clicked `shouldReturn` [middle - 1, clicked]
    press "Control+u"
    rowCaret 2 `shouldReturn` Caret {focus = True, head = middle - 1, faults = []}
    press "Control+u"
    rowCaret 2 `shouldReturn` Caret {focus = True, head = middle, faults = []}

  -- The editor's search over the whole text (WP5.103b), slide by slide.
  it "searches the whole presentation from a row with Ctrl+F: the closed rows' headers count their matches, Enter opens the closed row of the next with it selected and in sight, the rows open before stay open, and Escape gives the focus to the match, past an emoji" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    openTitles ui `shouldReturn` ["Deck 😀"]
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    rowSelect 1 10 16
    press "Control+f"
    find ui ".editor-search-find" >>= (`getProperty` "value") >>= (`shouldBe` "needle")
    searchFocus `shouldReturn` "find"
    said ui `shouldReturn` "1 of 3"
    -- A closed row's header counts its matches; an open row marks them.
    headerCounts ui `shouldReturn` [("Three", "2 matches")]
    searchMarks `shouldReturn` [(1, "needle", True)]
    -- The next match is in "Three", closed: it opens, the match selected
    -- and in sight. "One" stays open: a step closes no row. The focus stays
    -- in the field, where Enter goes on stepping.
    press "Enter"
    openTitles ui `shouldReturn` ["Deck 😀", "One", "Three"]
    -- Three's CodeMirror, the row opened by the step, comes once the program
    -- is quiet.
    waitQuiet
    rowSelection 3 `shouldReturn` (10, 16)
    rowCursorSeen 3 `shouldReturn` True
    searchFocus `shouldReturn` "find"
    said ui `shouldReturn` "2 of 3"
    searchMarks `shouldReturn` [(1, "needle", False), (3, "Needle", True), (3, "needle", False)]
    headerCounts ui `shouldReturn` []
    press "Enter"
    rowSelection 3 `shouldReturn` (21, 27)
    -- Past the end, back to "One": still no row closes.
    press "Enter"
    said ui `shouldReturn` "1 of 3, from the start"
    rowSelection 1 `shouldReturn` (10, 16)
    openTitles ui `shouldReturn` ["Deck 😀", "One", "Three"]
    -- Escape: the focus in "One", at the match.
    press "Escape"
    length <$> findAll ui ".editor-search" `shouldReturn` 0
    searchFocus `shouldReturn` "text 1"
    rowSelection 1 `shouldReturn` (10, 16)
    searchMarks `shouldReturn` []
    markdown ui `shouldReturn` searchDeck
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""

  it "keeps the search's field in sight while a step opens a row far down sixty slides" $ runPage $ do
    let sixty = T.intercalate "\n\n" ("# Sixty" : concat [["## Slide " <> show n, T.intercalate "\n\n" (replicate 6 ("Text " <> show n <> "."))] | n <- [1 .. 59 :: Int]] <> ["The end."])
    (ui, _) <- openDeck sixty
    openTitles ui `shouldReturn` ["Slide 1"]
    rowHeader ui "Slide 1" >>= focus
    press "Control+f"
    find ui ".editor-search-find" >>= (`typeText` "the end")
    said ui `shouldReturn` "1 match"
    press "Enter"
    openTitles ui `shouldReturn` ["Slide 1", "Slide 59"]
    -- Slide 59's CodeMirror, the row opened by the step, comes once the
    -- program is quiet.
    waitQuiet
    rowCursorSeen 59 `shouldReturn` True
    unsafeIOToPageM js_search_panel_seen `shouldReturn` True
    searchFocus `shouldReturn` "find"

  it "replaces a match in a closed row, opening it first, and every match as one step of the history that one Ctrl+Z takes back in every row" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    openTitles ui `shouldReturn` ["Deck 😀"]
    -- Ctrl+F on a header: nothing is selected, and the text to find is
    -- typed.
    rowHeader ui "Two" >>= focus
    press "Control+f"
    find ui ".editor-search-find" >>= (`typeText` "needle")
    find ui ".editor-search-replacement" >>= (`typeText` "pin")
    said ui `shouldReturn` "3 matches"
    -- Next selects the match in "One", which opens. Closed again by its
    -- header, Replace opens it before it writes there, and goes on to
    -- "Three", which opens.
    find ui ".editor-search-next" >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck 😀"]
    find ui ".editor-search-replace" >>= click
    let once = T.replace "A needle" "A pin" searchDeck
    markdown ui `shouldReturn` once
    openTitles ui `shouldReturn` ["Deck 😀", "One", "Three"]
    -- One's CodeMirror, the row opened by the replacement, comes once the
    -- program is quiet.
    waitQuiet
    rowText 1 `shouldReturn` "## One\n\nA pin here.\n"
    said ui `shouldReturn` "1 of 2"
    -- Replace all: in every slide, in one step.
    find ui ".editor-search-replace-all" >>= click
    let every = T.replace "Needle and needle" "pin and pin" once
    markdown ui `shouldReturn` every
    rowText 3 `shouldReturn` "## Three\n\npin and pin."
    said ui `shouldReturn` "No matches, 2 replaced"
    -- Escape after a step: the focus at the match, in "Three". One Ctrl+Z
    -- takes Replace all back, in "Three" and in the text; one more takes
    -- back the replacement in "One".
    press "Escape"
    searchFocus `shouldReturn` "text 3"
    press "Control+z"
    markdown ui `shouldReturn` once
    rowText 3 `shouldReturn` "## Three\n\nNeedle and needle."
    press "Control+z"
    markdown ui `shouldReturn` searchDeck
    rowText 1 `shouldReturn` "## One\n\nA needle here.\n"
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""

  it "marks the matches in an open row through its typing, and counts them again after a pause" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    rowSelect 1 10 16
    press "Control+f"
    said ui `shouldReturn` "1 of 3"
    -- Typed in the row before its match: the mark stays on its word, and
    -- the word typed is marked too.
    rowSelect 1 8 8
    openRowContent ui >>= (`typeText` "One more needle. ")
    searchMarks `shouldReturn` [(1, "needle", False), (1, "needle", False)]
    -- The count after typing follows a pause of the editor's script's own
    -- (editor.js's countSoon), which the program does not know of.
    eventually $ said ui `shouldReturn` "4 matches"
    headerCounts ui `shouldReturn` [("Three", "2 matches")]

  it "moves the focus with the match on F3 in a row's text, the row left staying open, and keeps the marks of a row Replace all writes in" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    rowSelect 1 10 16
    press "Control+f"
    said ui `shouldReturn` "1 of 3"
    -- Back in the row's text, F3: the match's row opens with the focus and
    -- the match, which the editor's selection is.
    rowSelect 1 10 16
    press "F3"
    openTitles ui `shouldReturn` ["Deck 😀", "One", "Three"]
    -- Three's CodeMirror, the row opened by F3, takes the focus once the
    -- program is quiet.
    waitQuiet
    searchFocus `shouldReturn` "text 3"
    rowSelection 3 `shouldReturn` (10, 16)
    said ui `shouldReturn` "2 of 3"
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""
    -- Replace all in an open row: its marks are those of the text written.
    find ui ".editor-search-replacement" >>= (`typeText` "NEEDLE")
    find ui ".editor-search-replace-all" >>= click
    rowText 3 `shouldReturn` "## Three\n\nNEEDLE and NEEDLE."
    map (\(i, t, _) -> (i, t)) <$> searchMarks `shouldReturn` [(1, "NEEDLE"), (3, "NEEDLE"), (3, "NEEDLE")]
    -- A replacement that makes a heading: the rows are cut again.
    find ui ".editor-search-find" >>= clear
    find ui ".editor-search-find" >>= (`typeText` "Nothing.")
    find ui ".editor-search-replacement" >>= clear
    find ui ".editor-search-replacement" >>= (`typeText` "## Four")
    find ui ".editor-search-replace-all" >>= click
    rowTitles ui `shouldReturn` ["Deck 😀", "One", "Two", "Four", "Three"]
    -- And with the search open, the raw Markdown marks its matches.
    find ui ".editor-search-find" >>= clear
    find ui ".editor-search-find" >>= (`typeText` "needle")
    modeButton ui "Raw" >>= click
    map (\(i, t, _) -> (i, t)) <$> searchMarks `shouldReturn` [(-1, "NEEDLE"), (-1, "NEEDLE"), (-1, "NEEDLE")]
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""

  it "keeps a match across two rows whole when F3 gives its row the focus, the row showing its part of it, and Replace replaces it whole" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    openTitles ui `shouldReturn` ["Deck 😀"]
    rowSelect 0 2 2
    press "Control+f"
    find ui ".editor-search-regexp" >>= click
    find ui ".editor-search-find" >>= (`typeText` "needle here\\.(\\s+## Two)")
    find ui ".editor-search-replacement" >>= (`typeText` "pin.$1")
    said ui `shouldReturn` "1 match"
    -- F3 in the text of "Deck": "One", where the match starts, opens with
    -- the focus, showing the match's part in it.
    rowSelect 0 2 2
    press "F3"
    -- One's CodeMirror, the row opened by F3, takes the focus once the program
    -- is quiet.
    waitQuiet
    searchFocus `shouldReturn` "text 1"
    rowSelection 1 `shouldReturn` (10, 23)
    -- The editor keeps the whole match: the count names it, and the rows'
    -- invariant holds by its one exception.
    said ui `shouldReturn` "1 of 1"
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""
    find ui ".editor-search-replace" >>= click
    markdown ui `shouldReturn` T.replace "A needle here." "A pin." searchDeck
    -- Escape, after Replace: the focus in "One".
    press "Escape"
    searchFocus `shouldReturn` "text 1"
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""

  it "says on a closed row's header that its matches were not counted when the count stopped before its end" $ runPage $ do
    let crowded = T.intercalate "\n" ["# Deck", "", "## A", "", "x", "", "## B", "", T.unwords (replicate 1100 "x"), "", "## C", "", "x"]
    (ui, _) <- openDeck crowded
    openTitles ui `shouldReturn` ["A"]
    rowHeader ui "Deck" >>= focus
    press "Control+f"
    find ui ".editor-search-find" >>= (`typeText` "x")
    said ui `shouldReturn` "1000+ matches"
    headerCounts ui `shouldReturn` [("B", "matches not counted"), ("C", "matches not counted")]

  it "counts no match in the title line's guarded \"# \" in the first row, and finds and replaces the title's own text there" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    openTitles ui `shouldReturn` ["Deck 😀"]
    rowSelect 0 2 2
    press "Control+f"
    find ui ".editor-search-regexp" >>= click
    find ui ".editor-search-find" >>= (`typeText` "^# Deck")
    said ui `shouldReturn` "No matches"
    press "Enter"
    rowSelection 0 `shouldReturn` (2, 2)
    find ui ".editor-search-replace-all" >>= click
    markdown ui `shouldReturn` searchDeck
    find ui ".editor-search-find" >>= clear
    find ui ".editor-search-find" >>= (`typeText` "Deck")
    said ui `shouldReturn` "1 match"
    press "Enter"
    rowSelection 0 `shouldReturn` (2, 6)
    said ui `shouldReturn` "1 of 1"
    find ui ".editor-search-replacement" >>= (`typeText` "Card")
    find ui ".editor-search-replace" >>= click
    markdown ui `shouldReturn` T.replace "# Deck" "# Card" searchDeck
    unsafeIOToPageM (fromJSText <$> js_slide_invariants) `shouldReturn` ""

  it "closes the search on Escape in a row's text and on a row's header, after F3 with the focus at the match" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    rowHeader ui "One" >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    let opened = do
          press "Control+f"
          length <$> findAll ui ".editor-search" `shouldReturn` 1
        closed = length <$> findAll ui ".editor-search" `shouldReturn` 0
    rowSelect 1 10 16
    opened
    -- In a row's text.
    rowSelect 1 0 0
    press "Escape"
    closed
    -- On a row's header.
    opened
    rowHeader ui "Two" >>= focus
    press "Escape"
    closed
    -- After F3 in a row's text: the focus at the match, in its row.
    rowSelect 1 10 16
    opened
    rowSelect 1 10 16
    press "F3"
    -- Three's CodeMirror, the row opened by F3, takes the focus once the
    -- program is quiet.
    waitQuiet
    searchFocus `shouldReturn` "text 3"
    press "Escape"
    closed
    searchFocus `shouldReturn` "text 3"
    rowSelection 3 `shouldReturn` (10, 16)

  it "marks a match across rows as the current one in every open row it runs through, and in no other after a step" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    openTitles ui `shouldReturn` ["Deck 😀"]
    for_ ["One", "Two", "Three"] $ \title -> rowHeader ui title >>= click
    openTitles ui `shouldReturn` ["Deck 😀", "One", "Two", "Three"]
    rowHeader ui "Two" >>= focus
    press "Control+f"
    find ui ".editor-search-regexp" >>= click
    -- A slide's last line, ended by a full stop, and the next slide's
    -- heading: three matches, each across two rows.
    find ui ".editor-search-find" >>= (`typeText` "\\.\\s+## ")
    said ui `shouldReturn` "3 matches"
    let currentRows = ordNub . sort . map (\(i, _, _) -> i) . filter (\(_, _, c) -> c) <$> searchMarks
    find ui ".editor-search-next" >>= click
    -- The rows' CodeMirrors, which mark the matches, come once the program is
    -- quiet.
    waitQuiet
    currentRows `shouldReturn` [0, 1]
    -- The replacement edited: every mark found again.
    find ui ".editor-search-replacement" >>= (`typeText` "x")
    find ui ".editor-search-next" >>= click
    currentRows `shouldReturn` [1, 2]
    find ui ".editor-search-next" >>= click
    currentRows `shouldReturn` [2, 3]

  it "selects a regular expression's match across two slides in the row it starts in" $ runPage $ do
    (ui, _) <- openDeck searchDeck
    openTitles ui `shouldReturn` ["Deck 😀"]
    rowHeader ui "Two" >>= focus
    press "Control+f"
    find ui ".editor-search-regexp" >>= click
    find ui ".editor-search-find" >>= (`typeText` "here\\.\\s+## Two")
    said ui `shouldReturn` "1 match"
    press "Enter"
    openTitles ui `shouldReturn` ["Deck 😀", "One"]
    -- The part in "One": from "here." to the row's end.
    -- One's CodeMirror, the row opened by the step, comes once the program is
    -- quiet.
    waitQuiet
    rowSelection 1 `shouldReturn` (17, 23)
    said ui `shouldReturn` "1 of 1"

  it "marks the fits of a presentation with carriage returns, and its preview follows the cursor's slide" $ runPage $ do
    let returns = T.replace "\n" "\r\n" deck
    (ui, _) <- openDeck returns
    editorFits `shouldReturn` replicate 4 "fits"
    find ui ".editor-side-by-side" >>= click
    -- The preview follows.
    waitQuiet
    cardTitles ui `shouldReturn` ["Deck"]
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    rowSelect 2 1 1
    waitQuiet
    cardTitles ui `shouldReturn` ["Two"]
    markdown ui `shouldReturn` returns

  -- A random walk over the slide mode, seeded: after every step, once the
  -- page is quiet, the editor's selection is the focused row's, every open
  -- row shows its range, the rows tile the text, and the text is the one a
  -- model of the steps computes.
  for_ [11 :: Int, 23, 47] $ \seed ->
    it ("holds the rows' invariants through a random walk of typing, splits, joins, moves, deletes, new slides, undos, redos, jumps, search steps and replacements (seed " <> show seed <> ")") $ runPage $ do
      (ui, _) <- openDeck walkDeck
      openTitles ui `shouldReturn` ["One"]
      randomWalk ui seed 50

  it "moves selected text dragged from one row to another as one step of the history, copies it with the copy key, and leaves a drag in one row to CodeMirror" $ runPage $ do
    (ui, _) <- openDeck deck
    rowHeader ui "Two" >>= click
    openTitles ui `shouldReturn` ["Deck", "Two"]
    -- "me" of "By me." dropped after "Second".
    _ <- rowDrag 0 11 13 2 14 False
    markdown ui `shouldReturn` T.replace "Second." "Secondme." (T.replace "By me." "By ." deck)
    rowFocused 2 `shouldReturn` True
    rowSelection 2 `shouldReturn` (14, 16)
    press "Control+z"
    markdown ui `shouldReturn` deck
    -- With the copy key, the source stays.
    _ <- rowDrag 0 11 13 2 14 True
    markdown ui `shouldReturn` T.replace "Second." "Secondme." deck
    press "Control+z"
    markdown ui `shouldReturn` deck
    -- In one row, CodeMirror's own move.
    _ <- rowDrag 2 8 14 2 15 False
    markdown ui `shouldReturn` T.replace "Second." ".Second" deck

  it "renders the deck whole for one slide's preview: a macro of an earlier slide, a footnote's number, the same slide in every view" $ runPage $ do
    (ui, wiki) <- openDeck macros
    find ui ".editor-side-by-side" >>= click
    -- The cursor on "Use", which uses the macro "Define" defines.
    selectText ui (lineStart macros 9) (lineStart macros 9)
    -- The preview follows.
    waitQuiet
    cardTitles ui `shouldReturn` ["Use"]
    length <$> findAll ui ".editor-preview .slide-frame:not(.slide-offstage) .wiki-math .katex" `shouldReturn` 1
    length <$> findAll ui ".editor-preview .slide-frame:not(.slide-offstage) .katex-error" `shouldReturn` 0
    problemsMarked ui `shouldReturn` []
    oneUse <- bodyText ui "Use"
    selectText ui (lineStart macros 13) (lineStart macros 13)
    waitQuiet
    cardTitles ui `shouldReturn` ["Later"]
    oneLater <- bodyText ui "Later"
    -- The second footnote is the second wherever its slide is shown.
    oneLater `shouldSatisfy` T.isInfixOf "2"
    modeButton ui "Raw" >>= click
    waitQuiet
    cardTitles ui `shouldReturn` ["Macros", "Define", "Use", "Later"]
    bodyText ui "Use" `shouldReturn` oneUse
    bodyText ui "Later" `shouldReturn` oneLater
    unmount ui
    shown <- startOn m wiki (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 4 1)
    -- The slides view draws its islands, which the program waits for.
    waitQuiet
    find shown ".slides-view .slide-frame.current .slide-body" >>= textContent >>= (`shouldBe` oneLater)

  it "marks a formula KaTeX cannot read on a slide the preview does not show, with the preview hidden" $ runPage $ do
    let broken = T.intercalate "\n" ["# Deck", "", "## One", "", "Fine.", "", "## Two", "", "Half: $\\frac{1}$ here.", "", "## Three", "", "Fine."]
    (ui, _) <- openDeck broken
    marked <- problemsMarked ui
    [a >= lineStart broken 9 && b <= lineStart broken 10 | (a, b, _) <- marked] `shouldBe` [True]

  it "marks whether each slide fits, grey until measured, on its row, on its card and among the problems" $ runPage $ do
    let fitting = T.intercalate "\n\n" (["# Deck", "## Short", "One line."] <> ["## Long"] <> replicate 30 "A paragraph of its own, one line long.")
    (ui, _) <- openDeck fitting
    editorFits `shouldReturn` ["fits", "fits", "overflowing"]
    length <$> findAll ui ".editor-slides .slide-row-fit.slide-fit-overflowing" `shouldReturn` 1
    length <$> findAll ui ".editor-preview .slide-frame.slide-fit-overflowing" `shouldReturn` 1
    problems <- problemsMarked ui
    [(a, message) | (a, _, message) <- problems] `shouldSatisfy` \case
      [(a, message)] -> a == lineStart fitting 7 && "This slide is cut when presented" `T.isPrefixOf` message
      _ -> False
    -- A slide changed is grey until it is measured again; the others keep
    -- their marks.
    selectText ui (lineStart fitting 5) (lineStart fitting 5)
    openRowContent ui >>= (`typeText` "Still ")
    -- The slide changed is measured again after the preview's pause.
    waitQuiet
    editorFits `shouldReturn` ["fits", "fits", "overflowing"]
    -- A change that leaves every card laid out as it was (a blank line in
    -- a slide, the look's line naming the default theme) is measured
    -- again too: the marks come back, and the problem with them.
    -- Each edit moves the long slide down: its problem is marked on its
    -- new lines once the edit is measured.
    let longAt text = maybe [] (\n -> [lineStart text n]) (head [n | (n, l) <- zip [1 ..] (T.splitOn "\n" text), l == "## Long"])
        -- After the preview's pause, and the slides measured again.
        measuredAgain = do
          waitQuiet
          text <- markdown ui
          marked <- problemsMarked ui
          [a | (a, _, _) <- marked] `shouldBe` longAt text
          editorFits `shouldReturn` ["fits", "fits", "overflowing"]
    before <- markdown ui
    insertText ui (lineStart before 4) "\n"
    measuredAgain
    -- A look, then the theme changed from light to dark: the same layout,
    -- the cards' classes changed.
    insertText ui (lineStart before 2) "\n[[!style]]{theme=light}\n"
    measuredAgain
    _ <- find ui ".editor-preview .slides-theme-light"
    markdown ui >>= setMarkdown ui . T.replace "theme=light" "theme=dark"
    measuredAgain
    _ <- find ui ".editor-preview .slides-theme-dark"
    pure ()

  it "draws a slide's text smaller or larger by the look's size, the slide's box the same, and marks its fit again" $ runPage $ do
    -- A line of code and eight paragraphs of one line on a slide: cut at
    -- the normal size and the large one, held at the small one (WP5.147).
    -- Then a listing that scrolls, three lines of six shown.
    let sized size =
          T.intercalate "\n\n" $
            ["# Deck", "[[!style]]{size=" <> size <> "}", "## Long", "Some `code` here."]
              <> replicate 8 "A paragraph of its own, one line long."
              <> ["## Listing", "```text {rows=3}\none\ntwo\nthree\nfour\nfive\nsix\n```"]
    (ui, _) <- openDeck (sized "normal")
    normal <- cardSizes 2
    normalListing <- cardListing 3
    -- The normal size is the one every deck had: the body's text is 2.4
    -- hundredths of the slide's 1024 pixels, a listing that scrolls is
    -- 0.85rem, as on a page.
    normal.body `shouldBe` 24.576
    normalListing.font `shouldBe` 13.6
    editorFits `shouldReturn` ["fits", "overflowing", "fits"]
    let sizedTo size = do
          markdown ui >>= setMarkdown ui . T.replace "size=normal" ("size=" <> size)
          -- The preview's pause, the cards drawn again and measured.
          waitQuiet
          (,,) <$> cardSizes 2 <*> cardListing 3 <*> editorFits
    (small, smallListing, smallFits) <- sizedTo "small"
    smallFits `shouldBe` ["fits", "fits", "fits"]
    markdown ui >>= setMarkdown ui . T.replace "size=small" "size=normal"
    waitQuiet
    editorFits `shouldReturn` ["fits", "overflowing", "fits"]
    (large, largeListing, largeFits) <- sizedTo "large"
    largeFits `shouldBe` ["fits", "overflowing", "fits"]
    for_ [("normal" :: Text, normalListing), ("small", smallListing), ("large", largeListing)] $ \(name, listing) ->
      -- The listing's box holds its three lines at every size.
      (name, abs (listing.lines - 3) < 0.05) `shouldBe` (name, True)
    for_ [("small" :: Text, small, smallListing, 9 / 11), ("large", large, largeListing, 12 / 11)] $ \(name, at, listing, factor) -> do
      -- Every text of the slide by the same factor, the listing's too,
      -- and the slide's box as it was.
      let ratios = [at.title / normal.title, at.body / normal.body, at.footer / normal.footer, at.code / normal.code, listing.font / normalListing.font]
      (name, all (\r -> abs (r - factor) < 0.005) ratios) `shouldBe` (name, True)
      (name, at.width, at.height) `shouldBe` (name, normal.width, normal.height)

  it "draws a slide's text at its heading's size, and a box's at its own, whatever the size around it" $ runPage $ do
    -- A normal slide, then a small one with a large box, a normal box and
    -- a box of 8pt on it (WP5.147's second and third steps). A size is the
    -- same wherever it is written: 9/11, 12/11, 1 and 8/11 of the normal
    -- slide's text.
    let source =
          T.intercalate
            "\n\n"
            [ "# Deck"
            , "## Normal"
            , "A paragraph."
            , "## Small {size=small}"
            , "A paragraph."
            , "[[!div]]{size=large}\nLarge.\n[[/div]]"
            , "[[!div]]{size=normal}\nNormal.\n[[/div]]"
            , "[[!div]]{size=8pt}\nSmaller.\n[[/div]]"
            ]
    _ <- openDeck source
    normal <- cardParagraphs 2
    sized <- cardParagraphs 3
    case normal of
      [n] -> do
        -- The normal size is the one every deck had: 2.4 hundredths of the
        -- slide's 1024 pixels.
        n `shouldBe` 24.576
        let ratios = map (/ n) sized
        (ratios, and (zipWith (\r f -> abs (r - f) < 0.005) ratios [9 / 11, 12 / 11, 1, 8 / 11]) && length ratios == 4) `shouldBe` (ratios, True)
      _ -> expectationFailure ("not one paragraph on the normal slide: " <> show normal)

  it "never shows a slide as fitting that the slides view cuts at 1024, 1280 or 1920 pixels wide, a measure taken before a diagram draws followed by the right one" $ runPage $ do
    for_ [("beamer", "16:9"), ("light", "4:3"), ("dark", "16:9"), ("beamer", "4:3"), ("light", "16:9"), ("dark", "4:3")] $ \(theme, aspect) -> do
      unsafeIOToPageM js_fit_log_start
      let text = fitDeck theme aspect
      (ui, wiki) <- openDeck text
      -- Every slide measured, with its diagram drawn: Mermaid's bundle
      -- fetched and the diagram drawn are the program's work, which
      -- 'openDeck' waits for, and so is the measure the drawing sets off.
      fits <- previewFits ui
      length fits `shouldBe` 24
      fits `shouldSatisfy` notElem "unmeasured"
      length <$> findAll ui ".editor-preview .wiki-mermaid svg" `shouldReturn` 1
      log' <- fitLog
      -- The last measure of the diagram's slide is with the diagram.
      [d.drawn | d <- log', d.diagrams > 0] `shouldSatisfy` maybe False (> 0) . lastMay
      -- A measure was taken before the diagram was drawn, and the slide
      -- is marked as the drawn diagram makes it.
      [() | d <- log', d.diagrams > 0, d.drawn == 0] `shouldSatisfy` (not . null)
      lastMay fits `shouldBe` Just "overflowing"
      -- A title slide whose title runs below the slide, and a slide whose
      -- heading leaves its body no room, with nothing below the body's
      -- own room to tell it.
      (atMay fits 20, atMay fits 22) `shouldBe` (Just "overflowing", Just "overflowing")
      -- Nothing in a slide's layout depends on the window: no length in
      -- the viewport's units, no media query on the window's size.
      unsafeIOToPageM (fromJSText <$> js_viewport_rules) `shouldReturn` "[]"
      unmount ui
      shown <- startOn m wiki (PageSlides (slugs ["blog"]) (slugs ["hello-world"]) 1 1)
      againstSlidesView (theme <> " " <> aspect) False fits
      unmount shown

  it "marks a slide of the guide's presentation only where the slides view cuts it at 1024 pixels wide, so none, its table of keys close to its foot among them" $ runPage $ do
    -- The guide's own page, as the demo has it: a fixture for both
    -- directions of the marks.
    let guideDeck = slugs ["markdown-guide", "presentations"]
    (ui, wiki) <- startWith m (Just "user-admin") (EditPage (slugs ["docs"]) guideDeck)
    -- Every slide measured, with its diagram and its formulas drawn:
    -- CodeMirror, the islands and the measures are the program's work.
    waitQuiet
    _ <- editorText ui
    _ <- find ui ".editor-preview .wiki-mermaid svg"
    _ <- find ui ".editor-preview .wiki-math-display .katex"
    fits <- previewFits ui
    fits `shouldSatisfy` (\f -> length f >= 9 && notElem "unmeasured" f)
    -- Measured with the diagram drawn: no slide is marked, in the
    -- preview or among the problems.
    fits `shouldSatisfy` all (== "fits")
    marked <- problemsMarked ui
    [message | (_, _, message) <- marked, "This slide" `T.isPrefixOf` message] `shouldBe` []
    unmount ui
    shown <- startOn m wiki (PageSlides (slugs ["docs"]) guideDeck 1 1)
    againstSlidesView "the guide" True fits
    unmount shown

  it "leaves out a slide's speaker notes, however long, from whether the slide fits" $ runPage $ do
    let noted = T.intercalate "\n\n" ["# Deck", "## Noted", "One line.", "[[!notes]]\n" <> T.intercalate "\n\n" (replicate 40 "A paragraph of the notes, one line long.") <> "\n[[/notes]]"]
    (ui, _) <- openDeck noted
    previewFits ui `shouldReturn` ["fits", "fits"]
    problemsMarked ui `shouldReturn` []

  it "measures a slide whose image fails to load: it is not left unmeasured" $ runPage $ do
    let failing = T.intercalate "\n\n" ["# Deck", "## Lost", "Above it.", "![Lost](data:image/png;base64,AAAA){width=600 height=600}"]
    (_, _) <- openDeck failing
    found <- editorFits
    length found `shouldBe` 2
    found `shouldSatisfy` notElem "unmeasured"

  it "measures a deck of fifty slides, and a slide again after a keystroke" $ runPage $ do
    let fifty = T.intercalate "\n\n" ("# Fifty" : concat [["## Slide " <> show n, "A first paragraph.", "A second one.", "$x^" <> show n <> "$"] | n <- [1 .. 49 :: Int]])
    unsafeIOToPageM js_fit_log_start
    (ui, _) <- openDeck fifty
    found <- editorFits
    length found `shouldBe` 50
    found `shouldSatisfy` notElem "unmeasured"
    -- A keystroke on the second slide: its card shows it, measured again.
    selectText ui (lineStart fifty 5) (lineStart fifty 5)
    openRowContent ui >>= (`typeText` "x")
    -- The preview's pause, and the slide measured again.
    waitQuiet
    findAll ui ".editor-preview .slide-frame[data-slide='2'].slide-fit-fits .slide-body" >>= traverse textContent >>= (`shouldSatisfy` any (T.isInfixOf "xA first paragraph."))
    editorFits >>= (`shouldSatisfy` notElem "unmeasured")
    -- How long the measures took, said for whoever reads the log: a slow
    -- machine makes them slower, which is no fault.
    times <- fitTimes
    unsafeIOToPageM . putStrLn @Text $
      "Measuring fifty slides: "
        <> show (length times)
        <> " measures of every card, the longest "
        <> show (maximum (0 : times))
        <> " ms, on average "
        <> show (sum times / fromIntegral (max 1 (length times)))
        <> " ms."

  it "starts with the slide the cursor starts on open and in the preview, when the first slide follows the title line" $ runPage $ do
    let early = T.intercalate "\n" ["# Deck", "", "## One", "", "First.", "", "## Two", "", "Second."]
    (ui, _) <- openDeck early
    openTitles ui `shouldReturn` ["One"]
    find ui ".editor-side-by-side" >>= click
    -- The preview follows.
    waitQuiet
    cardTitles ui `shouldReturn` ["One"]
  where
    helloEditor = EditPage (slugs ["blog"]) (slugs ["hello-world"])

    -- The slides view open on a deck's first slide, each slide in turn
    -- checked against its fit as the editor's preview measured it, at
    -- 1024, 1280 and 1920 pixels wide: a slide cut at any width is never
    -- shown as fitting; one marked cut is cut at 1024; and, both ways, one
    -- marked at all (cut, or may be cut) is cut at 1024.
    againstSlidesView :: forall s. Text -> Bool -> [Text] -> PageM s ()
    againstSlidesView deckName bothWays fits = do
      for_ (zip [1 :: Int ..] fits) $ \(n, fit) -> do
        for_ [1024, 1280, 1920 :: Int] $ \width -> do
          -- The slide's islands drawn, which the program waits for.
          waitQuiet
          seen <- slideCut width
          (seen.ready, seen.slide) `shouldBe` (True, n)
          seen.width `shouldSatisfy` (>= fromIntegral width - 0.5)
          -- Cut there: never shown as fitting.
          when seen.cut $ (deckName, n, width, fit) `shouldSatisfy` (\(_, _, _, f) -> f /= "fits")
          -- Marked as cut: cut at 1024.
          when (width == 1024 && fit == "overflowing") $ (deckName, n, seen.cut) `shouldSatisfy` (\(_, _, c) -> c)
          -- Marked at all: cut at 1024.
          when (bothWays && width == 1024 && fit /= "fits") $ (deckName, n, fit, seen.cut) `shouldSatisfy` (\(_, _, _, c) -> c)
        -- To the next slide, through the steps of this one: a later step's
        -- content is laid out, hidden, from the first step on, so the cut
        -- is the same at every step. ArrowRight is pressed until the slide
        -- is the next one, each press settled before the slide is read; a
        -- slide has fewer steps than the bound.
        when (n < length fits) $ do
          let next :: Int -> PageM s ()
              next pressed = do
                c <- slideCut 1024
                when (c.slide == n) $
                  if pressed >= 50
                    then expectationFailure ("slide " <> show n <> " still shown after 50 presses of ArrowRight")
                    else press "ArrowRight" >> next (pressed + 1)
          next 0
          after <- slideCut 1024
          after.slide `shouldBe` n + 1

    -- The walk: each step chosen by the seed's numbers from what the page
    -- shows (the rows, the open ones), made, and checked once the page is
    -- quiet. The model's text follows the steps whose effect is known
    -- (typing, a split, Backspace, a move, a delete, a new slide, the
    -- search's Replace, undo and redo through a stack of texts; a step of
    -- the search changes nothing); after a toolbar command the page's
    -- text is taken. A failure says the seed and the steps so far.
    randomWalk :: forall s. Mounted s Shell.Query Void m -> Int -> Int -> PageM s ()
    randomWalk ui seed total = go (fromIntegral seed * 2654435761 + 1) (Model walkDeck [] []) [] 1
      where
        go :: Word64 -> Model -> [Text] -> Int -> PageM s ()
        go g model done n
          | n > total = pass
          | otherwise = do
              lay <- walkLayout
              open <- openRowIndices
              let (r1, g1) = nextRandom g
                  (r2, g2) = nextRandom g1
                  (r3, g3) = nextRandom g2
              (label, predicted) <- walkStep ui n lay open model (r1 `mod` 100) r2 r3
              let done' = done <> [label]
                  failing what = expectationFailure (T.unlines (("seed " <> show seed <> ", step " <> show n <> ": " <> what) : "steps:" : map ("  " <>) done'))
              -- Settled: the rows cut again for the text as the step left it
              -- ('rowsSettled'); after typing, also long enough that what is
              -- typed next is another entry of CodeMirror's history, not
              -- joined to this one (its newGroupDelay, 500 ms, on its own
              -- clock).
              let typing = any (`T.isPrefixOf` label) ["type", "split", "Backspace"]
              settle
              stepped <- unsafeIOToPageM getCurrentTime
              rowsSettled
              waited <- unsafeIOToPageM ((`diffUTCTime` stepped) <$> getCurrentTime)
              when (typing && waited < 0.6) (unsafeIOToPageM (threadDelay (ceiling ((0.6 - waited) * 1_000_000))))
              broken <- unsafeIOToPageM (fromJSText <$> js_slide_invariants)
              unless (T.null broken) (failing broken)
              shown <- markdown ui
              let model' = fromMaybe (pushText shown model) predicted
              unless (shown == model'.text) (failing ("the text is " <> show shown <> ", the model's " <> show model'.text))
              go g3 model' done' (n + 1)

    -- One step of the walk: what it was, and the model after it ('Nothing':
    -- take the page's text).
    walkStep :: forall s. Mounted s Shell.Query Void m -> Int -> WalkLayout -> [Int] -> Model -> Word64 -> Word64 -> Word64 -> PageM s (Text, Maybe Model)
    walkStep ui n lay open model kind r2 r3 = case () of
      _
        | kind < 20
        , Just i <- pick open -> do
            t <- rowText i
            let p = fromIntegral r3 `mod` (T.length t + 1)
                word = fromMaybe "w" (atMay ["w", "ab", "xyz"] (fromIntegral r2 `mod` 3))
                at = afterMark (startOf i + p)
            rowSelect i p p
            openRowContent ui >>= (`typeText` word)
            pure ("type " <> show word <> " in row " <> show i <> " at " <> show p, Just (pushText (insertAt at word model.text) model))
        | kind < 28
        , Just i <- pick open -> do
            t <- rowText i
            let ends = [k | k <- [0 .. T.length t], k == T.length t || T.index t k == '\n', startOf i + k > 2]
            case pickFrom ends of
              Nothing -> pure ("no line to split in row " <> show i, Just model)
              Just p -> do
                let typed = "\n## S" <> show n
                rowSelect i p p
                openRowContent ui >>= (`typeText` typed)
                pure ("split row " <> show i <> " at " <> show p, Just (pushText (insertAt (startOf i + p) typed model.text) model))
        | kind < 36
        , Just i <- pick open -> do
            t <- rowText i
            let p = fromIntegral r3 `mod` (T.length t + 1)
                at = startOf i + p
            if at <= 2
              then pure ("no Backspace at " <> show at, Just model)
              else do
                rowSelect i p p
                press "Backspace"
                pure ("Backspace in row " <> show i <> " at " <> show p, Just (pushText (T.take (at - 1) model.text <> T.drop at model.text) model))
        | kind < 40
        , Just (i, j) <- pickTwo open -> do
            source <- rowText i
            target <- rowText j
            let lowest k = if startOf k == 0 then 2 else 0
                a = lowest i + fromIntegral r3 `mod` max 1 (T.length source - lowest i)
                b = min (T.length source) (a + 1 + fromIntegral r2 `mod` 4)
                p = lowest j + fromIntegral (r3 `div` 7) `mod` max 1 (T.length target + 1 - lowest j)
            if a >= b || p > T.length target
              then pure ("no text to drag", Just model)
              else do
                q <- rowDrag i a b j p False
                let ga = startOf i + a
                    gb = startOf i + b
                    gq = startOf j + q
                    word = T.take (gb - ga) (T.drop ga model.text)
                    moved
                      | gq <= ga = T.take gq model.text <> word <> T.take (ga - gq) (T.drop gq model.text) <> T.drop gb model.text
                      | otherwise = T.take ga model.text <> T.take (gq - gb) (T.drop gb model.text) <> word <> T.drop gq model.text
                pure ("drag " <> show a <> "-" <> show b <> " of row " <> show i <> " to " <> show q <> " of row " <> show j, Just (pushText moved model))
        | kind < 44
        , Just i <- pick open -> do
            t <- rowText i
            let a = fromIntegral r3 `mod` (T.length t + 1)
                b = fromIntegral r2 `mod` (T.length t + 1)
            rowSelect i a b
            pure ("select " <> show a <> "-" <> show b <> " in row " <> show i, Just model)
        | kind < 52 || null open -> do
            let i = fromIntegral r2 `mod` count
            rowHeaderAt ui i >>= click
            pure ("toggle row " <> show i, Just model)
        | kind < 58 -> do
            let i = fromIntegral r2 `mod` count
            rowHeaderAt ui i >>= focus
            pure ("focus the header of row " <> show i, Just model)
        | kind < 64 -> do
            let i = fixed + fromIntegral r2 `mod` max 1 (count - fixed)
                by = if even r3 then -1 else 1
            if i >= count
              then pure ("no row to move", Just model)
              else do
                rowHeaderAt ui i >>= focus
                press (if by < 0 then "Alt+ArrowUp" else "Alt+ArrowDown")
                pure ("move row " <> show i <> " by " <> show by, Just (maybe model (\(r, _) -> stepText (assemble r) model) (rows >>= SlideRows.moveRow i (i + by))))
        | kind < 69 -> do
            let i = fixed + fromIntegral r2 `mod` max 1 (count - fixed)
            case rows >>= SlideRows.deleteRow i of
              Nothing -> pure ("no row to delete", Just model)
              Just (r, _) -> do
                find ui (".editor-slides > li:nth-child(" <> show (i + 1) <> ") .slide-row-delete") >>= click
                pure ("delete row " <> show i, Just (pushText (assemble r) model))
        | kind < 73
        , Just r <- rows -> do
            let at = maybe (length r.rows) (+ 1) (head [k | (k, (key, _)) <- zip [0 ..] lay.starts, key == RowKey lay.focused])
            find ui ".editor-new-slide" >>= click
            pure ("new slide at " <> show at, Just (pushText (assemble (fst (newRow (RowKey 0) "New slide" at r))) model))
        | kind < 80 -> do
            inList
            press "Control+z"
            pure ("undo", Just (undoModel model))
        | kind < 86 -> do
            inList
            press "Control+y"
            pure ("redo", Just (redoModel model))
        -- A step of the search: no text changes, and a closed row with the
        -- match opens, the others staying as they are. F3 where a row's
        -- text has the focus, which moves the focus to the match's row;
        -- Next in the panel elsewhere, the focus staying there.
        -- One step in three is to a regular expression's match across a
        -- row's edge ("line.", then the next slide's heading), with F3 in
        -- an open row's text when there is one: the row the match starts
        -- in takes the focus and shows its part of the match, the editor
        -- keeping it whole, the invariant's one exception.
        | kind < 90
        , r3 `mod` 3 == 0 -> do
            searching
            findAsked True walkAcross
            label <- case pick open of
              Just i -> do
                rowSelect i 0 0
                press "F3"
                pure ("F3 across a row's edge from row " <> show i)
              Nothing -> do
                find ui ".editor-search-next" >>= click
                pure "search step across a row's edge"
            findAsked False walkQuery
            pure (label, Just model)
        | kind < 90 -> do
            searching
            at <- slideFocus
            if "text " `T.isPrefixOf` at
              then press "F3" >> pure ("F3 in " <> at, Just model)
              else find ui ".editor-search-next" >>= click >> pure ("search step", Just model)
        -- Replace, twice when the selection is no match: the first selects
        -- the next match (opening its row), changing nothing, and the
        -- second replaces it and selects the next.
        | kind < 93 -> do
            searching
            let matchOf now =
                  let a = min now.anchor now.cursor
                      b = max now.anchor now.cursor
                   in if a < b && T.toLower (T.take (b - a) (T.drop a now.text)) == walkQuery then Just (a, b) else Nothing
            before <- walkLayout
            when (isNothing (matchOf before)) $ do
              find ui ".editor-search-replace" >>= click
              settle
            now <- walkLayout
            find ui ".editor-search-replace" >>= click
            pure $ case matchOf now of
              Just (a, b) -> ("replace at " <> show a, Just (pushText (T.take a now.text <> walkReplacement <> T.drop b now.text) model))
              Nothing -> ("replace, no match", Just model)
        | kind < 97
        , not (null open) -> do
            find ui ".editor-toolbar button.tool[aria-label=\"Bold\"]" >>= click
            pure ("bold", Nothing)
        | otherwise -> do
            problems <- findAll ui ".editor-problems"
            case problems of
              button : _ -> click button >> pure ("next problem", Just model)
              [] -> pure ("no problem to go to", Just model)
      where
        count = length lay.starts
        rows = SlideRows.fromLayout lay.text lay.starts
        fixed = maybe 0 SlideRows.fixedRows rows
        startOf i = maybe 0 snd (atMay lay.starts i)
        -- The title line's "# " keeps the caret after it.
        afterMark at = if at < 2 then 2 else at
        pick = pickFrom
        pickTwo xs
          | length xs < 2 = Nothing
          | otherwise =
              let size = length xs
                  ii = fromIntegral r2 `mod` size
                  jj = (ii + 1 + fromIntegral r3 `mod` (size - 1)) `mod` size
               in (,) <$> atMay xs ii <*> atMay xs jj
        pickFrom xs = if null xs then Nothing else atMay xs (fromIntegral r2 `mod` length xs)
        -- The search's panel open, asking for the walk's query and its
        -- replacement, opened from where the focus is in the list.
        searching = do
          shown <- findAll ui ".editor-search"
          when (null shown) $ do
            inList
            press "Control+f"
            field <- find ui ".editor-search-find"
            clear field
            typeText field walkQuery
            replacement <- find ui ".editor-search-replacement"
            clear replacement
            typeText replacement walkReplacement
        -- The search's text to find, as a regular expression or not.
        findAsked regexp text = do
          toggle <- find ui ".editor-search-regexp"
          pressed <- getAttribute toggle "aria-pressed"
          when (pressed /= Just (if regexp then "true" else "false")) (click toggle)
          field <- find ui ".editor-search-find"
          clear field
          typeText field text
        -- Undo and redo need the focus in the list: on a header if it is
        -- nowhere there.
        inList = do
          at <- slideFocus
          unless ("text " `T.isPrefixOf` at || "header " `T.isPrefixOf` at) (rowHeaderAt ui 0 >>= focus)

    -- The header of the row at an index.
    rowHeaderAt :: forall s. Mounted s Shell.Query Void m -> Int -> PageM s (Element s)
    rowHeaderAt ui i = find ui (".editor-slides > li:nth-child(" <> show (i + 1) <> ") .slide-row-toggle")

    -- The demo's "Hello, world", made a presentation with the deck as its
    -- text, open in the editor.
    openDeck :: forall s. Text -> PageM s (Mounted s Shell.Query Void m, IORef MemState)
    openDeck = openDeckWith True

    -- The same, waiting for CodeMirror or not.
    openDeckWith :: forall s. Bool -> Text -> PageM s (Mounted s Shell.Query Void m, IORef MemState)
    openDeckWith waiting text = do
      (opener, wiki) <- startWith m (Just "user-editor") (Page (slugs ["blog"]) (slugs ["hello-world"]))
      -- One shell at a time: the editor's, which a route followed moves.
      unmount opener
      makePresentation wiki text
      ui <- startOn m wiki helloEditor
      -- The editor waits for its CodeMirror in a fork
      -- ('Wiki.App.Editor.Browser.whileAttaching'), and the preview for its
      -- diagrams and frames (Wiki.App.Islands): once the program is quiet,
      -- the master is in place. A deck's first diagram fetches Mermaid,
      -- within the suite's deadline (thirty seconds,
      -- toolchain/wasm-test-wrapper.sh). A drawing the test holds is not
      -- waited for: the test's stub gives the program no promise
      -- (test-slides.js's wiki_test_mermaid).
      when waiting $ do
        waitQuiet
        masters <- findAll ui ".editor-cm .cm-content"
        when (null masters) $ expectationFailure "no CodeMirror in place once the editor was quiet"
      pure (ui, wiki)

-- | The presentation the tests edit: a title slide and three others,
-- with no line break at the end.
deck :: Text
deck = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second.", "", "## Three", "", "Third."]

-- | 'deck' with a link on its second slide and notes on its third, for
-- the steps through the preview's slides: a link to have the focus, and
-- cards of different heights.
browseDeck :: Text
browseDeck = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "[First](https://example.org/one).", "", "## Two", "", "Second.", "", "[[!notes]]", "Notes for the second slide, long enough to take a few lines under its card in the preview beside the rows. " <> T.replicate 6 "More of the notes, said as the slide is shown. ", "[[/notes]]", "", "## Three", "", "Third."]

-- | A presentation whose second and fourth slides have notes longer than
-- the preview beside the rows is tall, and whose fifth and last slide is
-- short, without notes.
notesDeck :: Text
notesDeck =
  T.intercalate "\n" (["# Deck", "", "## Notes", "", "Body."] <> notes <> ["", "## Three", "", "Third."] <> ["", "## Four", "", "Fourth."] <> notes <> ["", "## Five", "", "Fifth."])
  where
    paragraph = "An Asian call option pays the average price of the underlying over the trade's life minus the strike, rather than the price at maturity minus the strike. Two paths that end at the same price can pay very different amounts, depending on where the price was along the way."
    notes = ["", "[[!notes]]", paragraph, "", paragraph, "", paragraph, "[[/notes]]"]

-- | Where the line "## Two" and the line "Second." start in 'deck'.
twoStart, secondStart :: Int
twoStart = T.length (fst (T.breakOn "## Two" deck))
secondStart = T.length (fst (T.breakOn "Second." deck))

-- | The text of the editor's own CodeMirror, the master, which is the
-- text a document or the raw Markdown shows.
masterText :: Text
masterText = ".editor-cm:not(.slide-row-body) .cm-content"

-- | A presentation of twelve short slides of eight lines, each its
-- heading, a paragraph of five lines and a blank line: each fits.
shortDeck :: Text
shortDeck = T.intercalate "\n" (["# Short", ""] <> concatMap slide [1 .. 12 :: Int])
  where
    slide n = ["## Slide " <> show n, ""] <> ["Line " <> show k <> " of slide " <> show n <> "." | k <- [1 .. 5 :: Int]] <> [""]

-- | The line a slide of 'shortDeck' starts on, its heading.
shortSlideLine :: Int -> Int
shortSlideLine n = 3 + 8 * (n - 1)

-- | The deck the random walk starts from: a title slide, three slides, and
-- a formula KaTeX cannot read in the second, for "next problem".
walkDeck :: Text
walkDeck = T.intercalate "\n" ["# Walk", "", "## One", "", "First line.", "", "## Two", "", "Half: $\\frac{1}$ here.", "", "## Three", "", "Third line."]

-- | What the walk's search finds, in "First line." and "Third line.", and
-- what its Replace writes, which the search finds again (it does not
-- match case).
walkQuery, walkReplacement :: Text
walkQuery = "line"
walkReplacement = "LINE"

-- | A regular expression of the walk's whose match runs across a row's
-- edge: a line that ends with "line.", the blank line, and the next
-- slide's heading's marks.
walkAcross :: Text
walkAcross = "line\\.\\s+## "

-- | The presentation the search's tests search: "needle" once in "One",
-- not in "Two", twice in "Three" ("Needle" once), and an emoji in the
-- title before them.
searchDeck :: Text
searchDeck = T.intercalate "\n" ["# Deck 😀", "", "By me.", "", "## One", "", "A needle here.", "", "## Two", "", "Nothing.", "", "## Three", "", "Needle and needle."]

-- | What the search's panel says of the matches.
said :: Mounted s q o m -> PageM s Text
said ui = find ui ".editor-search-count" >>= textContent

-- | The closed rows' counts of matches, with the rows' titles.
headerCounts :: Mounted s q o m -> PageM s [(Text, Text)]
headerCounts ui = do
  rows <- findAll ui ".editor-slides .slide-row"
  counted <- for rows $ \r -> (,) <$> (findIn r ".slide-row-title" >>= textContent) <*> (findIn r ".slide-row-matches" >>= textContent)
  pure [c | c@(_, n) <- counted, not (T.null n)]

-- | Where the focus is (test-search.js's wiki_test_search_focus).
searchFocus :: PageM s Text
searchFocus = unsafeIOToPageM (fromJSText <$> js_search_focus)

-- | The marks of the matches drawn: in which row (-1 for the editor's own
-- text), the text marked, and whether it is the current match.
searchMarks :: PageM s [(Int, Text, Bool)]
searchMarks = fromMaybe [] . decodeStrict . encodeUtf8 <$> unsafeIOToPageM (fromJSText <$> js_search_marks)

-- | The walk's model: the text, the texts an undo goes back to (the last
-- first) and those a redo goes forward to.
data Model = Model
  { text :: Text
  , past :: [Text]
  , future :: [Text]
  }

-- | A step that made the text this: one more entry of the history, unless
-- the text did not change.
pushText :: Text -> Model -> Model
pushText new model
  | new == model.text = model
  | otherwise = Model {text = new, past = model.text : model.past, future = []}

-- | A structural step the page made: one more entry of the history even
-- when the text is the same (two rows of the same text swapped).
stepText :: Text -> Model -> Model
stepText new model = Model {text = new, past = model.text : model.past, future = []}

undoModel, redoModel :: Model -> Model
undoModel model = case model.past of
  p : ps -> Model {text = p, past = ps, future = model.text : model.future}
  [] -> model
redoModel model = case model.future of
  f : fs -> Model {text = f, past = model.text : model.past, future = fs}
  [] -> model

-- | A text with another put in at a character.
insertAt :: Int -> Text -> Text -> Text
insertAt at typed whole = T.take at whole <> typed <> T.drop at whole

-- | The next number of the walk's generator (a linear congruential one,
-- Knuth's MMIX constants), and the generator after it.
nextRandom :: Word64 -> (Word64, Word64)
nextRandom g = let g' = g * 6364136223846793005 + 1442695040888963407 in (g' `div` 8589934592, g')

-- | The master's text, its selection, the row whose text had the focus
-- last, and the rows' keys and starts, in characters, as the component
-- reads them.
data WalkLayout = WalkLayout
  { text :: Text
  , anchor :: Int
  , cursor :: Int
  , focused :: Int
  , starts :: [(RowKey, Int)]
  }

instance FromJSON WalkLayout where
  parseJSON = withObject "WalkLayout" $ \o -> do
    text <- o .: "text"
    anchor <- o .: "anchor"
    cursor <- o .: "head"
    focused <- o .: "focused"
    pairs <- o .: "rows"
    pure WalkLayout {text, anchor, cursor, focused, starts = [(RowKey k, s) | (k, s) <- pairs]}

walkLayout :: PageM s WalkLayout
walkLayout = do
  json <- unsafeIOToPageM (fromJSText <$> js_master_layout)
  maybe (expectationFailure ("no layout: " <> json) >> pure (WalkLayout "" 0 0 (-1) [])) pure (decodeStrict (encodeUtf8 json))

-- | The indices of the open rows.
openRowIndices :: PageM s [Int]
openRowIndices = fromMaybe [] . decodeStrict . encodeUtf8 <$> unsafeIOToPageM (fromJSText <$> js_open_rows)

-- | A deck to measure: its look, a title slide, slides of 1, 3, … 29
-- paragraphs, a slide with an image 600 pixels wide, one with an @html@
-- frame taller than the slide, one with formulas, one with a block of
-- each other kind, a title slide whose title runs below the slide, a
-- heading of one unbroken word, a heading that leaves its body no room,
-- and one with a diagram
-- that, under three paragraphs, the slide cannot hold.
fitDeck :: Text -> Text -> Text
fitDeck theme aspect =
  T.intercalate "\n\n" $
    ["# Fits", "[[!style]]{theme=" <> theme <> " aspect=" <> aspect <> "}"]
      <> concat [("## Paragraphs " <> show k) : replicate k "A paragraph of its own, one line long." | k <- [1, 3 .. 29 :: Int]]
      <> ["## Image", "Above it.", "![A picture](attachment:none.png){width=600 height=600}"]
      <> ["## Frame", "```html\n<div style=\"height: 2000px\">Tall</div>\n```"]
      <> ["## Formulas", "$$\\sum_{i=1}^{n} i = \\frac{n(n+1)}{2}$$", "$$\\int_0^1 x^2 \\, dx = \\frac{1}{3}$$", "$$\\prod_{k=1}^{n} k = n!$$"]
      <> ["## Kinds", "```haskell\nmain = pure ()\n```", "| a | b |\n|---|---|\n| 1 | 2 |", "> Quoted.", "> [!NOTE]\n> A box.", "- one\n- two", "`code` and **strong**"]
      <> ["# " <> T.unwords (replicate 60 "Section"), "Under the title."]
      <> ["## " <> T.replicate 120 "W", "Text."]
      <> ["## " <> T.unwords (replicate 60 "Heading"), "A paragraph of its own, one line long.", "A paragraph of its own, one line long.", "A paragraph of its own, one line long.", "A paragraph of its own, one line long."]
      <> ["## Diagram", "Above it.", "And more.", "And more still.", "```mermaid\ngraph TD\n" <> T.intercalate "\n" ["  N" <> show i <> " --> N" <> show (i + 1) | i <- [1 .. 12 :: Int]] <> "\n```"]

-- | A deck where a slide uses a macro an earlier one defines, and two
-- slides refer to footnotes.
macros :: Text
macros =
  T.intercalate
    "\n"
    ["# Macros", "", "## Define", "", "$\\newcommand{\\Rplus}{\\mathbb{R}^{+}}$ defined.", "", "## Use", "", "$x \\in \\Rplus$ and a note[^n].", "", "## Later", "", "Another note[^m].", "", "[^n]: First.", "", "[^m]: Second."]

-- | The fits the editor marks beside its slides' handles.
editorFits :: PageM s [Text]
editorFits = do
  json <- unsafeIOToPageM (fromJSText <$> js_slide_fits)
  pure (fromMaybe [] (decodeStrict (encodeUtf8 json)))

-- | The fits the editor's preview shows on its cards ("fits", "tight",
-- "overflowing" or "unmeasured"), every slide's in the order of the deck:
-- the preview's own classes, which it sets from its measures.
previewFits :: Mounted s q o m -> PageM s [Text]
previewFits ui = do
  frames <- findAll ui ".editor-preview .slides-preview .slide-frame"
  traverse (fmap (fromMaybe "" . head . mapMaybe (T.stripPrefix "slide-fit-")) . classes) frames

-- | 'CardSizes' is how a card of the editor's preview is laid out
-- (test-slides.js's wiki_test_card_sizes): the font sizes of the slide's
-- title, body, footer and first inline code, and the slide's own box, in
-- CSS pixels of the card's 1024-pixel layout.
data CardSizes = CardSizes {title :: Double, body :: Double, footer :: Double, code :: Double, width :: Double, height :: Double}

instance FromJSON CardSizes where
  parseJSON = withObject "CardSizes" $ \o -> CardSizes <$> o .: "title" <*> o .: "body" <*> o .: "footer" <*> o .: "code" <*> o .: "width" <*> o .: "height"

-- | How the card of the slide of this number is laid out; the test fails
-- when there is no such card.
cardSizes :: Int -> PageM s CardSizes
cardSizes n = do
  json <- unsafeIOToPageM (fromJSText <$> js_card_sizes n)
  maybe (expectationFailure ("no card of slide " <> show n <> ": " <> toS json) >> pure (CardSizes 0 0 0 0 0 0)) pure (decodeStrict (encodeUtf8 json))

-- | 'CardListing' is the listing that scrolls on a card of the editor's
-- preview (test-slides.js's wiki_test_card_listing): its font size, and
-- how many of its own lines its box shows.
data CardListing = CardListing {font :: Double, lines :: Double}

instance FromJSON CardListing where
  parseJSON = withObject "CardListing" $ \o -> CardListing <$> o .: "font" <*> o .: "lines"

-- | The listing that scrolls on the card of the slide of this number; the
-- test fails when there is none.
cardListing :: Int -> PageM s CardListing
cardListing n = do
  json <- unsafeIOToPageM (fromJSText <$> js_card_listing n)
  maybe (expectationFailure ("no listing on the card of slide " <> show n <> ": " <> toS json) >> pure (CardListing 0 0)) pure (decodeStrict (encodeUtf8 json))

-- | The font size of each paragraph in the body of the card of the slide
-- of this number, in order, in CSS pixels of the card's 1024-pixel layout
-- (test-slides.js's wiki_test_card_paragraphs); the test fails when there
-- is no such card.
cardParagraphs :: Int -> PageM s [Double]
cardParagraphs n = do
  json <- unsafeIOToPageM (fromJSText <$> js_card_paragraphs n)
  maybe (expectationFailure ("no card of slide " <> show n <> ": " <> toS json) >> pure []) pure (decodeStrict (encodeUtf8 json))

-- | A measure of the preview's cards, as the log keeps it.
data Measure = Measure {diagrams :: Int, drawn :: Int}

instance FromJSON Measure where
  parseJSON = withObject "Measure" $ \o -> Measure <$> o .: "diagrams" <*> o .: "drawn"

-- | The measures of the preview's cards since the log started.
fitLog :: PageM s [Measure]
fitLog = do
  json <- unsafeIOToPageM (fromJSText <$> js_fit_log)
  pure (maybe [] fst (decodeStrict (encodeUtf8 json) >>= parseMaybe (\o -> (,) <$> o .: "log" <*> (o .: "times" :: Parser [Double]))))

-- | How long each measure of every card took, in milliseconds.
fitTimes :: PageM s [Double]
fitTimes = do
  json <- unsafeIOToPageM (fromJSText <$> js_fit_log)
  pure (maybe [] snd (decodeStrict (encodeUtf8 json) >>= parseMaybe (\o -> (,) <$> (o .: "log" :: Parser [Measure]) <*> o .: "times")))

-- | The slide the slides view shows, at a width, as 'js_slide_cut' finds
-- it.
data Cut = Cut {ready :: Bool, cut :: Bool, width :: Double, slide :: Int}

instance FromJSON Cut where
  parseJSON = withObject "Cut" $ \o -> Cut <$> o .: "ready" <*> (fromMaybe False <$> o .:? "cut") <*> (fromMaybe 0 <$> o .:? "width") <*> (fromMaybe 0 <$> o .:? "slide")

slideCut :: Int -> PageM s Cut
slideCut width = do
  json <- unsafeIOToPageM (fromJSText <$> js_slide_cut width)
  maybe (expectationFailure ("no slide: " <> json)) pure (decodeStrict (encodeUtf8 json))

-- | The text of the body of the preview's card with this title.
bodyText :: Mounted s q o m -> Text -> PageM s Text
bodyText ui title = do
  frames <- findAll ui ".editor-preview .slide-frame:not(.slide-offstage)"
  titled <- filterM (\f -> (== title) <$> (findIn f ".slide-title" >>= textContent)) frames
  maybe (expectationFailure ("no card " <> title)) (\f -> findIn f ".slide-body" >>= textContent) (head titled)

-- | What the rows' live region says last.
status :: Mounted s q o m -> PageM s Text
status ui = find ui ".editor-slides-status" >>= textContent

-- | The delete button of the row with this title.
rowDelete :: Mounted s q o m -> Text -> PageM s (Element s)
rowDelete ui title = do
  rows <- findAll ui ".editor-slides .slide-row"
  named <- filterM (\r -> (== title) <$> (findIn r ".slide-row-title" >>= textContent)) rows
  maybe (expectationFailure ("no row " <> title)) (`findIn` ".slide-row-delete") (head named)

-- | Cancel, and keep the draft: the editor goes, its work kept as a draft.
keepDraft :: Mounted s q o m -> PageM s ()
keepDraft ui = do
  find ui ".editor-cancel" >>= click
  buttons <- findAll ui ".editor-cancel-confirm button"
  named <- filterM (fmap (T.isInfixOf "Keep the draft") . textContent) buttons
  maybe (expectationFailure "no Keep the draft") click (head named)
  -- The draft is stored before the editor goes.
  waitQuiet
  length <$> findAll ui ".editor-form" `shouldReturn` 0

-- | The rows' titles, in the order of the rows; and the open rows'.
rowTitles :: Mounted s q o m -> PageM s [Text]
rowTitles ui = findAll ui ".editor-slides .slide-row-title" >>= traverse textContent

openTitles :: Mounted s q o m -> PageM s [Text]
openTitles ui = findAll ui ".editor-slides .slide-row.open .slide-row-title" >>= traverse textContent

-- | The header of the row with this title.
rowHeader :: Mounted s q o m -> Text -> PageM s (Element s)
rowHeader ui title = do
  rows <- findAll ui ".editor-slides .slide-row"
  named <- filterM (\r -> (== title) <$> (findIn r ".slide-row-title" >>= textContent)) rows
  maybe (expectationFailure ("no row " <> title)) (`findIn` ".slide-row-toggle") (head named)

-- | Where in the row at an index a click on the middle of its text puts
-- the cursor, as the row's CodeMirror reads that point
-- (test-slides.js's wiki_test_slide_row_middle); -1 without the row.
rowMiddle :: Int -> PageM s Int
rowMiddle i = unsafeIOToPageM (js_row_middle i)

-- | 'Caret' is what a reader sees of the caret in a row
-- (test-slides.js's wiki_test_slide_row_caret): whether the row's text
-- has the focus, where its cursor is, and what keeps the caret from being
-- drawn there.
data Caret = Caret {focus :: Bool, head :: Int, faults :: [Text]}
  deriving stock (Eq, Show)

instance FromJSON Caret where
  parseJSON = withObject "Caret" $ \o -> Caret <$> o .: "focus" <*> o .: "head" <*> o .: "faults"

rowCaret :: Int -> PageM s Caret
rowCaret i = do
  json <- unsafeIOToPageM (fromJSText <$> js_row_caret i)
  maybe (expectationFailure ("no caret read: " <> toS json)) pure (decodeStrict (encodeUtf8 json))

-- | 'Pane' is where the editor's preview pane is (test-slides.js's
-- wiki_test_preview_pane): the cards shown in it, by their numbers from
-- 1; where the top of the card asked about is below the pane's top, how
-- far the pane can be scrolled below its foot, and its bottom margin; the
-- pane's scrollbar-gutter; the height of what the pane shows, and how far
-- down it can still be scrolled.
data Pane = Pane {shown :: [Int], top :: Double, past :: Double, margin :: Double, gutter :: Text, height :: Double, end :: Double}
  deriving stock (Show)

instance FromJSON Pane where
  parseJSON = withObject "Pane" $ \o -> Pane <$> o .: "shown" <*> o .: "top" <*> o .: "past" <*> o .: "margin" <*> o .: "gutter" <*> o .: "height" <*> o .: "end"

-- | A key pressed in the row at an index and at once a click at a position
-- of its text (test-slides.js's wiki_test_slide_row_key_then_click), and
-- where the row's cursor was after each: [] when there was no row or the
-- position was not in sight.
rowKeyThenClick :: Int -> Text -> Int -> PageM s [Int]
rowKeyThenClick i key at = do
  json <- perform (fromJSText <$> js_row_key_then_click i (toJSText key) at)
  maybe (expectationFailure ("no heads: " <> toS json)) pure (decodeStrict (encodeUtf8 json))

-- | 'Alone' is where the editor's preview shown alone is (test-slides.js's
-- wiki_test_preview_alone): the top of the card asked about below the
-- window's top, where the bars that stay at the window's top end, and how
-- far the window is scrolled.
data Alone = Alone {top :: Double, bars :: Double, scrolled :: Double}
  deriving stock (Show)

instance FromJSON Alone where
  parseJSON = withObject "Alone" $ \o -> Alone <$> o .: "top" <*> o .: "bars" <*> o .: "scrolled"

-- | The card of a slide in the editor's preview shown alone is just below
-- the bars that stay at the top of the window, which has scrolled to it:
-- its top at most 0.75rem (12 pixels) and a pixel of rounding below them.
belowBars :: Int -> PageM s ()
belowBars slide = do
  json <- unsafeIOToPageM (fromJSText <$> js_preview_alone slide)
  case decodeStrict (encodeUtf8 json) :: Maybe Alone of
    Just alone -> do
      -- The window scrolled, so the bars stay over what it shows.
      alone.scrolled `shouldSatisfy` (> 0)
      (alone.top - alone.bars) `shouldSatisfy` (\d -> d >= -1 && d <= 13)
    Nothing -> expectationFailure ("no preview read: " <> toS json)

-- | Do something that brings the cursor's slide into view in the editor's
-- preview, and wait until it has (jsbits/slide-fit.js's follow, which a
-- render or the pane's opening starts, the second outside the program)
-- and the cards' scale is the one for the pane's width, which the measure
-- writes a frame later: the number of the card brought into view last.
followedAfter :: PageM s () -> PageM s Int
followedAfter act = do
  followed <- unsafeIOToPageM js_preview_followedPromise
  act
  waitQuiet
  unsafeIOToPageM (wait followed)
  unsafeIOToPageM (js_preview_scaledPromise >>= wait)
  unsafeIOToPageM js_preview_followed_last

previewPane :: Int -> PageM s Pane
previewPane slide = do
  json <- unsafeIOToPageM (fromJSText <$> js_preview_pane slide)
  maybe (expectationFailure ("no pane read: " <> toS json)) pure (decodeStrict (encodeUtf8 json))

-- | 'Shown' is a CodeMirror's selection, anchor and head, and the page's
-- selection in its text, which is what the browser draws: nothing when
-- the page's selection is elsewhere.
data Shown = Shown {selection :: (Int, Int), drawn :: Maybe (Int, Int)}
  deriving stock (Eq, Show)

instance FromJSON Shown where
  parseJSON = withObject "Shown" $ \o -> do
    selection <- pair =<< o .: "selection"
    drawn <- traverse pair =<< o .:? "drawn"
    pure Shown {selection, drawn}
    where
      pair :: [Int] -> Parser (Int, Int)
      pair = \case
        [a, b] -> pure (a, b)
        _ -> empty

-- | What is selected and drawn in the CodeMirror whose text a selector
-- finds.
shownIn :: Text -> PageM s Shown
shownIn content = do
  json <- unsafeIOToPageM (fromJSText <$> js_cm_selection (toJSText content))
  maybe (expectationFailure ("no CodeMirror at " <> toS content <> ": " <> toS json)) pure (decodeStrict (encodeUtf8 json))

-- | A double click on a word in the CodeMirror whose text a selector finds
-- selects that word, and the browser draws it; and a drag of the mouse
-- from past the end of one line to past the end of a line below
-- (test-slides.js's wiki_test_cm_drag) selects from the one line's end to
-- the other's, drawn too. After the press and after every move and the
-- release, the selection was anchored where the press was, was drawn as
-- it was, and its head never went back. The word's range and the drag's
-- are given in the CodeMirror's own positions, the drag's from line end
-- to line end.
selectsByPointer :: Text -> Text -> (Int, Int) -> (Int, Int) -> PageM s ()
selectsByPointer content word wordRange dragged = do
  perform (js_cm_double_click (toJSText content) (toJSText word)) `shouldReturn` True
  shownIn content `shouldReturn` Shown {selection = wordRange, drawn = Just wordRange}
  json <- perform (fromJSText <$> js_cm_drag (toJSText content) (fst dragged) (snd dragged) 8)
  samples :: [Shown] <- maybe (expectationFailure ("no samples: " <> toS json)) pure (decodeStrict (encodeUtf8 json))
  -- The press, the eight moves and the release.
  length samples `shouldBe` 10
  [s | s <- samples, fst s.selection /= fst dragged || s.drawn /= Just s.selection] `shouldBe` []
  let heads = [snd s.selection | s <- samples]
  and (zipWith (<=) heads (drop 1 heads)) `shouldBe` True
  -- And once the program has answered the drag.
  shownIn content `shouldReturn` Shown {selection = dragged, drawn = Just dragged}

-- | What one types into in the open row with this title. A row opened
-- gets its CodeMirror once the program is quiet ('openRowContent'): read
-- after 'rowSelect', or a 'waitQuiet', in that row.
rowContent :: Mounted s q o m -> Text -> PageM s (Element s)
rowContent ui title = do
  rows <- findAll ui ".editor-slides .slide-row.open"
  named <- filterM (\r -> (== title) <$> (findIn r ".slide-row-title" >>= textContent)) rows
  maybe (expectationFailure ("no open row " <> title)) (`findIn` ".cm-content") (head named)

-- | What one types into in the open row whose editor has the focus. A row
-- opened comes with its CodeMirror a task later, which the program waits
-- for ('Wiki.App.Editor.Browser.whileAttaching'), so it is there once the
-- program is quiet. The focus read is the browser's own (:focus), set as
-- the row takes it: CodeMirror's class cm-focused follows it by a timer of
-- its own, ten milliseconds later.
openRowContent :: Mounted s q o m -> PageM s (Element s)
openRowContent ui = do
  waitQuiet
  findAll ui ".editor-slides .cm-content:focus" >>= \case
    [content] -> pure content
    found -> expectationFailure ("not one row's text with the focus, but " <> show (length found))

-- | The text of the row at an index ("" when it is closed), its
-- selection, and whether it has the focus; select in it, in characters.
rowText :: Int -> PageM s Text
rowText i = unsafeIOToPageM (fromJSText <$> js_row_text i)

-- A row shown open gets its CodeMirror in a fork the program waits for
-- ('Wiki.App.Editor.Browser.whileAttaching'): the selection waits until
-- the program is quiet, when the row's editor is there to take it, so that
-- what is typed next goes where the test means. (The editor may move it:
-- the title line's guard keeps it out of the "# ".)
rowSelect :: Int -> Int -> Int -> PageM s ()
rowSelect i anchor h = do
  waitQuiet
  perform (js_row_select i anchor h) >>= (`shouldBe` True)

-- | Press Ctrl+Z until the editor's text is this one, at most ten times.
-- CodeMirror cuts typing into entries of its history by its own clock (a
-- pause of half a second between two keys starts another entry), so how
-- many undos take back what a test typed key by key depends on the
-- machine's speed. An example whose subject is not that count undoes this
-- way.
undoUntil :: Mounted s q o m -> Text -> PageM s ()
undoUntil ui wanted = go (1 :: Int)
  where
    go k = do
      press "Control+z"
      now <- markdown ui
      when (now /= wanted) $ if k >= 10 then now `shouldBe` wanted else go (k + 1)

rowSelection :: Int -> PageM s (Int, Int)
rowSelection i = do
  json <- unsafeIOToPageM (fromJSText <$> js_row_selection i)
  pure $ case decodeStrict (encodeUtf8 json) of
    Just [a, b] -> (a, b)
    _ -> (-1, -1)

rowFocused :: Int -> PageM s Bool
rowFocused i = unsafeIOToPageM (js_row_focused i)

-- | Drag the text from one place to another of the row at an index and
-- drop it in another row at a place (test-slides.js's
-- wiki_test_slide_drag), with the copy key or not; where in that row the
-- drop landed.
rowDrag :: Int -> Int -> Int -> Int -> Int -> Bool -> PageM s Int
rowDrag source a b target at copy = do
  -- Both rows' CodeMirrors in place: they come once the program is quiet.
  waitQuiet
  rowText source >>= (`shouldSatisfy` (not . T.null))
  rowText target >>= (`shouldSatisfy` (not . T.null))
  perform (js_slide_drag source a b target at copy)

-- | Whether the cursor of the row at an index can be seen.
rowCursorSeen :: Int -> PageM s Bool
rowCursorSeen i = unsafeIOToPageM (js_row_cursor_seen i)

-- | Where the focus is in the rows' list (test-slides.js's
-- wiki_test_slide_focus).
slideFocus :: PageM s Text
slideFocus = unsafeIOToPageM (fromJSText <$> js_slide_focus)

-- | A drop of a file on the element a selector finds; a paste of a file
-- with a text beside it, and whether its default was prevented.
dropFile :: Text -> Text -> Text -> Text -> IO ()
dropFile selector name mediaType base64 = evaluate =<< js_drop_file (toJSText selector) (toJSText name) (toJSText mediaType) (toJSText base64)

pasteFile :: Text -> Text -> Text -> Text -> Text -> IO Bool
pasteFile selector text name mediaType base64 = evaluate =<< js_paste (toJSText selector) (toJSText text) (toJSText name) (toJSText mediaType) (toJSText base64)

-- | The text of a row of a text's fresh cut.
rowTextOf :: Text -> Int -> Text
rowTextOf text i = maybe "" (\r -> r.text) (atMay (fst (cutRows (RowKey 0) text)).rows i)

-- | Where a line of a text ends.
lineEnd :: Text -> Int -> Int
lineEnd text n = lineStart text n + maybe 0 T.length (atMay (T.splitOn "\n" text) (n - 1))

-- | One of the two buttons of the switch between slide by slide and the
-- raw Markdown, by its text.
modeButton :: Mounted s q o m -> Text -> PageM s (Element s)
modeButton ui label = do
  buttons <- findAll ui ".editor-slides-mode button"
  named <- filterM (fmap (== label) . textContent) buttons
  maybe (expectationFailure ("no button " <> label)) pure (head named)

-- | The titles of the slides the preview shows.
cardTitles :: Mounted s q o m -> PageM s [Text]
cardTitles ui = findAll ui ".editor-preview .slides-preview .slide-frame:not(.slide-offstage) .slide-title" >>= traverse textContent

-- | Where a line of a text starts, in characters (the text is ASCII, so
-- characters are UTF-16 units).
lineStart :: Text -> Int -> Int
lineStart text n = sum (map ((+ 1) . T.length) (take (n - 1) (T.splitOn "\n" text)))

-- | Wait until the slides' rows are settled, and check that they are: the
-- program quiet ('waitQuiet'), so that the re-cut after the check's
-- counted pause has run (Editor's 'recutRows'), then the master's layout
-- one that a re-cut of every row leaves as it is
-- ("Wiki.Core.SlideRows.recut"), and the list showing as many rows. A
-- step that changed a row's text leaves the rows as they were until that
-- re-cut; a walk that reads the layout and the rows' list before it reads
-- two different cuts. It waited 300 or 600 ms first, which a loaded
-- machine did not always give, then retried a settle and the reads until
-- they agreed.
rowsSettled :: PageM s ()
rowsSettled = do
  waitQuiet
  lay <- walkLayout
  shown <- unsafeIOToPageM js_row_count
  case SlideRows.fromLayout lay.text lay.starts of
    Nothing -> expectationFailure ("no rows in the layout: " <> show lay.starts)
    Just rows -> do
      let everyRow = [r.key | r <- rows.rows]
          again = fst (SlideRows.recut (RowKey 0) Nothing everyRow rows)
      unless (SlideRows.rowStarts again == SlideRows.rowStarts rows) (expectationFailure ("the rows are not cut again: " <> show (SlideRows.rowStarts rows)))
      unless (shown == length rows.rows) (expectationFailure ("the list shows " <> show shown <> " rows, the layout has " <> show (length rows.rows)))
