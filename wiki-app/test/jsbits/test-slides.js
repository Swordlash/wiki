// The rows of a presentation's editor slide by slide, for the browser
// tests (Test.Browser.SlideEditor): the list's items in order, a row's
// CodeMirror reached through the object web/src/editor.js's attachRow puts
// on its host. Offsets are characters (code points).
function wikiTestSlideRow(index) {
  return document.querySelectorAll(".editor-slides > li")[index]?.querySelector(".slide-row-body")?.wikiRow ?? null;
}

// The fits the rows' headers show, as JSON, in the order of the rows.
function wiki_test_slide_fits() {
  return JSON.stringify([...document.querySelectorAll(".editor-slides .slide-row")].map((row) => row.dataset.fit ?? ""));
}

// The text of the row at an index, "" when it is closed.
function wiki_test_slide_row_text(index) {
  return wikiTestSlideRow(index)?.text() ?? "";
}

// Whether the row at an index shows a completion's list that takes its
// keys now (Test.Browser.Text's listReady, for a row).
function wiki_test_slide_row_completion_ready(index) {
  return wikiTestSlideRow(index)?.completionReady() ?? false;
}

// Wait until the completion of the row at an index has its answer and the
// list it shows takes its keys (web/src/editor.js's takesKeys), as
// test-editor.js's wiki_test_editor_completion_takes_keys waits for the
// editor's: "ready" then, "no list" for an answer that shows none,
// "pending" at the deadline `ms`, the suite's watchdog, and "no row"
// without the row.
function wiki_test_slide_row_completion_takes_keys(index, ms) {
  const row = wikiTestSlideRow(index);
  if (!row) return Promise.resolve("no row");
  const ready = row.completionTakesKeys().then((shown) => (shown ? "ready" : "no list"));
  return Promise.race([ready, new Promise((resolve) => setTimeout(() => resolve("pending"), ms))]);
}

// Select from anchor to head in the row at an index, and give the row the
// focus, as a click would: whether the row had its editor to select in (a
// row shown open gets its CodeMirror a moment later); and the row's
// selection, as JSON [anchor, head].
function wiki_test_slide_row_select(index, anchor, head) {
  const row = wikiTestSlideRow(index);
  row?.select(anchor, head);
  return row !== null;
}

// The rows' editors put in place `ms` milliseconds late, or at once for 0:
// a row shown open before its CodeMirror is there, as on a slow machine.
// The promise each attach gives settles once the row is in place, late as
// it is, as the islands' own does, so the program waits for it.
function wiki_test_rows_late(ms) {
  const islands = globalThis.wikiTestRowIslands ?? globalThis.wikiIslands;
  globalThis.wikiTestRowIslands = islands;
  const late = (...args) => new Promise((resolve) => setTimeout(() => resolve(islands.attachRow(...args)), ms));
  globalThis.wikiIslands = ms > 0 ? { ...islands, attachRow: late } : islands;
}

function wiki_test_slide_row_selection(index) {
  return JSON.stringify(wikiTestSlideRow(index)?.selection() ?? []);
}

// Whether the row at an index has the focus.
function wiki_test_slide_row_focused(index) {
  return wikiTestSlideRow(index)?.hasFocus() ?? false;
}

// Mermaid's diagrams held until released ("hold"), or drawn as they come
// ("as-is"), the ones held drawn then: a diagram drawn, or failing, after
// the slides were measured.
function wiki_test_mermaid(how) {
  const islands = globalThis.wikiTestMermaidIslands ?? globalThis.wikiIslands;
  globalThis.wikiTestMermaidIslands = islands;
  if (how === "hold") {
    globalThis.wikiTestMermaidHeld = [];
    // Held, a drawing gives no promise: the program does not wait for a
    // diagram the test holds, and a test waits for the quiet program
    // meanwhile.
    globalThis.wikiIslands = {
      ...islands,
      renderMermaid: (...args) => {
        globalThis.wikiTestMermaidHeld.push(args);
      },
    };
  } else {
    globalThis.wikiIslands = islands;
    for (const held of globalThis.wikiTestMermaidHeld ?? []) islands.renderMermaid(...held);
    globalThis.wikiTestMermaidHeld = [];
  }
}

// How many times the editor published its problems to CodeMirror since the
// count started: calls of wiki_editor_problems (wiki-app/jsbits/editor.js),
// whichever host they were for. The program calls its JavaScript through
// the namespace its splice keeps on globalThis under a Symbol, so the
// function is wrapped there once, with a counter.
function wiki_test_publications_start() {
  for (const key of Object.getOwnPropertySymbols(globalThis)) {
    const api = globalThis[key];
    if (api && typeof api.wiki_editor_problems === "function" && !api.wikiTestCounted) {
      const publish = api.wiki_editor_problems;
      api.wiki_editor_problems = (...args) => {
        globalThis.wikiTestPublications = (globalThis.wikiTestPublications ?? 0) + 1;
        return publish(...args);
      };
      api.wikiTestCounted = true;
    }
  }
  globalThis.wikiTestPublications = 0;
}

function wiki_test_publications() {
  return globalThis.wikiTestPublications ?? 0;
}

// Whether the cursor of the row at an index can be seen: inside the window
// and inside every element around it that scrolls.
function wiki_test_slide_row_cursor_seen(index) {
  const view = wikiTestSlideRow(index)?.view;
  const at = view?.coordsAtPos(view.state.selection.main.head);
  if (!at) return false;
  for (let element = view.scrollDOM.parentElement; element !== null; element = element.parentElement) {
    if (!/(auto|scroll)/.test(getComputedStyle(element).overflowY) || element.scrollHeight <= element.clientHeight) continue;
    const box = element.getBoundingClientRect();
    if (at.top < box.top || at.bottom > box.bottom) return false;
  }
  return at.top >= 0 && at.bottom <= window.innerHeight;
}

// What a reader sees of the caret in the row at an index, as JSON {focus,
// head, faults}: whether the row's text has the browser's focus, where the
// row's selection ends (UTF-16 units: the tests click in ASCII), and what
// keeps the caret from being drawn there, [] when nothing does. The rows'
// editors have no drawSelection, so the caret is the browser's own: drawn
// in the element with the focus, at the page's selection, which must be
// one collapsed point at the editor's cursor, with a box of some height
// inside the row's text and the window, in a colour that is not
// transparent, in an element that is visible.
function wiki_test_slide_row_caret(index) {
  const view = wikiTestSlideRow(index)?.view;
  if (!view) return JSON.stringify({ focus: false, head: -1, faults: ["no editor"] });
  const faults = [];
  const focus = document.activeElement === view.contentDOM;
  if (!focus) faults.push("the text does not have the focus");
  const head = view.state.selection.main.head;
  const selection = getSelection();
  if (selection.rangeCount === 0) faults.push("the page has no selection");
  else {
    if (!selection.isCollapsed) faults.push("the page's selection is not a point");
    if (!view.contentDOM.contains(selection.focusNode)) faults.push("the page's selection is outside the text");
    else {
      const at = view.posAtDOM(selection.focusNode, selection.focusOffset);
      if (at !== head) faults.push(`the page's selection is at ${at}, the editor's cursor at ${head}`);
      const range = selection.getRangeAt(0);
      // A point in an empty line is a place in an element, which has no
      // box of its own: the caret is drawn where CodeMirror says the
      // cursor is.
      const box = [...range.getClientRects()][0] ?? view.coordsAtPos(head) ?? range.getBoundingClientRect();
      const frame = view.scrollDOM.getBoundingClientRect();
      if (!(box.height > 0)) faults.push(`the caret's box is ${box.width}x${box.height}`);
      else if (box.top < frame.top - 1 || box.bottom > frame.bottom + 1 || box.left < frame.left - 1 || box.right > frame.right + 1) faults.push("the caret is outside the row's text");
      else if (box.top < 0 || box.bottom > window.innerHeight) faults.push("the caret is outside the window");
    }
  }
  const style = getComputedStyle(view.contentDOM);
  if (style.caretColor === "transparent" || /rgba\(.*,\s*0\)$/.test(style.caretColor)) faults.push(`the caret's colour is ${style.caretColor}`);
  if (style.visibility !== "visible") faults.push(`the text's visibility is ${style.visibility}`);
  for (let element = view.contentDOM; element !== null; element = element.parentElement) {
    const around = getComputedStyle(element);
    if (around.display === "none" || Number(around.opacity) === 0) faults.push(`${element.className || element.tagName} is not shown`);
  }
  return JSON.stringify({ focus, head, faults });
}

// A promise kept when the cards' scale in the editor's preview is the one
// for the width of their element (jsbits/slide-fit.js's wikiFitScale): at
// once, or when the measure next writes it.
function wiki_test_preview_scaled() {
  const root = document.querySelector(".editor-preview .slides-preview");
  const scaled = () => {
    const width = root.clientWidth;
    return root.style.getPropertyValue("--slide-scale") === (width > 0 ? String(Math.min(1, width / 1024)) : "1");
  };
  return new Promise((resolve) => {
    if (!root) return;
    if (scaled()) return resolve();
    const written = new MutationObserver(() => {
      if (!scaled()) return;
      written.disconnect();
      resolve();
    });
    written.observe(root, { attributes: true, attributeFilter: ["style"] });
  });
}

// A promise kept when the follow of the cursor's slide
// (jsbits/slide-fit.js's wiki_slides_follow) next brings a card into view.
// The number of the card brought into view last is kept for
// wiki_test_preview_followed_last. A watchdog breaks the promise when no
// card is brought into view in thirty seconds, the suite's deadline for
// the page: a follow that never comes fails the example rather than
// holding the suite until its own limit.
function wiki_test_preview_followed() {
  return new Promise((resolve, reject) => {
    const watchdog = setTimeout(() => reject(new Error("no card of the preview was brought into view")), 30000);
    globalThis.wikiSlidesFollowed = (number) => {
      globalThis.wikiTestFollowedLast = number;
      clearTimeout(watchdog);
      resolve();
    };
  });
}

// The number of the card the follow of the cursor's slide brought into
// view last, since wiki_test_preview_followed; 0 for none.
function wiki_test_preview_followed_last() {
  return globalThis.wikiTestFollowedLast ?? 0;
}

// Every number of the cursor's slide the editor's preview names
// (data-cursor-slide) from now on (wiki_test_cursor_slides). Each change is
// kept by the value it replaced (attributeOldValue), since a value a render
// gives and the next takes back before the observer is told is no longer
// on the element then; the value now is added when they are read.
function wiki_test_cursor_slides_start() {
  const root = document.querySelector(".editor-preview .slides-preview");
  const seen = [];
  globalThis.wikiTestCursorSlides = { root, seen };
  globalThis.wikiTestCursorWatch?.disconnect();
  if (!root) return;
  globalThis.wikiTestCursorWatch = new MutationObserver((records) => {
    for (const record of records) seen.push(record.oldValue ?? "");
  });
  globalThis.wikiTestCursorWatch.observe(root, { attributes: true, attributeOldValue: true, attributeFilter: ["data-cursor-slide"] });
}

// The shape of each "wiki-input" event of the open editor from now on, as
// "<typeof detail> <typeof cursorLine>" (wiki_test_input_shapes). The
// detail stays a string, which a program of an older release reads as the
// text (web/src/editor.js).
function wiki_test_input_shapes_start() {
  const host = document.querySelector(".editor-cm");
  const shapes = [];
  globalThis.wikiTestInputShapes = shapes;
  if (globalThis.wikiTestInputShapesOff) globalThis.wikiTestInputShapesOff();
  globalThis.wikiTestInputShapesOff = null;
  if (!host) return;
  const listener = (event) => shapes.push(typeof event.detail + " " + typeof event.cursorLine);
  host.addEventListener("wiki-input", listener);
  globalThis.wikiTestInputShapesOff = () => host.removeEventListener("wiki-input", listener);
}

// The shapes kept since wiki_test_input_shapes_start, as JSON.
function wiki_test_input_shapes() {
  return JSON.stringify(globalThis.wikiTestInputShapes ?? []);
}

// The numbers named since wiki_test_cursor_slides_start, in order, the
// one named now last, as JSON.
function wiki_test_cursor_slides() {
  const kept = globalThis.wikiTestCursorSlides;
  if (!kept) return "[]";
  const records = globalThis.wikiTestCursorWatch?.takeRecords() ?? [];
  for (const record of records) kept.seen.push(record.oldValue ?? "");
  return JSON.stringify([...kept.seen, kept.root?.dataset.cursorSlide ?? ""]);
}

// Text put in the editor's text at `at`, the cursor at `cursor`, and at once
// a click on the button a selector finds, in one call: the click comes
// before the preview's pause after typing ends, however busy the machine.
function wiki_test_insert_then_click(at, text, cursor, selector) {
  const contents = [...document.querySelectorAll(".editor-cm .cm-content")].filter((content) => content.wikiEditor);
  contents[contents.length - 1]?.wikiEditor.replace(at, at, text, cursor, cursor);
  document.querySelector(selector)?.click();
}

// The editor's preview pane given the closed pane's width and padding
// (web/style.css), open or closed: the open pane then lays its cards out
// as wide as the closed one, and opens without a change of size. The
// width the cards' element has inside the pane.
function wiki_test_preview_closed_width() {
  const pane = document.querySelector(".editor-preview");
  if (!pane) return 0;
  pane.style.width = "1024px";
  pane.style.padding = "0 1.25rem";
  return pane.querySelector(".slides-preview")?.clientWidth ?? 0;
}

// The editor's preview pane without the browser's scroll anchoring
// (overflow-anchor), which keeps the card at the pane's top in place while
// the cards above it change height: in a browser without it, a scroll made
// before the cards are scaled leaves the card where the old scale put it.
function wiki_test_preview_no_anchoring() {
  const pane = document.querySelector(".editor-preview");
  if (pane) pane.style.overflowAnchor = "none";
}

// The width the editor's preview's cards' element has now.
function wiki_test_preview_cards_width() {
  return document.querySelector(".editor-preview .slides-preview")?.clientWidth ?? 0;
}

// The editor's preview shown alone, which scrolls with the window, as JSON
// {top, bars, scrolled}: where the card numbered `slide` (from 1) is below
// the window's top, where the bars that stay at the top of the window end
// (the header and the editor's top), and how far the window is scrolled.
function wiki_test_preview_alone(slide) {
  const card = document.querySelector(`.editor-preview .slides-preview > .slide-frame[data-slide="${slide}"]`);
  const bars = [".wiki-header", ".editor-top"].map((s) => document.querySelector(s)?.getBoundingClientRect().bottom ?? 0);
  return JSON.stringify({ top: card ? card.getBoundingClientRect().top : NaN, bars: Math.max(...bars), scrolled: window.scrollY });
}

// Keep, from now on, the messages of the window's errors that say a
// ResizeObserver's callback changed the size of what it observes, which
// Chromium reports as "ResizeObserver loop completed with undelivered
// notifications" (wiki_test_resize_loops).
function wiki_test_resize_loops_start() {
  const seen = [];
  globalThis.wikiTestResizeLoops = seen;
  if (globalThis.wikiTestResizeLoopsOff) globalThis.wikiTestResizeLoopsOff();
  const listener = (event) => {
    if (String(event.message ?? "").includes("ResizeObserver loop")) seen.push(event.message);
  };
  window.addEventListener("error", listener);
  globalThis.wikiTestResizeLoopsOff = () => window.removeEventListener("error", listener);
}

// How many such errors were kept since wiki_test_resize_loops_start.
function wiki_test_resize_loops() {
  return globalThis.wikiTestResizeLoops?.length ?? 0;
}

// The editor's preview pane scrolled to its end, as an author scrolls it
// to a slide's notes: how far it scrolled.
function wiki_test_preview_to_end() {
  const pane = document.querySelector(".editor-preview");
  if (!pane) return 0;
  pane.scrollTop = pane.scrollHeight;
  return pane.scrollTop;
}

// Where the editor's preview pane is, as JSON {shown, top, past, margin,
// gutter, height, end}: the numbers (from 1) of the cards shown in it;
// where the top of the card numbered `slide` is below the pane's top
// (negative when it is above, out of sight), how far the pane can be
// scrolled below that card's foot, and the card's bottom margin, which the
// pane may scroll past. Under a slide shown alone, the foot and the margin
// are those of the buttons under it (WP5.149), which come after the card;
// the pane's scrollbar-gutter, which says whether
// the room of its scrollbar is kept when it does not scroll; the height
// the pane shows, and how far down it can still be scrolled. The browser
// the tests run in hides its scrollbars, which then take no room: what
// that room does to the cards' scale cannot be seen there.
function wiki_test_preview_pane(slide) {
  const pane = document.querySelector(".editor-preview");
  const frames = [...(pane?.querySelectorAll(".slides-preview .slide-frame") ?? [])];
  const shown = frames.flatMap((frame, i) => (frame.classList.contains("slide-offstage") ? [] : [i + 1]));
  const card = pane?.querySelector(`.slides-preview .slide-frame[data-slide="${slide}"]`);
  const gutter = pane ? getComputedStyle(pane).scrollbarGutter : "";
  const height = pane ? pane.clientHeight : 0;
  const end = pane ? pane.scrollHeight - pane.clientHeight - pane.scrollTop : 0;
  if (!pane || !card) return JSON.stringify({ shown, top: 0, past: 0, margin: 0, gutter, height, end });
  const box = pane.getBoundingClientRect();
  const own = card.getBoundingClientRect();
  const last = pane.querySelector(".slides-preview-controls") ?? card;
  const foot = last.getBoundingClientRect().bottom - box.top + pane.scrollTop;
  return JSON.stringify({ shown, top: own.top - box.top, past: pane.scrollHeight - foot, margin: parseFloat(getComputedStyle(last).marginBottom), gutter, height, end });
}

// Where in the row at an index a click on the middle of its text puts the
// cursor, as the row's CodeMirror reads that point (UTF-16 units: the
// tests click in ASCII); -1 without the row.
function wiki_test_slide_row_middle(index) {
  const view = wikiTestSlideRow(index)?.view;
  if (!view) return -1;
  const box = view.contentDOM.getBoundingClientRect();
  return view.posAtCoords({ x: box.left + box.width / 2, y: box.top + box.height / 2 }) ?? -1;
}

// The CodeMirror whose text a selector finds: a row's, or the editor's
// own (the master).
function wikiTestViewOf(selector) {
  const content = document.querySelector(selector);
  return content?.closest(".slide-row-body")?.wikiRow?.view ?? content?.closest(".editor-cm")?.wikiEditor?.view ?? null;
}

// A CodeMirror's selection and the page's selection in its text, which is
// what the browser draws: [anchor, head], or null for the page's
// selection when it is not in that text. UTF-16 units: the tests select
// ASCII.
function wikiTestSelectionIn(view) {
  const { anchor, head } = view.state.selection.main;
  const page = getSelection();
  const inside = page.rangeCount > 0 && view.contentDOM.contains(page.anchorNode) && view.contentDOM.contains(page.focusNode);
  const drawn = inside ? [view.posAtDOM(page.anchorNode, page.anchorOffset), view.posAtDOM(page.focusNode, page.focusOffset)] : null;
  return { selection: [anchor, head], drawn };
}

// The selection of the CodeMirror a selector finds, as JSON {selection,
// drawn}; {} without one.
function wiki_test_cm_selection(selector) {
  const view = wikiTestViewOf(selector);
  return JSON.stringify(view ? wikiTestSelectionIn(view) : {});
}

// A drag of the mouse in the text of the CodeMirror a selector finds, from
// past the end of the line `from` is at the end of to past the end of the
// line `to` is at the end of, in `steps` moves: a press, the moves and the
// release, each dispatched and its listeners run (CodeMirror's, and what
// our code does in answer) before the next. After each, the selection and
// what is drawn of it are kept, and given as JSON [{selection, drawn}];
// [] when a place is not in sight. The test's driver drags from one
// element to another, and CodeMirror draws its lines again as the press
// selects, taking off the mark by which the driver finds the element it
// drags to.
function wiki_test_cm_drag(selector, from, to, steps) {
  const view = wikiTestViewOf(selector);
  const start = view?.coordsAtPos(from);
  const end = view?.coordsAtPos(to);
  if (!start || !end) return "[]";
  const point = (box) => ({ x: box.right + 20, y: (box.top + box.bottom) / 2 });
  const a = point(start);
  const b = point(end);
  const target = document.elementFromPoint(a.x, a.y);
  if (!target || !view.contentDOM.contains(target)) return "[]";
  const event = (type, at, buttons) =>
    new MouseEvent(type, { bubbles: true, cancelable: true, composed: true, view: window, clientX: at.x, clientY: at.y, button: 0, buttons, detail: 1 });
  const samples = [];
  target.dispatchEvent(event("mousedown", a, 1));
  samples.push(wikiTestSelectionIn(view));
  for (let i = 1; i <= steps; i++) {
    const at = { x: a.x + ((b.x - a.x) * i) / steps, y: a.y + ((b.y - a.y) * i) / steps };
    (document.elementFromPoint(at.x, at.y) ?? document).dispatchEvent(event("mousemove", at, 1));
    samples.push(wikiTestSelectionIn(view));
  }
  (document.elementFromPoint(b.x, b.y) ?? document).dispatchEvent(event("mouseup", b, 0));
  samples.push(wikiTestSelectionIn(view));
  return JSON.stringify(samples);
}

// A double click on the middle of the first `word` in the text of the
// CodeMirror a selector finds: the mouse's events of two presses at one
// place, the second with a detail of 2, which is what CodeMirror reads to
// select a word. The test's driver has no double click. Whether the word
// was there to click.
function wiki_test_cm_double_click(selector, word) {
  const view = wikiTestViewOf(selector);
  const at = view?.state.doc.toString().indexOf(word) ?? -1;
  const box = at < 0 ? null : view.coordsAtPos(at + Math.floor(word.length / 2));
  if (!box) return false;
  const x = box.left + 1;
  const y = (box.top + box.bottom) / 2;
  const target = document.elementFromPoint(x, y);
  if (!target || !view.contentDOM.contains(target)) return false;
  const init = (detail, buttons) => ({ bubbles: true, cancelable: true, composed: true, view: window, clientX: x, clientY: y, button: 0, buttons, detail });
  for (const detail of [1, 2]) {
    target.dispatchEvent(new MouseEvent("mousedown", init(detail, 1)));
    target.dispatchEvent(new MouseEvent("mouseup", init(detail, 0)));
    target.dispatchEvent(new MouseEvent("click", init(detail, 0)));
  }
  target.dispatchEvent(new MouseEvent("dblclick", init(2, 0)));
  return true;
}

// A key pressed in the text of the row at an index, then at once a click
// of the mouse at position `at` of the row's text, in one call: the two
// come within CodeMirror's history's grouping delay (500 ms) however busy
// the machine is, which the driver's keyboard and pointer, one round trip
// each, cannot promise. The key is a keydown of `key` on the row's text,
// which has the focus; the click is a press and a release at the left of
// the character at `at`. Where the row's cursor is after the key and
// after the click, as JSON [head, head] (UTF-16 units: the tests use
// ASCII); [] without the row or when `at` is not in sight.
function wiki_test_slide_row_key_then_click(index, key, at) {
  const view = wikiTestSlideRow(index)?.view;
  const box = view?.coordsAtPos(at);
  if (!box) return "[]";
  const x = box.left + 1;
  const y = (box.top + box.bottom) / 2;
  const target = document.elementFromPoint(x, y);
  if (!target || !view.contentDOM.contains(target)) return "[]";
  view.contentDOM.dispatchEvent(new KeyboardEvent("keydown", { key, code: key, bubbles: true, cancelable: true, composed: true }));
  const afterKey = view.state.selection.main.head;
  const init = (buttons) => ({ bubbles: true, cancelable: true, composed: true, view: window, clientX: x, clientY: y, button: 0, buttons, detail: 1 });
  target.dispatchEvent(new MouseEvent("mousedown", init(1)));
  target.dispatchEvent(new MouseEvent("mouseup", init(0)));
  target.dispatchEvent(new MouseEvent("click", init(0)));
  return JSON.stringify([afterKey, view.state.selection.main.head]);
}

// What the slide mode must always hold, checked in the page once it is
// quiet: "" when it holds, else what does not. The rows' ranges tile the
// master's text with a line break between each two; every open row's
// editor shows its range of the master's text; and an editor with the
// focus has the master's selection, moved by its row's start, or the part of
// it in the row for a match of the search wider than the row. Offsets are
// UTF-16 units: the walk that asks types ASCII only.
function wiki_test_slide_invariants() {
  const host = document.querySelector(".editor-cm:not(.slide-row-body)");
  const editor = host?.wikiEditor;
  if (!editor?.rowRanges) return "no editor";
  const text = editor.view.state.doc.toString();
  const ranges = editor.rowRanges();
  const found = [];
  if (ranges.length === 0) found.push("no rows");
  else {
    if (ranges[0].from !== 0) found.push(`the first row starts at ${ranges[0].from}`);
    const last = ranges[ranges.length - 1];
    if (last.to !== text.length) found.push(`the last row ends at ${last.to} of ${text.length}`);
    for (let i = 1; i < ranges.length; i++) {
      const gap = text.slice(ranges[i - 1].to, ranges[i].from);
      if (gap !== "\n" && gap !== "\r\n") found.push(`between rows ${i - 1} and ${i}: ${JSON.stringify(gap)}`);
    }
  }
  const master = editor.view.state.selection.main;
  for (const [key, row] of host.wikiRows ?? []) {
    const range = ranges.find((r) => r.key === key);
    if (!range) {
      found.push(`row ${key} is open but not in the layout`);
      continue;
    }
    if (row.state.doc.toString() !== text.slice(range.from, range.to)) found.push(`row ${key} shows ${JSON.stringify(row.state.doc.toString())}, not ${JSON.stringify(text.slice(range.from, range.to))}`);
    if (row.hasFocus) {
      const { anchor, head } = row.state.selection.main;
      // The one exception: a match of the search wider than the row, which
      // the row shows the part of in it, the master keeping it whole.
      const wider =
        (master.from < range.from || master.to > range.to) &&
        anchor === Math.max(master.from, range.from) - range.from &&
        head === Math.min(master.to, range.to) - range.from;
      if (!wider && (master.anchor !== anchor + range.from || master.head !== head + range.from)) {
        found.push(`row ${key} has the focus at ${anchor}-${head} (its start ${range.from}), the editor's selection is ${master.anchor}-${master.head}`);
      }
    }
  }
  return found.join("; ");
}

// How many rows the list shows.
function wiki_test_row_count() {
  return document.querySelectorAll(".editor-slides > li").length;
}

// The open rows' indices in the list, as JSON.
function wiki_test_open_rows() {
  return JSON.stringify([...document.querySelectorAll(".editor-slides > li")].flatMap((item, i) => (item.querySelector(".slide-row.open") ? [i] : [])));
}

// The master's layout as the component reads it (web/src/editor.js's
// rows): {text, anchor, head, focused, rows: [[key, from]]}, characters.
function wiki_test_master_layout() {
  return document.querySelector(".editor-cm:not(.slide-row-body)")?.wikiEditor?.rows?.() ?? "{}";
}

// Drag the text from `a` to `b` of the row at index `from` and drop it in
// the row at index `to` at `at`, with the platform's copy key held or not:
// the events a mouse makes (dragstart on the selection, dragover and drop
// where it is let go, dragend where it started). Where in the row the drop
// lands, as the row's editor reads the drop's place; -1 without the rows.
// Offsets are UTF-16 units: the tests drag ASCII.
function wiki_test_slide_drag(from, a, b, to, at, copy) {
  const source = wikiTestSlideRow(from);
  const target = wikiTestSlideRow(to);
  if (!source || !target) return -1;
  source.select(a, b);
  const dataTransfer = new DataTransfer();
  source.view.contentDOM.dispatchEvent(new DragEvent("dragstart", { bubbles: true, cancelable: true, dataTransfer }));
  const box = target.view.coordsAtPos(at);
  if (!box) return -1;
  const mac = /Mac/.test(navigator.platform);
  const place = { clientX: box.left + 1, clientY: (box.top + box.bottom) / 2 };
  const init = { bubbles: true, cancelable: true, dataTransfer, ...place, ctrlKey: copy && !mac, altKey: copy && mac };
  const landed = target.view.posAtCoords({ x: place.clientX, y: place.clientY }, false);
  target.view.contentDOM.dispatchEvent(new DragEvent("dragover", init));
  target.view.contentDOM.dispatchEvent(new DragEvent("drop", init));
  source.view.contentDOM.dispatchEvent(new DragEvent("dragend", { bubbles: true, dataTransfer }));
  return landed;
}

// Where the focus is in the rows' list: "text N" in the text of the row at
// index N, "header N" on its header's button, "elsewhere" outside the list,
// and "nowhere" when nothing has it.
function wiki_test_slide_focus() {
  const active = document.activeElement;
  if (active === null || active === document.body) return "nowhere";
  const items = [...document.querySelectorAll(".editor-slides > li")];
  const index = items.findIndex((item) => item.contains(active));
  if (index < 0) return "elsewhere";
  return `${active.closest(".slide-row-body") ? "text" : "header"} ${index}`;
}

// The master's problems told again, as the check does after a pause in the
// typing: a transaction of the hidden master's own, while a row completes.
function wiki_test_master_problems() {
  document.querySelector(".editor-cm:not(.slide-row-body)")?.wikiEditor?.problems?.([]);
}

// Give the open editor's master a layout cut for another text than the one
// it holds, as a cut of an older text that arrives late: whether the master
// took it, and whether its layout has the key the cut gave.
function wiki_test_stale_rows(text) {
  const host = document.querySelector(".editor-cm:not(.slide-row-body)");
  const taken = host?.wikiEditor?.setRows?.(text, "[[999, 0, 1]]") ?? false;
  const keys = JSON.parse(host?.wikiEditor?.rows?.() || "{\"rows\": []}").rows.map((row) => row[0]);
  return JSON.stringify([taken, keys.includes(999)]);
}

// The page's islands without the editor ("absent"), with an editor whose
// module fails to load ("fail"), with an editor that waits until released
// ("hold"), or as they were ("as-is"): what a page without its editor's
// script, one whose editor's module cannot be fetched, or one still
// loading it, gives the editor.
function wiki_test_editor_script(how) {
  const islands = globalThis.wikiTestIslands ?? globalThis.wikiIslands;
  globalThis.wikiTestIslands = islands;
  if (how === "as-is") {
    globalThis.wikiIslands = islands;
    for (const held of globalThis.wikiTestHeld ?? []) islands.attachEditor(...held);
    globalThis.wikiTestHeld = [];
  } else if (how === "absent") {
    globalThis.wikiIslands = { ...islands, attachEditor: undefined };
  } else if (how === "fail") {
    const failing = () => Promise.reject(new Error("The test keeps the editor's module from loading."));
    globalThis.wikiIslands = { ...islands, attachEditor: (textarea, host, original) => islands.attachEditor(textarea, host, original, failing) };
  } else {
    // Held, the attach gives no promise: the program does not wait for an
    // editor the test holds, and a test reads the page meanwhile.
    globalThis.wikiTestHeld = [];
    globalThis.wikiIslands = {
      ...islands,
      attachEditor: (...args) => {
        globalThis.wikiTestHeld.push(args);
      },
    };
  }
}

// The editor held by wiki_test_editor_script("hold") put in place, with
// the rows of the slide mode held from then on: a row the component asks
// for is not made until wiki_test_rows_release. The promise settles once
// the master has told its host that it is in place ("wiki-ready"), or
// that its module failed ("wiki-editor-failed"). This is the moment
// between the master taking the textarea's place and a row taking the
// focus, held open for a test.
//
// A row held gives the component a promise, as the islands' attachRow
// does, which settles once the row is in place after its release: the
// component waits for it (Wiki.App.Editor.Browser's whileAttaching), so
// the program counts the held row as work it waits for. A settle (idle)
// returns while the row is held; a waitQuiet, once it is in place.
function wiki_test_editor_arrives_rows_held() {
  const islands = globalThis.wikiTestIslands ?? globalThis.wikiIslands;
  const held = globalThis.wikiTestHeld ?? [];
  globalThis.wikiTestHeld = [];
  globalThis.wikiTestHeldRows = [];
  globalThis.wikiIslands = {
    ...islands,
    attachRow: (...args) =>
      new Promise((resolve) => {
        globalThis.wikiTestHeldRows.push({ args, resolve });
      }),
  };
  const told = held.map(
    ([, host]) =>
      new Promise((resolve) => {
        host.addEventListener("wiki-ready", resolve, { once: true });
        host.addEventListener("wiki-editor-failed", resolve, { once: true });
      }),
  );
  for (const args of held) islands.attachEditor(...args);
  return Promise.all(told).then(() => undefined);
}

// How many rows the component has asked for since they were held.
function wiki_test_rows_held() {
  return (globalThis.wikiTestHeldRows ?? []).length;
}

// The rows held made, each held promise settling with the row's own, and
// those asked for from now on made at once.
function wiki_test_rows_release() {
  const islands = globalThis.wikiTestIslands ?? globalThis.wikiIslands;
  globalThis.wikiIslands = islands;
  for (const { args, resolve } of globalThis.wikiTestHeldRows ?? []) resolve(islands.attachRow(...args));
  globalThis.wikiTestHeldRows = [];
}

// Start, or read, the log of the preview's measures of its cards
// (wiki-app/jsbits/slide-fit.js), as JSON.
function wiki_test_fit_log_start() {
  globalThis.wikiFitLog = [];
  globalThis.wikiFitTimes = [];
}

function wiki_test_fit_log() {
  return JSON.stringify({ log: globalThis.wikiFitLog ?? [], times: globalThis.wikiFitTimes ?? [] });
}

// In the slides view: size the view so that the slide shown is `width`
// CSS pixels wide (the window a projector of that width gives it), and
// say whether its body's content is cut there: whether the lowest bottom
// of the body's children is below the body's visible box, or the content
// is wider than it. And whether the slide's islands are drawn: every
// diagram has its picture and every formula its typesetting.
function wiki_test_slide_cut(width) {
  const view = document.querySelector(".slides-view");
  if (!view) return JSON.stringify({ ready: false });
  Object.assign(view.style, { right: "auto", bottom: "auto", width: `${width}px`, height: `${width * 2}px` });
  const slide = () => view.querySelector(".slide-frame.current .slide");
  const first = slide()?.getBoundingClientRect().width ?? width;
  view.style.width = `${width + (width - first)}px`;
  const body = view.querySelector(".slide-frame.current .slide-body");
  if (!body) return JSON.stringify({ ready: false });
  const frame = body.closest(".slide-frame");
  const ready =
    [...frame.querySelectorAll(".wiki-mermaid")].every((d) => d.querySelector("svg")) &&
    [...frame.querySelectorAll(".wiki-math")].every((m) => m.querySelector(".katex, .katex-error")) &&
    [...frame.querySelectorAll("iframe")].every((f) => f.style.height !== "");
  const rect = body.getBoundingClientRect();
  const bottom = rect.bottom - parseFloat(getComputedStyle(body).borderBottomWidth);
  let lowest = -Infinity;
  for (const child of body.children) if (!child.classList.contains("slide-end")) lowest = Math.max(lowest, child.getBoundingClientRect().bottom);
  // What the slide shows outside its own box: a title or a footer pushed
  // below it, a word running out beside it.
  const shown = slide();
  const box = shown.getBoundingClientRect();
  const outside = [...shown.children].some((part) => {
    const own = part.getBoundingClientRect();
    return (own.width > 0 || own.height > 0) && (own.bottom > box.bottom + 0.5 || own.right > box.right + 0.5 || own.left < box.left - 0.5 || part.scrollWidth > part.clientWidth + 1);
  });
  const cut = lowest > bottom + 0.5 || body.scrollWidth > body.clientWidth + 1 || outside;
  return JSON.stringify({ ready, cut, width: slide().getBoundingClientRect().width, slide: Number(frame.dataset.slide) });
}

// Hold the preview's measures of its cards back, as a slow machine would,
// or let them through (wiki-app/jsbits/slide-fit.js).
function wiki_test_fit_hold(hold) {
  if (hold) globalThis.wikiFitHold = true;
  else globalThis.wikiFitRelease?.();
}

// Let the measures held back through, and settle once they have been
// taken. The release asks each watch for a measure in the next animation
// frame; the promise settles in a frame callback asked for after theirs,
// which the browser runs after them, so the measures have been told to the
// program by then (the program's own handling of them is waitQuiet's).
function wiki_test_fit_release() {
  globalThis.wikiFitRelease?.();
  return new Promise((resolve) => requestAnimationFrame(() => resolve()));
}

// The style rules that can make a slide's layout depend on the window: a
// length in the viewport's units (vh, vw, dvh, svh, lvh, vmin, vmax), or a
// media query on the window's width or height, in a rule that matches an
// element of a slide in the editor's preview. As JSON, each "selector
// { property: value }" with its media condition.
function wiki_test_viewport_rules() {
  const inSlides = [...document.querySelectorAll(".editor-preview .slide, .editor-preview .slide *")];
  const viewport = /\d(?:d|s|l)?v(?:h|w|min|max)\b/;
  const found = [];
  const visit = (rules, media) => {
    for (const rule of rules) {
      if (rule instanceof CSSMediaRule) {
        const condition = rule.conditionText ?? rule.media.mediaText;
        visit(rule.cssRules, /width|height|aspect-ratio|orientation/.test(condition) ? condition : media);
        continue;
      }
      if (rule.cssRules && !(rule instanceof CSSStyleRule)) {
        visit(rule.cssRules, media);
        continue;
      }
      if (!(rule instanceof CSSStyleRule)) continue;
      const lengths = [...rule.style].filter((name) => viewport.test(rule.style.getPropertyValue(name)));
      if (lengths.length === 0 && media === null) continue;
      let matched = [];
      try {
        matched = inSlides.filter((el) => el.matches(rule.selectorText));
      } catch {
        matched = [];
      }
      if (matched.length === 0) continue;
      // A viewport length that another rule overrides in the slide is not
      // in effect there: it counts only where the element's value is the
      // one it gives.
      const inEffect = (name) =>
        matched.some((el) => {
          const probe = document.createElement(el.tagName);
          el.parentElement.append(probe);
          probe.style.setProperty(name, rule.style.getPropertyValue(name));
          const given = getComputedStyle(probe).getPropertyValue(name);
          probe.remove();
          return getComputedStyle(el).getPropertyValue(name) === given;
        });
      const props = media === null ? lengths.filter(inEffect) : [...rule.style];
      if (props.length === 0) continue;
      found.push(`${media ?? ""} ${rule.selectorText} { ${props.map((name) => `${name}: ${rule.style.getPropertyValue(name)}`).join("; ")} }`);
    }
  };
  for (const sheet of document.styleSheets) {
    try {
      visit(sheet.cssRules, null);
    } catch {
      // A sheet of another origin: not the wiki's.
    }
  }
  return JSON.stringify(found);
}

// What a page's ids say of its viewers (Wiki.App.View.DeckViewer), as
// JSON: the ids written more than once in the page; the links in a viewer
// to a place whose target is not in that viewer; and the links of the
// contents panel whose target is not in the page's own text.
function wiki_test_ids_report() {
  const app = document.querySelector("#app") ?? document.body;
  const seen = new Map();
  for (const el of app.querySelectorAll("[id]")) seen.set(el.id, (seen.get(el.id) ?? 0) + 1);
  const duplicates = [...seen].filter(([, n]) => n > 1).map(([id]) => id);
  const target = (a) => document.getElementById(decodeURIComponent(a.getAttribute("href").slice(1)));
  const outside = [...app.querySelectorAll(".deck-embed a[href^='#']")]
    .filter((a) => a.getAttribute("href").length > 1)
    .filter((a) => !a.closest(".deck-embed").contains(target(a)))
    .map((a) => a.getAttribute("href"));
  const contents = [...app.querySelectorAll(".page-contents a[href^='#']")]
    .filter((a) => !target(a)?.closest("article.page-body") || target(a)?.closest(".deck-embed"))
    .map((a) => a.getAttribute("href"));
  return JSON.stringify({ duplicates, outside, contents });
}

// How many measurings of slide cards run (wiki-app/jsbits/slide-fit.js),
// and how many watches of an embedded presentation's link coming near the
// window (wiki-app/jsbits/deck-viewer.js): 0 before either has run.
function wiki_test_fit_watches() {
  return globalThis.wikiFitWatching?.() ?? 0;
}

function wiki_test_deck_watches() {
  return globalThis.wikiDeckWatching?.() ?? 0;
}

// How a card of the editor's preview is laid out, by the slide's number:
// the font sizes of its title, its body, its footer and the first inline
// code in its body, and the slide's own box, in CSS pixels of the card's
// 1024-pixel layout, which the card's scale to the pane does not change.
// "null" when there is no such card.
function wiki_test_card_sizes(n) {
  const slide = document.querySelector(`.editor-preview .slide-frame[data-slide="${n}"] .slide`);
  if (!slide) return "null";
  const font = (selector) => parseFloat(getComputedStyle(slide.querySelector(selector)).fontSize);
  return JSON.stringify({
    title: font(".slide-title"),
    body: font(".slide-body"),
    footer: font(".slide-footer"),
    code: font(".slide-body code"),
    width: slide.offsetWidth,
    height: slide.offsetHeight,
  });
}

// The listing that scrolls (a fence with rows=N) on a card of the editor's
// preview, by the slide's number: its font size, and how many of its own
// lines its box shows (its height inside the padding over its line
// height). "null" when the card has none.
function wiki_test_card_listing(n) {
  const listing = document.querySelector(`.editor-preview .slide-frame[data-slide="${n}"] .slide pre.code-scroll`);
  if (!listing) return "null";
  const style = getComputedStyle(listing);
  const room = listing.clientHeight - parseFloat(style.paddingTop) - parseFloat(style.paddingBottom);
  return JSON.stringify({ font: parseFloat(style.fontSize), lines: room / parseFloat(style.lineHeight) });
}

// The font size of each paragraph in the body of a card of the editor's
// preview, by the slide's number, in order, in CSS pixels of the card's
// 1024-pixel layout. "null" when there is no such card.
function wiki_test_card_paragraphs(n) {
  const body = document.querySelector(`.editor-preview .slide-frame[data-slide="${n}"] .slide-body`);
  if (!body) return "null";
  return JSON.stringify([...body.querySelectorAll("p")].map((p) => parseFloat(getComputedStyle(p).fontSize)));
}
