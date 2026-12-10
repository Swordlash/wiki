// The other end of the channel between the wiki's windows, for the tests of
// the preview that follows its editor (Test.Browser.Workspace): a window
// played here, which hears the editor of a page, and speaks as one.
let wikiTestLive = null;

// Listen on the channel: what the editor says, and the key a preview window
// asks hello with.
function wiki_test_live_start() {
  wikiTestLive?.channel.close();
  const channel = new BroadcastChannel("wiki-live-preview");
  wikiTestLive = { channel, heard: [], hello: "" };
  channel.onmessage = (event) => {
    if (typeof event.data?.hello === "string") wikiTestLive.hello = event.data.hello;
    else wikiTestLive.heard.push(event.data);
  };
}

function wiki_test_live_stop() {
  wikiTestLive?.channel.close();
  wikiTestLive = null;
}

// The key a preview window asked hello with ("" until one has).
function wiki_test_live_hello() {
  return wikiTestLive?.hello ?? "";
}

// The last message an editor sent, as JSON ("null" for none).
function wiki_test_live_heard() {
  return JSON.stringify(wikiTestLive?.heard.at(-1) ?? null);
}

// Every message an editor sent, in order, as a JSON array.
function wiki_test_live_heard_all() {
  return JSON.stringify(wikiTestLive?.heard ?? []);
}

// Speak as the editor of the page a preview window asked about: the text,
// the title ("" for none) and the line, or that the editor has gone.
function wiki_test_live_send(text, title, line) {
  wikiTestLive?.channel.postMessage({ key: wikiTestLive.hello, text, title, line });
}

// The same, with how the editor's preview shows a presentation, as JSON:
// "\"deck\"" or "\"slide\"", and the caret on the line followed.
function wiki_test_live_send_slides(text, title, line, slides) {
  wikiTestLive?.channel.postMessage({ key: wikiTestLive.hello, text, title, line, caret: line, slides: JSON.parse(slides) });
}

// The caret moved to a line, the text the same, as the editor tells it.
function wiki_test_live_caret(line) {
  wikiTestLive?.channel.postMessage({ key: wikiTestLive.hello, line, caret: line });
}

// The editor's text took the focus, as the editor tells it.
function wiki_test_live_focus() {
  wikiTestLive?.channel.postMessage({ key: wikiTestLive.hello, focus: true });
}

// Whether the element with the focus matches a selector.
function wiki_test_live_focused(selector) {
  return document.activeElement?.matches(selector) ?? false;
}

// The editor's host says its text is of another page (data-live-page), as
// Halogen sets it on the host it keeps when the editor reloads for another
// page at the same path, before the editor is replaced.
function wiki_test_live_repage(id) {
  document.querySelector(".editor-cm").dataset.livePage = id;
}

function wiki_test_live_close() {
  wikiTestLive?.channel.postMessage({ key: wikiTestLive.hello, closed: true });
}

// The browser's Back, as its button does.
function wiki_test_history_back() {
  history.back();
}

// Go this many entries through the session history, as the Back menu
// does for more than one.
function wiki_test_history_go(delta) {
  history.go(delta);
}

// The browser's Back, as its button does, answered once the browser has
// dispatched the popstate it causes: the router, which listens to it from
// before, has heard the address by then.
function wiki_test_history_back_heard() {
  return new Promise((resolve) => {
    window.addEventListener("popstate", () => resolve(), { once: true });
    history.back();
  });
}

// The browser's Forward, as its button does, answered as Back's is.
function wiki_test_history_forward_heard() {
  return new Promise((resolve) => {
    window.addEventListener("popstate", () => resolve(), { once: true });
    history.forward();
  });
}

// An address typed into the address bar (its fragment, which the test
// router keeps the route in), answered once the router has heard it, as
// above.
function wiki_test_go_to_fragment_heard(fragment) {
  return new Promise((resolve) => {
    window.addEventListener("popstate", () => resolve(), { once: true });
    window.location.hash = fragment;
  });
}

// Put the open editor's cursor at a character.
function wiki_test_live_cursor(at) {
  const editor = document.querySelector(".editor-cm .cm-content")?.wikiEditor;
  editor?.replace(at, at, "", at, at);
}

// How far an element (the first a selector finds), or the page, is scrolled.
function wiki_test_live_scrolled(selector) {
  const element = selector === "" ? document.scrollingElement : document.querySelector(selector);
  return element ? element.scrollTop : -1;
}


// What scrolls the window's preview: the nearest element around its cards
// that scrolls, as jsbits/slide-fit.js's follow of the cursor's slide finds
// it, or the page.
function wikiTestLiveScroller() {
  let scroller = document.querySelector(".live-preview .slides-preview")?.parentElement ?? null;
  while (scroller && !/(auto|scroll)/.test(getComputedStyle(scroller).overflowY)) scroller = scroller.parentElement;
  return scroller ?? document.scrollingElement;
}

// The window's preview scrolled to its end, as a reader scrolls it down to
// a slide's notes: how far it scrolled.
function wiki_test_live_to_end() {
  const scroller = wikiTestLiveScroller();
  scroller.scrollTop = scroller.scrollHeight;
  return scroller.scrollTop;
}

// How far below the top of what scrolls the window's preview the card of
// the slide numbered `slide` (from 1) is; NaN without that card.
function wiki_test_live_card_top(slide) {
  const card = document.querySelector(`.live-preview .slide-frame[data-slide="${slide}"]`);
  const scroller = wikiTestLiveScroller();
  const top = scroller === document.scrollingElement ? 0 : scroller.getBoundingClientRect().top;
  return card ? card.getBoundingClientRect().top - top : NaN;
}
