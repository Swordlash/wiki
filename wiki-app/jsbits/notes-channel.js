// The channel between a presentation and its speaker's notes in a window of
// their own (WP5.150 of docs/PLAN.md, Wiki.App.NotesChannel). Each side
// joins a BroadcastChannel named by the page, and posts and hears JSON
// text: Wiki.App.View.SpeakerNotes.Machine reads and writes it. A message
// that is not a string is not the wiki's, and is not passed on.
const wikiNotesChannels = new Map();
let wikiNotesNext = 0;

// Join the channel of this name: each message is given to the callback.
// A side with a farewell (the presentation) posts it when its page goes
// (pagehide: the tab closed, reloaded or left), the last word it can say,
// and posts again what it said last when the browser brings the page back
// from its cache (pageshow, persisted). The number to post and leave with;
// 0 where the browser has no BroadcastChannel.
function wiki_notes_join(name, farewell, callback) {
  if (typeof BroadcastChannel !== "function") return 0;
  const channel = new BroadcastChannel(name);
  const joined = { channel, last: null, hidden: null, shown: null };
  channel.onmessage = (event) => {
    if (typeof event.data === "string") callback(event.data);
  };
  if (farewell !== "") {
    joined.hidden = () => channel.postMessage(farewell);
    joined.shown = (event) => {
      if (event.persisted && joined.last !== null) channel.postMessage(joined.last);
    };
    window.addEventListener("pagehide", joined.hidden);
    window.addEventListener("pageshow", joined.shown);
  }
  const handle = ++wikiNotesNext;
  wikiNotesChannels.set(handle, joined);
  return handle;
}

function wiki_notes_post(handle, text) {
  const joined = wikiNotesChannels.get(handle);
  if (joined === undefined) return;
  joined.channel.postMessage(text);
  joined.last = text;
}

function wiki_notes_leave(handle) {
  const joined = wikiNotesChannels.get(handle);
  if (joined === undefined) return;
  if (joined.hidden !== null) window.removeEventListener("pagehide", joined.hidden);
  if (joined.shown !== null) window.removeEventListener("pageshow", joined.shown);
  joined.channel.close();
  wikiNotesChannels.delete(handle);
}

// The notes windows this tab opened, by the notes' key: the handle
// window.open returned, which this tab keeps for as long as it lives.
const wikiNotesWindows = new Map();

// Open the notes window of a deck, a small window of its own, or bring it
// forward if this tab opened one that is still open. One rule, on the
// handle kept: some browsers (WebKit) do not find a window by its name once
// it has let go of its opener, so the window is not found, nor named, by
// its name. The window kept is sent to the notes' address when it shows
// another page of this origin; a jump to a footnote (#fn-1) changes only
// the fragment, which is still the notes, and loading them again would
// lose the place the speaker scrolled to. A window whose address cannot be
// read is on another origin, and this tab may not send it anywhere: the
// window let go of its opener (wiki_notes_detach). That window is
// forgotten, and so is one the browser refuses anything else of; a new
// one is opened. Run from the click on the button, so that the browser
// allows it. Whether a window is there now (a browser that blocks pop-ups
// answers null).
function wiki_notes_open(address, key) {
  const target = new URL(address, document.baseURI);
  const kept = wikiNotesWindows.get(key);
  if (kept !== undefined) {
    try {
      if (!kept.closed) {
        const shown = kept.location.pathname + kept.location.search;
        if (shown !== target.pathname + target.search) kept.location.replace(target.href);
        kept.focus();
        return true;
      }
    } catch {
      // Another origin, or refused: forgotten below.
    }
    wikiNotesWindows.delete(key);
  }
  const opened = window.open(target.href, "_blank", "popup,width=480,height=640");
  if (opened === null) return false;
  wikiNotesWindows.set(key, opened);
  opened.focus();
  return true;
}

// Forget the window that opened this one (the notes window's own start).
// A page reached from the notes, another site's included, then finds no
// window.opener to send the presentation's tab elsewhere with. The
// presentation keeps this window's handle, and the two speak on the
// channel.
function wiki_notes_detach() {
  try {
    window.opener = null;
  } catch {
    // Nothing to forget.
  }
}

// Open a link of the notes in a new tab, which gets no window.opener
// (noopener). The notes window stays on the notes, where the speaker reads
// them while the slides move.
function wiki_notes_away(address) {
  window.open(new URL(address, document.baseURI).href, "_blank", "noopener");
}
