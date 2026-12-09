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

// Open the notes window, a small window of its own, by its name, or bring
// it forward if it is open: window.open with an empty address finds the
// window of that name without loading it again, or opens a blank one.
// Unless the window shows the notes' address already, it is sent there:
// a blank window just opened, and one the speaker sent to another page
// (the links in the notes open in a tab of their own, wiki_notes_away).
// A window that went to another origin cannot be read, and is sent back
// too. Run from the click on the button,
// so that the browser allows it. Whether a window is there now (a browser
// that blocks pop-ups answers null).
function wiki_notes_open(address, name) {
  const opened = window.open("", name, "popup,width=480,height=640");
  if (opened === null) return false;
  const target = new URL(address, document.baseURI).href;
  let there = false;
  try {
    there = opened.location.href === target;
  } catch {
    there = false;
  }
  if (!there) opened.location.replace(target);
  opened.focus();
  return true;
}

// Forget the window that opened this one (the notes window's own start).
// A page reached from the notes, another site's included, then finds no
// window.opener to send the presentation's tab elsewhere with. The
// presentation still finds this window by its name, and the two speak on
// the channel.
function wiki_notes_detach() {
  try {
    window.opener = null;
  } catch {
    // Nothing to forget.
  }
}

// Open a link of the notes in a new tab, which gets no window.opener
// (noopener). The notes window stays on the notes: a window sent to another
// site loses its name in some browsers, and the presentation would then
// not find it by its name, but open a second one.
function wiki_notes_away(address) {
  window.open(new URL(address, document.baseURI).href, "_blank", "noopener");
}
