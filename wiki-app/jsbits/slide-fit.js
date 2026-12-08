// Whether each slide's content fits on it, measured in the editor's preview
// of a presentation (Wiki.App.View.Preview, WP5.97 of docs/PLAN.md). Each
// slide there is laid out on a card 1024 CSS pixels wide at the deck's
// aspect and shown scaled to the pane by a transform, which does not change
// the layout: what is measured is the 1024-pixel layout.
//
// For each card, in order: how far what the slide shows goes below and
// beside where it may (wikiFitOf), in lines of the body's text; or null
// for a card not measured yet. The measure is taken again, a frame later, whenever the cards
// change (a render, an island drawn: a MutationObserver), a child of a body
// changes size (an image or a diagram loaded: a ResizeObserver), an image
// loads or fails, or a font arrives or fails, and the pane's width sets the cards' scale
// (--slide-scale).
const wikiFitWatches = new Map();
const wikiFitSchedules = new Set();
const wikiFitAgain = new Map();
let wikiFitNext = 0;

// For the browser tests: measure again everything watched, once measures
// held back (wikiFitHold) are let through.
globalThis.wikiFitRelease = () => {
  globalThis.wikiFitHold = false;
  for (const schedule of wikiFitSchedules) schedule();
};

// For the browser tests: how many measurings run, started and not stopped
// (wiki_fit_watch, wiki_fit_stop). A view that closes stops its own, so
// the count goes back to where it was.
globalThis.wikiFitWatching = () => wikiFitWatches.size;

// How far what a slide shows goes beyond where it may: its body's content
// below and beside the body's room (down to the bottom of the body's
// padding, where the body cuts it), and the title, the body and the footer
// below and beside the slide's own box (a title that wraps to more lines
// than the slide has, an unbroken word in a heading). In lines of the
// body's text, at the layout's own size; null for a slide not laid out, or
// whose images have not loaded yet (their height is not known). Speaker
// notes, under the card, are not on the slide and do not count.
function wikiFitOf(slide) {
  const body = slide.querySelector(".slide-body");
  if (!body || body.offsetHeight === 0 || slide.offsetHeight === 0) return null;
  if ([...slide.querySelectorAll("img")].some((img) => !img.complete)) return null;
  const rect = body.getBoundingClientRect();
  const k = rect.height / body.offsetHeight;
  const style = getComputedStyle(body);
  const line = (parseFloat(style.lineHeight) || parseFloat(style.fontSize) * 1.4) * k;
  // The body's content against the edge it is cut at. The body hides what
  // runs out of its padding box (overflow: hidden), so content in its
  // bottom padding is shown, not cut: the room goes down to the padding's
  // bottom, the edge the slides view cuts at. A child's bottom margin,
  // which shows nothing, is left out.
  const bottom = rect.bottom - parseFloat(style.borderBottomWidth) * k;
  let lowest = -Infinity;
  for (const child of body.children) {
    if (child.classList.contains("slide-end")) continue;
    lowest = Math.max(lowest, child.getBoundingClientRect().bottom);
  }
  let below = lowest === -Infinity ? -1000 : (lowest - bottom) / line;
  let wider = Math.max(0, body.scrollWidth - body.clientWidth) / (line / k);
  // The slide's parts against the slide's own box: a part that reaches
  // beyond it by more than rounding is cut by that much. A part that only
  // touches its edge (the footer, at the foot) is not.
  const box = slide.getBoundingClientRect();
  const beyond = (px) => (px > 0.5 * k ? px / line : -1000);
  for (const part of slide.children) {
    const own = part.getBoundingClientRect();
    if (own.height === 0 && own.width === 0) continue;
    below = Math.max(below, beyond(own.bottom - box.bottom));
    const sideways = part.scrollWidth - part.clientWidth > 1 ? (part.scrollWidth - part.clientWidth) / (line / k) : -1000;
    wider = Math.max(wider, beyond(own.right - box.right), beyond(box.left - own.left), sideways);
  }
  return [below, wider];
}

// The elements of cards whose scale is written to their width (the
// editor's pane, wiki_fit_watch): the follow of the cursor's slide writes it
// before it scrolls, so that the card is where the measure would put it.
const wikiFitScaled = new WeakSet();

// The cards' scale written for the width of their element now: the cards
// are 1024 pixels wide, shown at most that wide.
function wikiFitScale(root) {
  const width = root.clientWidth;
  const scale = width > 0 ? String(Math.min(1, width / 1024)) : "1";
  if (root.style.getPropertyValue("--slide-scale") !== scale) root.style.setProperty("--slide-scale", scale);
}

function wikiFitMeasure(root) {
  wikiFitScale(root);
  const found = [];
  for (const slide of root.querySelectorAll(".slide-frame .slide")) {
    const fit = wikiFitOf(slide);
    found.push(fit);
    // For the browser tests: each measure, and whether the slide's
    // diagrams were drawn then.
    if (Array.isArray(globalThis.wikiFitLog)) {
      const diagrams = slide.querySelectorAll(".wiki-mermaid");
      globalThis.wikiFitLog.push({ slide: found.length, below: fit ? fit[0] : null, diagrams: diagrams.length, drawn: slide.querySelectorAll(".wiki-mermaid svg").length });
    }
  }
  return found;
}

function wiki_fit_watch(root, callback) {
  const id = ++wikiFitNext;
  let frame = 0;
  const measure = () => {
    frame = 0;
    if (!root.isConnected) return;
    // For the browser tests: measures held back, as on a slow machine, until
    // released (wikiFitRelease).
    if (globalThis.wikiFitHold === true) return;
    const start = performance.now();
    const found = wikiFitMeasure(root);
    // For the browser tests: how long each measure of the cards took.
    if (Array.isArray(globalThis.wikiFitTimes)) globalThis.wikiFitTimes.push(performance.now() - start);
    callback(JSON.stringify(found));
  };
  const schedule = () => {
    if (frame === 0) frame = requestAnimationFrame(measure);
  };
  // Of the cards' element, only a change of its width is measured again:
  // the width sets the cards' scale. Its height follows the card shown
  // and that card's notes, which change nothing a slide's fit depends on:
  // a step to a slide with longer notes measured every card again. A
  // child of a slide's body is measured again for any change of its size.
  let rootWidth = null;
  const sizes = new ResizeObserver((entries) => {
    const width = root.clientWidth;
    if (entries.some((entry) => entry.target !== root) || width !== rootWidth) {
      rootWidth = width;
      schedule();
    }
  });
  const observe = () => {
    sizes.disconnect();
    sizes.observe(root);
    for (const child of root.querySelectorAll(".slide-body > *")) sizes.observe(child);
  };
  // The buttons under a slide shown alone, and the slide's number between
  // them (.slides-preview-controls), are no slide's: a change there alone,
  // at each step through the deck, measures nothing again.
  const inControls = (record) => {
    const at = record.target instanceof Element ? record.target : record.target.parentElement;
    return at?.closest(".slides-preview-controls") != null;
  };
  const changes = new MutationObserver((records) => {
    if (records.every(inControls)) return;
    observe();
    schedule();
  });
  changes.observe(root, { subtree: true, childList: true, characterData: true });
  // Every outcome of what a measure waits on measures again: an image
  // loaded or failed (a failed one is complete, and has the size of its
  // box), a font arrived or failed.
  root.addEventListener("load", schedule, true);
  root.addEventListener("error", schedule, true);
  document.fonts?.addEventListener("loadingdone", schedule);
  document.fonts?.addEventListener("loadingerror", schedule);
  observe();
  schedule();
  wikiFitScaled.add(root);
  wikiFitSchedules.add(schedule);
  wikiFitAgain.set(id, schedule);
  wikiFitWatches.set(id, () => {
    wikiFitSchedules.delete(schedule);
    wikiFitAgain.delete(id);
    wikiFitScaled.delete(root);
    cancelAnimationFrame(frame);
    sizes.disconnect();
    changes.disconnect();
    root.removeEventListener("load", schedule, true);
    root.removeEventListener("error", schedule, true);
    document.fonts?.removeEventListener("loadingdone", schedule);
    document.fonts?.removeEventListener("loadingerror", schedule);
  });
  return id;
}

function wiki_fit_stop(id) {
  wikiFitWatches.get(id)?.();
  wikiFitWatches.delete(id);
}

// Measure again, a frame from now: what the measures were taken for
// changed without the cards' layout changing (a blank line, the theme's
// name for the same colours), and its marks wait for a measure.
function wiki_fit_again(id) {
  wikiFitAgain.get(id)?.();
}

// The slide the cursor is in kept in sight, in the editor's preview of a
// presentation and in the preview in a window of its own, whether or not
// their cards are measured (WP5.145 of docs/PLAN.md). Wiki.App.View.Preview
// renders on the cards' element the number, from 1, of the cursor's slide
// (data-cursor-slide, empty for a deck no editor is writing) and what is
// shown (data-cursor-shows: "deck" for every slide, "slide" for the
// cursor's alone). With one slide shown, the writer may flip to another
// slide than the cursor's (WP5.149): data-cursor-slide is then that
// slide's number, so that the step to it, and the return to the cursor's
// slide, bring its card into view as a move of the cursor does.
//
// The follow's state is the number, the way of showing and what the cards
// scroll in: the element (the editor's pane beside the text) or the window
// (the editor's preview shown alone, the preview in a window of its own).
// While the cards are shown, a change of any of the three brings the
// cursor's card into view, and so does the cards coming to be shown. While
// they are not shown, nothing is scrolled and nothing is kept for later:
// coming to be shown brings the cursor's card into view whatever happened
// while they were hidden. A rename, or any other change of the text,
// changes none of the three, and scrolls nothing.
//
// The first render is followed as any change when it has a cursor's slide:
// an editor's text, whether the window's first message or a text shown as
// a document before. A deck without one (a page as saved, in a window of
// its own) is taken as it is, and opens where its page puts it.
//
// When to look again: a change of the attributes or of a card's class (a
// MutationObserver); a change of the cards' element's size, which a change
// of what they scroll in brings (the pane beside the text, half the
// editor's width, gives way to the preview alone, as wide as the editor:
// a ResizeObserver, whose look waits for the next frame); and the cards
// coming to be shown or going (an IntersectionObserver against the page's
// body). The editor's pane of a presentation, closed, is laid out off the
// screen to be measured, invisible (web/style.css), so it has a box all
// the same, and its width may be the open pane's: no change of size tells
// that it opened. The pane closed is placed against the window (position:
// fixed), outside the body, and a pane not laid out has no box, so the
// element of cards intersects the body exactly while the pane is in the
// page, wherever the window is scrolled. The observers only say when to look again: what is
// shown, and what scrolls, is read from the elements then.
// Left as it is: the pane closed and opened again within one frame, which
// no observer sees, scrolls nothing.
//
// Before a scroll, the cards' scale is written for the width they are
// shown at (wikiFitScale), since a pane just opened is measured a frame
// later: a scroll made at the closed pane's scale put the card elsewhere
// once the measure scaled it. The card's top goes to the top of the view
// where the content below it is long enough, and as near as the scroll can
// go otherwise: no room is added after the last card.
const wikiSlideFollows = new Map();

// The bars that stay at the top of the window while it scrolls: the
// header, the page's actions (the window of its own), the editor's top
// (around its toolbar), and the toolbar where it sticks alone (a phone).
// jsbits/layout.js measures the same bars into CSS variables, but only in
// a ResizeObserver's turn: a render that hides the editor's toolbar and
// shows another slide follows the slide before those variables change.
const wikiStuckBars = [".wiki-header", ".page-actions", ".editor-top", ".editor-toolbar"];

// How far down the window the bars that stay at its top reach once they
// are stuck there: their heights as laid out now, each counted once (the
// toolbar inside the editor's top is not counted again).
function wikiStuckHeight() {
  const counted = [];
  for (const selector of wikiStuckBars) {
    const bar = document.querySelector(selector);
    if (!bar || counted.some((outer) => outer.contains(bar))) continue;
    if (!/^(sticky|fixed)$/.test(getComputedStyle(bar).position)) continue;
    counted.push(bar);
  }
  return counted.reduce((sum, bar) => sum + bar.getBoundingClientRect().height, 0);
}

// The element a deck's cards scroll in, whether or not it has anything to
// scroll now; null for the window.
function wikiScrollerOf(root) {
  let scroller = root.parentElement;
  while (scroller && !/(auto|scroll)/.test(getComputedStyle(scroller).overflowY)) scroller = scroller.parentElement;
  return scroller;
}

function wiki_slides_follow(root) {
  const id = ++wikiFitNext;
  const wantedNow = () => `${root.dataset.cursorSlide ?? ""} ${root.dataset.cursorShows ?? ""}`;
  const shownNow = () => root.getClientRects().length > 0 && getComputedStyle(root).visibility === "visible";
  // What was followed last: a deck without a cursor's slide is taken as
  // followed at the start; one with a cursor's slide is not, and the first
  // look brings its card into view.
  let followed = (root.dataset.cursorSlide ?? "") === "" ? wantedNow() : null;
  let followedIn = wikiScrollerOf(root);
  let shown = shownNow();
  // Whether the card was brought into view: not when it is not drawn yet,
  // or not shown yet (a render that changes the number in one step and the
  // card's class in a later one).
  const bringIntoView = (scroller) => {
    const number = root.dataset.cursorSlide ?? "";
    // The deck's own cards, the element's children: a slide's own HTML may
    // hold an element of that class.
    const card = [...root.children].find((child) => child.classList.contains("slide-frame") && child.dataset.slide === number);
    if (!card || getComputedStyle(card).visibility !== "visible") return false;
    if (wikiFitScaled.has(root)) wikiFitScale(root);
    // In the window, the card's top goes below the bars that stay at the
    // window's top, read from the bars now (wikiStuckHeight), with a gap of
    // 0.75rem. The browser stops the scroll at its end.
    if (scroller) scroller.scrollTop += card.getBoundingClientRect().top - scroller.getBoundingClientRect().top;
    else {
      const gap = 0.75 * parseFloat(getComputedStyle(document.documentElement).fontSize);
      window.scrollTo(window.scrollX, window.scrollY + card.getBoundingClientRect().top - wikiStuckHeight() - gap);
    }
    // For the browser tests: told of each scroll, with the card's number.
    globalThis.wikiSlidesFollowed?.(Number(number));
    return true;
  };
  // What is wanted taken as followed while the cards are not shown, or have
  // no cursor's slide, and when its card has been brought into view while
  // they are: a card not drawn yet is brought into view at the next change
  // of the cards.
  const look = () => {
    if (!root.isConnected) return;
    const wanted = wantedNow();
    const scroller = wikiScrollerOf(root);
    if (!shownNow() || (root.dataset.cursorSlide ?? "") === "") {
      shown = shownNow();
      followed = wanted;
      followedIn = scroller;
      return;
    }
    if (shown && wanted === followed && scroller === followedIn) return;
    if (bringIntoView(scroller)) {
      shown = true;
      followed = wanted;
      followedIn = scroller;
    }
  };
  const slides = new MutationObserver(look);
  slides.observe(root, { subtree: true, attributes: true, attributeFilter: ["class", "data-cursor-slide", "data-cursor-shows"] });
  // A change of size is looked at in the next frame, not in the
  // ResizeObserver's callback: the look writes the cards' scale, which
  // changes the height of the element observed, and a change of size made
  // in the callback is reported by the browser as a ResizeObserver loop.
  // One frame is asked at a time, and the look reads the elements as they
  // are when it runs. The frame is the follow's own: a deck whose cards
  // are not measured (the preview in a window of its own) has no
  // measure's frame.
  let frame = 0;
  const lookInFrame = () => {
    frame = 0;
    look();
  };
  const sizes = new ResizeObserver(() => {
    if (frame === 0) frame = requestAnimationFrame(lookInFrame);
  });
  sizes.observe(root);
  // A callback late enough to tell both a hiding and a showing again: the
  // hiding counts, so that the showing brings the card into view.
  const inPage = new IntersectionObserver((entries) => {
    if (entries.some((entry) => !entry.isIntersecting)) shown = false;
    look();
  }, { root: document.body });
  inPage.observe(root);
  wikiSlideFollows.set(id, () => {
    cancelAnimationFrame(frame);
    slides.disconnect();
    sizes.disconnect();
    inPage.disconnect();
  });
  look();
  return id;
}

function wiki_slides_follow_stop(id) {
  wikiSlideFollows.get(id)?.();
  wikiSlideFollows.delete(id);
}

// The focus after a step through the slides shown alone (WP5.149 of
// docs/PLAN.md), made in the step that renders it: the cards' element
// takes the focus unless it has it already, or a button under the slide
// that is still enabled has it. A step hides the slide it leaves, and a
// button at the deck's end is disabled: an element of either loses the
// focus to the page's body, a moment later, and the arrows would reach the
// preview no more. A focus outside the preview is left where it is.
function wiki_slides_keep_focus(root) {
  if (!root.isConnected) return;
  const active = document.activeElement;
  if (active === root) return;
  if (active !== null && active !== document.body && !root.contains(active)) return;
  if (active instanceof HTMLButtonElement && !active.disabled && active.parentElement?.classList.contains("slides-preview-controls")) return;
  root.focus({ preventScroll: true });
}
