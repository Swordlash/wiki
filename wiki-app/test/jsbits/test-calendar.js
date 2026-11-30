// A calendar's month as the browser suite drives it (Test.Browser.Contents),
// through what the month takes from outside itself
// (globalThis.wikiIslands.calendarHooks, web/src/islands.js): the load of
// its module and stylesheet, held until the test lets it go, as if the
// files took that long; and the time now, fixed for an example. And the
// console's errors, kept while a load is held.
//
// The runner serves the bundle's files itself, so no request for them can
// be held at the network: what is held is the promise of the files, after
// the page has asked for the month and kept on its element that it wants
// one. Let go after the page has gone on, the load ends with the element
// out of the page and dropped, as a late load does.

// Hold the next load of the month, keeping the elements of the months in
// the page as it starts, and keep the console's errors. Only the one load
// is held: the hook is given back as soon as it is asked, so that an
// example that fails before wiki_test_calendar_release leaves the next one
// a month to draw.
function wiki_test_calendar_hold() {
  const hooks = globalThis.wikiIslands.calendarHooks;
  const load = hooks.load;
  const test = { hooks, load, held: [], hosts: [], errors: [], logError: console.error };
  globalThis.wikiTestCalendar = test;
  hooks.load = () => {
    hooks.load = load;
    test.hosts.push(...document.querySelectorAll(".calendar-month"));
    return new Promise((resolve, reject) =>
      test.held.push({
        go: () => load().then(resolve, reject),
        fail: () => reject(new TypeError("Failed to fetch dynamically imported module: islands/calendar.js")),
      }),
    );
  };
  console.error = (...args) => {
    test.errors.push(args.map(String).join(" "));
    test.logError.apply(console, args);
  };
}

// How many loads are held.
function wiki_test_calendar_held() {
  return globalThis.wikiTestCalendar?.held.length ?? 0;
}

// Let the held load go, and give back the console. The promise settles a
// task after the files have come: every reaction to the load's promise,
// the month put in or not, has run by then.
async function wiki_test_calendar_release() {
  const test = globalThis.wikiTestCalendar;
  await Promise.all(test.held.map(({ go }) => go().catch(() => {})));
  await new Promise((nextTask) => setTimeout(nextTask));
  console.error = test.logError;
}

// Let the held load fail, as on a network that went down, and give back
// the console. The promise settles a task later, when every reaction to
// the failure has run.
async function wiki_test_calendar_fail_held() {
  const test = globalThis.wikiTestCalendar;
  for (const { fail } of test.held) fail();
  await new Promise((nextTask) => setTimeout(nextTask));
  console.error = test.logError;
}

// What the elements of the held loads hold now, as JSON: for each, whether
// it is in the page and how many children it has.
function wiki_test_calendar_hosts() {
  return JSON.stringify((globalThis.wikiTestCalendar?.hosts ?? []).map((host) => [host.isConnected, host.childElementCount]));
}

// The console's errors kept since wiki_test_calendar_hold, as JSON.
function wiki_test_calendar_errors() {
  return JSON.stringify(globalThis.wikiTestCalendar?.errors ?? []);
}

// How many months of FullCalendar's the page holds.
function wiki_test_calendar_months() {
  return document.querySelectorAll(".calendar-month-place").length;
}

// Fix the time now, as the month reads it, at noon of a day (2026-11-27),
// in the browser's time zone; with "" give it back the browser's clock.
function wiki_test_calendar_today(day) {
  const hooks = globalThis.wikiIslands.calendarHooks;
  if (day === "") {
    hooks.now = () => new Date();
    return;
  }
  const [year, month, date] = String(day).split("-").map(Number);
  hooks.now = () => new Date(year, month - 1, date, 12, 0, 0);
}

// Fix the time now, as the program reads the reader's clock (a day's
// missed tasks, the start page's "Today": wikiIslands.clockHooks), at a
// time of a day ("2026-11-27", "12:00"), in the browser's time zone; with
// "" give it back the browser's clock.
function wiki_test_reader_now(day, time) {
  const hooks = globalThis.wikiIslands.clockHooks;
  if (day === "") {
    hooks.now = () => new Date();
    return;
  }
  const [year, month, date] = String(day).split("-").map(Number);
  const [hours, minutes] = String(time).split(":").map(Number);
  hooks.now = () => new Date(year, month - 1, date, hours, minutes, 0);
}

// The text of the element that has the focus.
function wiki_test_calendar_focused() {
  return document.activeElement?.textContent ?? "";
}

// Click the first element a selector finds with a click made here, with
// the Ctrl key held or not, and answer whether the page took it: whether
// something prevented its default. The browser is then kept from doing
// what it would, so that no tab opens and the test page stays: a listener
// on the document, which the click reaches after the link's own.
function wiki_test_calendar_click(selector, ctrl) {
  const target = document.querySelector(selector);
  if (!target) return false;
  let taken = false;
  const keep = (event) => {
    taken = event.defaultPrevented;
    event.preventDefault();
  };
  document.addEventListener("click", keep, { once: true });
  target.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, button: 0, ctrlKey: Boolean(ctrl) }));
  document.removeEventListener("click", keep);
  return taken;
}

// Fail the next import of the month's module, as a network that is down
// would, and keep the addresses imported from now on. The page's loader of
// the module may have loaded it already, in an earlier example: a fresh
// loader is put in its place, which has loaded nothing.
function wiki_test_calendar_fail_first() {
  const hooks = globalThis.wikiIslands.calendarHooks;
  const importModule = hooks.importModule;
  const failing = { hooks, importModule, module: hooks.module, urls: [] };
  globalThis.wikiTestCalendarFailing = failing;
  let failed = false;
  hooks.importModule = (url) => {
    failing.urls.push(String(url));
    if (failed) return importModule(url);
    failed = true;
    return Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`));
  };
  hooks.module = hooks.freshModule();
}

// Give back the page's import and loader, and the addresses imported
// since wiki_test_calendar_fail_first, each from its islands/ on, as JSON.
function wiki_test_calendar_unfail() {
  const failing = globalThis.wikiTestCalendarFailing;
  if (!failing) return "[]";
  failing.hooks.importModule = failing.importModule;
  failing.hooks.module = failing.module;
  return JSON.stringify(failing.urls.map((url) => url.slice(url.indexOf("islands/"))));
}

// The date of the day's link that has the focus, or "".
function wiki_test_calendar_focused_date() {
  return document.activeElement?.dataset?.date ?? "";
}

// Make the month's element this many pixels wide, as a narrower window
// makes it (the browser test cannot resize its window), and answer, once
// FullCalendar has drawn the element a selector finds again, whether it
// did: a promise of true when that element was replaced by a new one,
// false after `watchdog` milliseconds without.
function wiki_test_calendar_narrow(selector, width, watchdog) {
  const before = document.querySelector(selector);
  const month = document.querySelector(".calendar-month");
  if (!before || !month) return Promise.resolve(false);
  return new Promise((resolve) => {
    const replaced = () => {
      const now = document.querySelector(selector);
      return now !== null && now !== before;
    };
    const observer = new MutationObserver(() => {
      if (!replaced()) return;
      observer.disconnect();
      clearTimeout(timer);
      // The new link takes the focus in a task's microtasks after it is
      // put in place, which have run when the next task starts.
      setTimeout(() => resolve(true));
    });
    const timer = setTimeout(() => {
      observer.disconnect();
      resolve(false);
    }, watchdog);
    observer.observe(month, { childList: true, subtree: true });
    month.style.width = `${width}px`;
  });
}

// Give the month two lists of days at once, in one turn, as two changes of
// the days in one step would: each a JSON array of dates, every day linked
// to "#" and named with its date. The promise settles a task later, when
// the month has given the focus back (in a microtask of this turn).
async function wiki_test_calendar_days_twice(first, second) {
  const host = document.querySelector(".calendar-month");
  const days = (list) => JSON.stringify(JSON.parse(list).map((day) => [day, "#", day]));
  globalThis.wikiIslands.showCalendar(host, days(first));
  globalThis.wikiIslands.showCalendar(host, days(second));
  await new Promise((nextTask) => setTimeout(nextTask));
}

// Which entry of the month has the focus, by its date and its place among
// its day's entries ("2026-11-20:0"), or "".
function wiki_test_calendar_focused_entry() {
  return document.activeElement?.dataset?.entry ?? "";
}

// Where an entry of the calendar's weeks or day is drawn, found by its date
// and its place among its day's entries ("2026-11-23:0"): the date of the
// column it is in; the time of the hours its top is at, to the quarter
// hour ("09:00"), or "all-day" in the row of whole days above the hours;
// and whether it lies inside that column. "" when no such entry is drawn.
// A day's hours are the tallest of the cells of its date.
function wiki_test_calendar_entry_at(key) {
  const entry = document.querySelector(`.calendar-month .calendar-entry[data-entry="${key}"]`);
  const column = entry?.closest("[role=cell][data-date]");
  if (!column) return "";
  const date = column.dataset.date;
  const height = (cell) => cell.getBoundingClientRect().height;
  const cells = [...document.querySelectorAll(`.calendar-month [role=cell][data-date="${date}"]`)];
  const hours = cells.reduce((tallest, cell) => (height(cell) > height(tallest) ? cell : tallest));
  const box = entry.getBoundingClientRect();
  const within = column.getBoundingClientRect();
  const inside = box.left >= within.left - 1 && box.right <= within.right + 1 && box.top >= within.top - 1 && box.bottom <= within.bottom + 1;
  let at = "all-day";
  if (column === hours) {
    const minutes = Math.round((((box.top - within.top) / within.height) * 24 * 60) / 15) * 15;
    at = `${String(Math.floor(minutes / 60)).padStart(2, "0")}:${String(minutes % 60).padStart(2, "0")}`;
  }
  return `${date} ${at} ${inside}`;
}

// How many of the month's entries reach out of their day's cell: the
// entry's link, and the box, the time and the label in it, each compared
// with the cell of the entry's date.
function wiki_test_calendar_entries_outside() {
  let outside = 0;
  for (const label of document.querySelectorAll(".calendar-month .calendar-entry-label")) {
    const link = label.closest("a");
    const cell = document.querySelector(`.calendar-month [role="cell"][data-date="${label.dataset.date}"]`);
    if (!link || !cell) {
      outside += 1;
      continue;
    }
    const bounds = cell.getBoundingClientRect();
    const parts = [link, ...link.querySelectorAll("span")].map((node) => node.getBoundingClientRect());
    if (parts.some((r) => r.left < bounds.left - 0.5 || r.right > bounds.right + 0.5)) outside += 1;
  }
  return outside;
}

// The height of the hours in the calendar's weeks or day, in pixels: of
// FullCalendar's scroller of the hours, the box that scrolls in the time
// grid other than the row of whole days. 0 when there is none.
function wiki_test_calendar_hours_height() {
  const row = document.querySelector('.calendar-month [role="rowgroup"] > [role="row"]:has(> [role="rowheader"])');
  const hours = [...document.querySelectorAll(".calendar-month [role=table] div")].find((d) => d !== row && getComputedStyle(d).overflowY === "auto");
  return hours ? Math.round(hours.getBoundingClientRect().height) : 0;
}

// Tell the month again the entries it was last told, as a wake's drawing
// does, its `data-entries` taken off first, so that the suite waits for
// the drawing by its coming back.
function wiki_test_calendar_redraw() {
  const host = document.querySelector(".calendar-month");
  delete host.dataset.entries;
  globalThis.wikiIslands.calendarEntries(host, JSON.stringify(host.wikiCalendar.entries));
}

// The boxes of the calendar's weeks or day that scroll by themselves, the
// row of whole days and the hours, in the order of the page.
function calendarScrollers() {
  return [...document.querySelectorAll('.calendar-month [role="rowgroup"] > *')].filter((box) => ["auto", "scroll"].includes(getComputedStyle(box).overflowY));
}

// The scroll of each box of the weeks or the day that scrolls by itself,
// and whether the element that has the focus lies inside the view of the
// box it is in: "499 351 true".
function wiki_test_calendar_scroll_view() {
  const boxes = calendarScrollers();
  const focused = document.activeElement;
  const box = boxes.find((b) => b.contains(focused));
  const inside = (() => {
    if (!box) return false;
    const view = box.getBoundingClientRect();
    const at = focused.getBoundingClientRect();
    return at.top >= view.top - 1 && at.bottom <= view.bottom + 1;
  })();
  return `${boxes.map((b) => Math.round(b.scrollTop)).join(" ")} ${inside}`;
}

// The first hour in view in the weeks or the day, as the hours' rows name
// it: "07:00:00". The hours are the last box that scrolls by itself.
function wiki_test_calendar_first_hour() {
  const hours = calendarScrollers().at(-1);
  if (!hours) return "";
  const top = hours.getBoundingClientRect().top;
  const lane = [...hours.querySelectorAll("[data-time]")].find((e) => /^\d\d:\d\d:\d\d$/.test(e.dataset.time) && e.getBoundingClientRect().top >= top - 1);
  return lane?.dataset.time ?? "";
}

// The label of a timed entry, found by its date and place ("2026-11-27:2"),
// against its block: the width and the height of the label's part inside
// the block, and whether the label lies inside it, as "120 20 true".
function wiki_test_calendar_label_box(key) {
  const block = document.querySelector(`.calendar-month .calendar-entry[data-entry="${key}"]`);
  const label = block?.querySelector(".calendar-entry-label");
  if (!label) return "";
  const b = block.getBoundingClientRect();
  const l = label.getBoundingClientRect();
  const width = Math.max(0, Math.min(l.right, b.right) - Math.max(l.left, b.left));
  const height = Math.max(0, Math.min(l.bottom, b.bottom) - Math.max(l.top, b.top));
  const inside = l.left >= b.left - 0.5 && l.right <= b.right + 0.5 && l.top >= b.top - 0.5 && l.bottom <= b.bottom + 0.5;
  return `${Math.round(width)} ${Math.round(height)} ${inside}`;
}

// What fails in the layout of the timed entries of the calendar's weeks or
// day, as a JSON list of "<entry> <rule>" (empty when all is well), by the
// rules the calendar keeps at its least supported widths:
// - its text's line is not taller than its block ("line taller");
// - its label shows at least a few letters, two of its font's ems,
//   about four letters ("label narrow");
// - an entry drawn from another time than its own shows its whole clock
//   ("clock cut");
// - nothing of it is outside its block, nor its block outside its day's
//   column ("outside").
function wiki_test_calendar_layout_problems() {
  const problems = [];
  const r = (e) => e.getBoundingClientRect();
  for (const block of document.querySelectorAll(".calendar-month a.calendar-entry-timed")) {
    const key = block.dataset.entry;
    const b = r(block);
    const body = block.querySelector(".calendar-entry-body");
    const label = block.querySelector(".calendar-entry-label");
    const line = body?.classList.contains("calendar-entry-short") ? body : body?.querySelector(".calendar-entry-line");
    if (!body || !label || !line) {
      problems.push(`${key} no body`);
      continue;
    }
    if (r(line).height > b.height + 0.5) problems.push(`${key} line taller`);
    const em = parseFloat(getComputedStyle(label).fontSize);
    const shown = Math.min(r(label).right, b.right) - Math.max(r(label).left, b.left);
    if (shown < 2 * em) problems.push(`${key} label narrow`);
    // Drawn from another time than its own: the block's top, as minutes of
    // its day's column, is not the time its label names.
    const column = block.closest("[role=cell][data-date]");
    const [hours, minutes] = (label.dataset.time ?? "").split(/[:\u2013]/).map(Number);
    const drawnAt = column ? ((b.top - r(column).top) / r(column).height) * 24 * 60 : NaN;
    const moved = Math.abs(drawnAt - (hours * 60 + minutes)) > 2;
    const time = block.querySelector(".calendar-entry-time:not(.visually-hidden)");
    const clockCut = !time || time.scrollWidth > time.clientWidth + 0.5 || r(time).right > b.right + 0.5;
    if (moved && clockCut) problems.push(`${key} clock cut`);
    const parts = [...block.querySelectorAll(".calendar-entry-box, .calendar-entry-time:not(.visually-hidden), .calendar-entry-label")];
    const outside = (q, box) => q.left < box.left - 0.5 || q.right > box.right + 0.5;
    if ((column && outside(b, r(column))) || parts.some((p) => outside(r(p), b))) problems.push(`${key} outside`);
  }
  return JSON.stringify(problems);
}

// Make the calendar's element this many pixels wide, as a window of that
// width would leave it, or with 0 as the page makes it. The browser suite
// changes the view after it, and waits for the island's drawing.
function wiki_test_calendar_width(px) {
  const host = document.querySelector(".calendar-month");
  if (host) host.style.width = px > 0 ? `${px}px` : "";
}

// Draw the calendar in this font, whatever the page's is, or in the page's
// again with "". The layout's rules are checked in a font the test names,
// so that a machine's own default font changes nothing: DejaVu Sans, the
// sans-serif of a stock Ubuntu (GitHub's runners), wider than most.
function wiki_test_calendar_font(name) {
  let style = document.getElementById("wiki-test-calendar-font");
  if (!name) {
    style?.remove();
    return;
  }
  if (!style) {
    style = document.createElement("style");
    style.id = "wiki-test-calendar-font";
    document.head.append(style);
  }
  style.textContent = `.calendar-month, .calendar-month * { font-family: "${name}" !important; }`;
}
