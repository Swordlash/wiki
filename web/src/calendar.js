// A calendar's month (WP5.93 of docs/PLAN.md): FullCalendar's month view,
// in an element the calendar's page (the plugin "calendar",
// Wiki.App.Plugin.Calendar) holds by ref and never looks inside. The month
// is read-only: FullCalendar's interaction plugin is not bundled, so
// nothing in it can be dragged or selected. The number of a day that has a
// page is a link to the day's page, and so is each of its entries, which
// the page reads from the days' pages and tells the month (`entries`): in
// the month view, the highlighted ones only.
//
// web/bundle.sh bundles this file, with FullCalendar, into
// islands/calendar.js, and web/src/calendar.css into islands/calendar.css,
// which islands.js loads the first time a calendar's page is shown.
// islands.js decides whether the month is still wanted once they have
// loaded; this module only builds the month and changes its days.
import { Calendar } from "fullcalendar";
import dayGridPlugin from "fullcalendar/daygrid";
import classicTheme from "fullcalendar/themes/classic";

// The day of a cell of the month, as the wiki writes a date: 2026-11-27.
// The month runs in UTC (`timeZone` below), so FullCalendar's date of a
// cell is the UTC midnight of its civil day, and this is the identifier
// FullCalendar writes in the cell's data-date. The reader's time zone
// plays no part: a civil date that zone skipped (Pacific/Apia's 30
// December 2011) is still a cell of its own.
const isoDay = (date) => date.toISOString().slice(0, 10);

// The reader's wall clock now, as the month's UTC clock reads it: the
// same year, day and hour, so that the month marks the reader's today.
const wallClock = (now) =>
  new Date(Date.UTC(now.getFullYear(), now.getMonth(), now.getDate(), now.getHours(), now.getMinutes(), now.getSeconds()));

// Whether a click is one the page follows itself, in this tab: the main
// button, no modifier key, and nothing that prevented it already. Any
// other (with Ctrl or Shift, to open a new tab or window) is the
// browser's. The rule is the one the application's own links follow
// (haskell-halogen's plainLeftClick); a day's link has no target and is
// no download.
const plainLeftClick = (event) =>
  event.button === 0 && !event.ctrlKey && !event.metaKey && !event.shiftKey && !event.altKey && !event.defaultPrevented;

// The number of a day, as the cell shows it: 27.
const numberOf = (day) => String(Number(day.slice(8, 10)));

// The link of a day that has a page: its number, pointing at `address`, the
// day's page, and named for screen readers with the whole date (`name`,
// "Friday, 27 November 2026"). A plain click is the application's: its
// default is prevented, and `host` is told the day with a
// `wiki-calendar-day` event.
const dayLink = (host, day, address, name) => {
  const link = document.createElement("a");
  link.className = "calendar-day-link";
  link.href = address;
  link.dataset.date = day;
  link.textContent = numberOf(day);
  link.setAttribute("aria-label", name);
  link.addEventListener("click", (event) => {
    if (!plainLeftClick(event)) return;
    event.preventDefault();
    host.dispatchEvent(new CustomEvent("wiki-calendar-day", { detail: day }));
  });
  return link;
};

// The number of a day without a page, as FullCalendar would show it.
const dayNumber = (day) => {
  const number = document.createElement("span");
  number.textContent = numberOf(day);
  return number;
};

// One date for screen readers in each cell. FullCalendar writes a cell's
// whole date as a text only they read, beside the number, which it hides
// from them. A day's link is read instead, named with the date: in a cell
// with a link, FullCalendar's text is hidden and the number's place is
// shown; in a cell without one, FullCalendar's way is put back, since a
// cell keeps its elements when its link comes or goes. FullCalendar does
// not write these attributes again while the cell stays. Called once
// FullCalendar has put `node` in the number's place, in the same render.
const oneDateRead = (node, linked) => {
  const place = node.parentElement;
  if (!place) return;
  const beside = [...(place.parentElement?.children ?? [])].filter((other) => other !== place);
  if (linked) {
    place.removeAttribute("aria-hidden");
    for (const other of beside) other.setAttribute("aria-hidden", "true");
  } else {
    place.setAttribute("aria-hidden", "true");
    for (const other of beside) other.removeAttribute("aria-hidden");
  }
};

// The name the page gives a view of FullCalendar's, in the range the month
// tells it (Wiki.App.Plugin.Calendar.Island's shownRange).
const viewNames = { dayGridMonth: "month" };

// Whether the month shows an entry in a view: in the month view, only a
// highlighted one.
const shownIn = (viewType, entry) => viewType !== "dayGridMonth" || entry.highlight;

// What the month draws inside an entry: its task box, as a sign (with what
// it means for a screen reader: done, missed or to do), its time, and its
// label. FullCalendar's own colours of an event are not used: an entry is
// drawn as text (`eventOf`, and the stylesheet), bold where it is
// highlighted, struck through where it is a done task and red where it is
// a missed one.
const entryContent = (arg) => {
  const { task, missed } = arg.event.extendedProps;
  const nodes = [];
  const span = (className, text) => {
    const node = document.createElement("span");
    node.className = className;
    node.textContent = text;
    nodes.push(node);
    return node;
  };
  if (task === true || task === false) {
    span("calendar-entry-box", task ? "\u2611" : "\u2610").setAttribute("aria-hidden", "true");
    span("visually-hidden", task ? "Done: " : missed ? "Missed: " : "To do: ");
  }
  if (arg.timeText) span("calendar-entry-time", arg.timeText);
  span("calendar-entry-label", arg.event.title);
  return { domNodes: nodes };
};

// Put a month in `host`, in an element of its own, with the days in `days`
// marked: triples of a date (2026-11-27), the address of its page, and its
// name in words; and with the entries in `entries` (objects of a date, a
// start and an end, "09:30" or null, a label, whether it is highlighted,
// its task box, null, false or true, and whether it is a missed task).
// `now` gives the time now, which the month reads for today's day and opens
// on. The month tells `host` the range it shows, when it is drawn and each
// time the reader pages (`wiki-calendar-range`), and says in `host`'s
// `data-entries` how many entries it was last told, once it has drawn
// them. What is returned changes the days marked (`days(list)`), changes
// the entries (`entries(list)`), and takes the month out (`destroy()`).
export const mount = (host, days, now, entries = []) => {
  const byDay = (list) => new Map(list.map(([day, address, name]) => [day, { address, name }]));
  let pages = byDay(days);
  const place = document.createElement("div");
  place.className = "calendar-month-place";
  host.replaceChildren(place);
  // The date of the day's link that held the focus when FullCalendar began
  // drawing its cell again, until the focus is given back ('giveFocusBack').
  let pendingFocus = null;
  // Give the focus back to the link of the pending date, as the month is
  // once FullCalendar's drawing is done: one microtask after the first
  // drawing that took the focus away, by when every drawing of the same
  // turn has run. Only if nothing else took the focus meanwhile: it is
  // then on no element (the page's body), and only if that date still has
  // a link.
  const giveFocusBack = () => {
    const day = pendingFocus;
    pendingFocus = null;
    const active = document.activeElement;
    if (day === null || (active !== null && active !== document.body)) return;
    place.querySelector(`.calendar-day-link[data-date="${day}"]`)?.focus({ preventScroll: true });
  };
  // The number of each day, a link when the day has a page. FullCalendar
  // asks for it each time it draws the cell: when the days change (a new
  // function is a changed option, and the cells are drawn again with it,
  // reading `pages` as it is then), and when the month's width changes.
  // The new number takes the place of the old, so a link that held the
  // focus loses it: when the focus is on this cell's link as it is asked
  // for, the date is kept, and the focus given back to the link of that
  // date once the drawing is done. A second drawing in the same turn finds
  // the date kept already.
  const topContent = () => (info) => {
    if (info.inPopover) return true;
    const day = isoDay(info.date);
    const page = pages.get(day);
    const node = page ? dayLink(host, day, page.address, page.name) : dayNumber(day);
    const focused = document.activeElement;
    if (focused instanceof HTMLElement && place.contains(focused) && focused.classList.contains("calendar-day-link") && focused.dataset.date === day) {
      if (pendingFocus === null) queueMicrotask(giveFocusBack);
      pendingFocus = day;
    }
    queueMicrotask(() => oneDateRead(node, Boolean(page)));
    return { domNodes: [node] };
  };
  const calendar = new Calendar(place, {
    plugins: [dayGridPlugin, classicTheme],
    initialView: "dayGridMonth",
    timeZone: "UTC",
    now: () => wallClock(now()),
    firstDay: 1,
    locale: "en-GB",
    headerToolbar: { start: "title", end: "today prev,next" },
    buttons: { today: { text: "Today" } },
    height: "auto",
    dayCellTopContent: topContent(),
    eventDisplay: "block",
    eventTimeFormat: { hour: "2-digit", minute: "2-digit", hour12: false },
    eventContent: entryContent,
    // A plain click on an entry, a link to its day's page, is the
    // application's, as a click on the day's number is; any other is the
    // browser's.
    eventClick: (info) => {
      if (!plainLeftClick(info.jsEvent)) return;
      info.jsEvent.preventDefault();
      host.dispatchEvent(new CustomEvent("wiki-calendar-day", { detail: info.event.extendedProps.date }));
    },
    datesSet: (info) => {
      const name = viewNames[info.view.type];
      if (name) host.dispatchEvent(new CustomEvent("wiki-calendar-range", { detail: `${name} ${isoDay(info.start)} ${isoDay(info.end)}` }));
    },
  });
  // The entries as FullCalendar's events: those the view shows, each a
  // link to its day's page. The month runs in UTC, so a time written
  // without an offset is drawn as written. They are given again when the
  // days change, since an entry's link is its day's.
  let told = entries;
  let source = null;
  const eventOf = (entry) => ({
    title: entry.label,
    start: entry.start ? `${entry.date}T${entry.start}:00` : entry.date,
    end: entry.end ? `${entry.date}T${entry.end}:00` : undefined,
    allDay: !entry.start,
    url: pages.get(entry.date)?.address,
    // Drawn as text: no colour behind it, and the text's colour the page's,
    // the palette's red for a missed task, muted for a done one.
    color: "transparent",
    contrastColor: entry.missed ? "var(--c-red)" : entry.task === true ? "var(--muted)" : "var(--text)",
    className: [
      "calendar-entry",
      entry.highlight && "calendar-entry-highlight",
      entry.task === true && "calendar-entry-done",
      entry.missed && "calendar-entry-missed",
    ]
      .filter(Boolean)
      .join(" "),
    extendedProps: { date: entry.date, task: entry.task, missed: entry.missed },
  });
  const drawEntries = () => {
    const viewType = calendar.view.type;
    calendar.batchRendering(() => {
      source?.remove();
      source = calendar.addEventSource(told.filter((entry) => shownIn(viewType, entry)).map(eventOf));
    });
    host.dataset.entries = String(told.length);
  };
  calendar.render();
  drawEntries();
  return {
    days: (list) => {
      pages = byDay(list);
      calendar.setOption("dayCellTopContent", topContent());
      drawEntries();
    },
    entries: (list) => {
      told = list;
      drawEntries();
    },
    destroy: () => {
      calendar.destroy();
      place.remove();
      delete host.dataset.entries;
    },
  };
};
