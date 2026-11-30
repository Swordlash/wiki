// A calendar's month (WP5.93 of docs/PLAN.md): FullCalendar's month view,
// in an element the calendar's page (the plugin "calendar",
// Wiki.App.Plugin.Calendar) holds by ref and never looks inside, and beside
// it, chosen in its toolbar, a week of five days (Monday to Friday), a week
// of seven and a day, FullCalendar's time grid. It always opens on the
// month. It is read-only: FullCalendar's interaction plugin is not bundled,
// so nothing in it can be dragged, resized or selected. The number of a day
// that has a page is a link to the day's page, and so is the day's header
// in the weeks and the day, and each of its entries, which the page reads
// from the days' pages and tells the month (`entries`): in the month view,
// the highlighted ones only, and in the others every one: the page decides
// which, and the month draws those it is told.
//
// web/bundle.sh bundles this file, with FullCalendar, into
// islands/calendar.js, and web/src/calendar.css into islands/calendar.css,
// which islands.js loads the first time a calendar's page is shown.
// islands.js decides whether the month is still wanted once they have
// loaded; this module only builds the month and changes its days.
import { Calendar } from "fullcalendar";
import dayGridPlugin from "fullcalendar/daygrid";
import timeGridPlugin from "fullcalendar/timegrid";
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

// The link of a day that has a page: its number (or `text`, a header's),
// pointing at `address`, the day's page, and named for screen readers with
// the whole date (`name`, "Friday, 27 November 2026"). A plain click is the application's: its
// default is prevented, and `host` is told the day with a
// `wiki-calendar-day` event.
const dayLink = (host, day, address, name, text = numberOf(day)) => {
  const link = document.createElement("a");
  link.className = "calendar-day-link";
  link.href = address;
  link.dataset.date = day;
  link.textContent = text;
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
// tells it (Wiki.App.Plugin.Calendar.Island's shownRange): the month, the
// week of five days (Monday to Friday), the week of seven, and the day.
const viewNames = { dayGridMonth: "month", timeGridWorkWeek: "work-week", timeGridWeek: "week", timeGridDay: "day" };

// The time an entry shows: its start, or for a span its start and its end
// (09:00–10:00), as its day's list says them; nothing for a whole day.
const timeOf = (start, end) => (start && end ? `${start}\u2013${end}` : (start ?? ""));

// The label an entry shows, and its name for a screen reader: its text, or
// for an entry without one ("- !") the word a day's page names such an item
// by: "Task" for a task, as its box is named, and "Entry" for the rest.
const labelOf = (entry) => entry.label || (entry.task === true || entry.task === false ? "Task" : "Entry");

// The day a view opens on when the reader leaves the month for it: a day
// of the month shown (from `first` to the day before `after`, UTC
// midnights) that the view shows. Today when it is in that month, else the
// month's first day. For the week of five days, a Saturday or a Sunday is
// moved to the Monday after it, the next working days, unless that Monday
// is in the next month: then to the Friday before, so that the week shown
// is still of the month shown. FullCalendar's own choice is the month's
// first day as it is: a month beginning on a Sunday would open the five
// days of the week before, all of the month before.
export const openingDay = (viewType, first, after, today) => {
  const day = new Date(first <= today && today < after ? today : first);
  if (viewType !== "timeGridWorkWeek") return day;
  const weekday = day.getUTCDay();
  if (weekday !== 0 && weekday !== 6) return day;
  const monday = new Date(day);
  monday.setUTCDate(day.getUTCDate() + (weekday === 6 ? 2 : 1));
  if (monday < after) return monday;
  day.setUTCDate(day.getUTCDate() - (weekday === 6 ? 1 : 2));
  return day;
};

// The hour the weeks and the day open at, scrolled to it.
const openingTime = "07:00:00";

// A time of day as FullCalendar reads it, from minutes after midnight:
// 570 is 09:30:00; 1440, the end of the day, is its last second, 23:59:59.
const clockOf = (minutes) => {
  if (minutes >= 24 * 60) return "23:59:59";
  const two = (n) => String(n).padStart(2, "0");
  return `${two(Math.floor(minutes / 60))}:${two(minutes % 60)}:00`;
};

// Minutes after midnight of a time of a day's list: "09:30" is 570.
const minutesOf = (clock) => {
  const [hours, minutes] = clock.split(":").map(Number);
  return hours * 60 + minutes;
};

// The start and the end an entry at a time is drawn from and to, in a view
// (date-times in the month's UTC), never past its day's last second:
// FullCalendar gives an event without an end an hour, and draws a block
// that crosses midnight across two days.
//
// - In the month, its own times, and an entry at a time alone a minute.
// - In the weeks and the day, a block at least half an hour long, one row
//   of the hours, so that it is tall enough to read: FullCalendar would
//   draw a shorter one at its least height, past the bottom of its column
//   near midnight. A block that would end after midnight is moved up to
//   end at the day's last second: 23:59 alone, or 23:58-23:59, is drawn
//   23:30-23:59:59 (`moved`). The entry still shows its own times
//   ('timeHiddenIn').
export const drawnTimes = (viewType, entry) => {
  const start = minutesOf(entry.start);
  const end = entry.end ? minutesOf(entry.end) : start;
  const length = Math.max(end - start, viewType === "dayGridMonth" ? 1 : 30);
  const from = Math.min(start, 24 * 60 - length);
  return { start: `${entry.date}T${clockOf(from)}`, end: `${entry.date}T${clockOf(from + length)}`, moved: from !== start, length };
};

// How an entry at a time is drawn in the weeks, whose columns are narrow:
// with a title, its name ('nameOf'), which shows its whole time and label
// on hover; and without its time, when its block holds one line of text:
// an entry at a time alone, or a span shorter than an hour (half an hour
// is one row of the hours, one line), unless the block is drawn from
// another time than the entry's ('drawnTimes'). Its place on the hours
// says the time, and the label, which tells entries apart, gets the line.
// A screen reader
// still hears the time. A longer span keeps its time on a line of its own.
// The day has room for the time; the month draws no blocks.
const inWeek = (viewType, entry) => (viewType === "timeGridWeek" || viewType === "timeGridWorkWeek") && Boolean(entry.start);
const timeHiddenIn = (viewType, entry) => {
  if (!inWeek(viewType, entry)) return false;
  const drawn = drawnTimes(viewType, entry);
  return drawn.length < 60 && !drawn.moved;
};

// An entry's name, as a screen reader reads its link: what its box means,
// its time and its label ("To do: 14:00 Dentist"). The title of an entry
// in the weeks is the same, so that hovering shows the time and the whole
// label, and a screen reader, which reads a title equal to the name once,
// hears nothing twice.
const nameOf = (event) => {
  const { task, missed, start, end } = event.extendedProps;
  const meaning = task === true ? "Done:" : task === false ? (missed ? "Missed:" : "To do:") : "";
  return [meaning, timeOf(start, end), event.title].filter(Boolean).join(" ");
};

// What the month draws inside an entry: its task box, as a sign (with what
// it means for a screen reader: done, missed or to do), its time, and its
// label. In the weeks, a block of one line shows no time ('timeHiddenIn'):
// the time is still there for a screen reader, and in the entry's title.
// FullCalendar's own colours of an event are not used: an entry is drawn
// as text (`eventOf`, and the stylesheet), bold where it is
// highlighted, struck through where it is a done task and red where it is
// a missed one.
const entryContent = (arg) => {
  const { task, missed, start, end, timeHidden, block, moved } = arg.event.extendedProps;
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
  const time = timeOf(start, end);
  if (time) span(timeHidden ? "calendar-entry-time visually-hidden" : "calendar-entry-time", time);
  // The label says which entry it is too: its day, its place among its
  // day's entries, and its time, beside its text. It is drawn with the
  // entry, at once, so the focus can be given back to the entry in the
  // same turn ('giveFocusBack').
  const label = span("calendar-entry-label", arg.event.title);
  label.dataset.entry = arg.event.extendedProps.key;
  label.dataset.date = arg.event.extendedProps.date;
  label.dataset.time = time;
  if (!block) return { domNodes: nodes };
  // A block of the hours is one element of the wiki's, laid out by the
  // stylesheet, not by FullCalendar, which stacks what it is given: a
  // block shorter than an hour on one line, the label taking the room
  // left; a longer one with the box and the time on a line, the label
  // under them.
  const body = document.createElement("span");
  body.className = `calendar-entry-body calendar-entry-${block}${moved ? " calendar-entry-moved" : ""}`;
  const line = document.createElement("span");
  line.className = "calendar-entry-line";
  line.append(...nodes.slice(0, -1));
  body.append(line, label);
  return { domNodes: [body] };
};

// The entries as the month is told them. A tab opened before pull request
// #405 runs the program of then, which gives a bare array of every entry
// read and leaves to the month which ones a view shows: such entries are
// drawn by that rule (in the month the highlighted ones, in the other
// views every one), and said drawn whatever the range. For such tabs only,
// until they are reloaded; this can go once none is left.
const toldOf = (given) => (Array.isArray(given) ? { range: null, older: true, entries: given } : given);

// Put a month in `host`, in an element of its own, with the days in `days`
// marked: triples of a date (2026-11-27), the address of its page, and its
// name in words; and with the entries in `entries` (with their range, as
// below; each an object of a date, its place among its day's entries, a
// start and an end, "09:30" or null, a label, whether it is highlighted,
// its task box, null, false or true, and whether it is a missed task).
// `now` gives the time now, which the month reads for today's day and the
// line of the present time, and opens on. The month tells `host` the range
// it shows, when it is drawn and each time the reader pages or changes the
// view (`wiki-calendar-range`), and says in `host`'s `data-entries` how many
// entries it was last told and in `data-view` the view, once it has drawn
// and shown them. What is returned changes the days marked (`days(list)`), changes
// the entries (`entries(told)`), and takes the month out (`destroy()`).
//
// The entries come with the range they are for (`{ range, entries }`, the
// range as `wiki-calendar-range` names it: "week 2026-11-23 2026-11-30"),
// and are those that range shows: which entries a view shows (in the month
// the highlighted ones only) is the page's to decide
// (Wiki.App.Plugin.Calendar.Machine's shownIn), and the month draws what it
// is told. After the reader pages or changes the view, the month draws the
// entries it has until the page tells it those of the new range; in
// another view than theirs, none. `data-entries` and `data-view` are there
// only while the entries drawn are those of the range shown.
export const mount = (host, days, now, entries = { range: null, entries: [] }) => {
  const byDay = (list) => new Map(list.map(([day, address, name]) => [day, { address, name }]));
  let pages = byDay(days);
  const place = document.createElement("div");
  place.className = "calendar-month-place";
  host.replaceChildren(place);
  // What held the focus when FullCalendar began drawing it again, until
  // the focus is given back ('giveFocusBack'): a day's link, by its date
  // (`{ date }`), or an entry, by its date, its time and its label as the
  // month was told them (`{ date, entry: { time, label } }`). An entry is
  // not kept by its place among its day's entries: an item added or taken
  // out before it on the day's page moves it.
  let pendingFocus = null;
  // Keep what holds the focus to give it back once the drawing is done.
  const keepFocus = (target) => {
    if (pendingFocus === null) queueMicrotask(giveFocusBack);
    pendingFocus = target;
  };
  // The entry that holds the focus, if one does: its day, its time and its
  // label.
  const focusedEntry = () => {
    const focused = document.activeElement;
    const label = focused instanceof HTMLElement && place.contains(focused) ? focused.querySelector(".calendar-entry-label") : null;
    return label ? { date: label.dataset.date, entry: { time: label.dataset.time, label: label.textContent } } : null;
  };
  const sameEntry = (a, b) => a !== null && b !== null && a.date === b.date && a.entry.time === b.entry.time && a.entry.label === b.entry.label;
  // The link the focus goes back to: a day's link by its date; an entry,
  // when its day has exactly one entry of that time and label, else the
  // day's link, since which of several it was cannot be told.
  const linkFor = (target) => {
    const dayLink = place.querySelector(`.calendar-day-link[data-date="${target.date}"]`);
    if (!target.entry) return dayLink;
    const matching = [...place.querySelectorAll(".calendar-entry-label")].filter(
      (label) => label.dataset.date === target.date && label.dataset.time === target.entry.time && label.textContent === target.entry.label,
    );
    return matching.length === 1 ? matching[0].closest("a, [tabindex]") : dayLink;
  };
  // Give the focus back to what is pending, as the month is once
  // FullCalendar's drawing is done: one microtask after the first drawing
  // that took the focus away, by when every drawing of the same turn has
  // run. Only if nothing else took the focus meanwhile: it is then on no
  // element (the page's body). FullCalendar draws a new entry hidden until
  // it has measured it, a frame or so later, and a hidden link takes no
  // focus: then the focus is given back when the entries are shown
  // ('whenShown'), unless `shown` says they are.
  //
  // The weeks and the day have boxes that scroll by themselves, the hours
  // and the row of whole days ('scrollers'), and FullCalendar moves them
  // when it draws the entries again: their scroll is kept when the entries
  // are given again for the same range and view ('keepScroll'), and put
  // back here, before the focus. A link given the focus back is scrolled
  // into the view of its own box, that box alone: the page does not move.
  const giveFocusBack = (shown = false) => {
    if (pendingScroll !== null) scrollers().forEach((box, i) => i < pendingScroll.length && (box.scrollTop = pendingScroll[i]));
    if (shown) pendingScroll = null;
    const target = pendingFocus;
    if (target === null) return;
    const active = document.activeElement;
    if (active !== null && active !== document.body) {
      pendingFocus = null;
      return;
    }
    const link = linkFor(target);
    if (link && !shown && getComputedStyle(link).visibility === "hidden") return;
    pendingFocus = null;
    link?.focus({ preventScroll: true });
    const box = link && scrollers().find((scroller) => scroller.contains(link));
    if (box) {
      const view = box.getBoundingClientRect();
      const at = link.getBoundingClientRect();
      if (at.top < view.top) box.scrollTop -= view.top - at.top;
      else if (at.bottom > view.bottom) box.scrollTop += at.bottom - view.bottom;
    }
  };
  // The boxes of the weeks and the day that scroll by themselves, in the
  // order of the page: those directly in the grid's groups of rows whose
  // overflow scrolls, the row of whole days (calendar.css) and the hours.
  // None in the month.
  const scrollers = () =>
    [...place.querySelectorAll('[role="rowgroup"] > *')].filter((box) => ["auto", "scroll"].includes(getComputedStyle(box).overflowY));
  // The scrolls to put back once the entries are drawn again, one a box,
  // or null; and the range and view the entries were last drawn for.
  let pendingScroll = null;
  let drawnFor = null;
  // Keep the boxes' scrolls before the entries are given again, when they
  // are for the range and the view drawn: a change of range or view starts
  // afresh. A second drawing before the first is shown keeps the scrolls
  // kept first.
  const keepScroll = () => {
    const now = `${calendar.view.type} ${shownRange}`;
    if (now !== drawnFor) pendingScroll = null;
    else if (pendingScroll === null) pendingScroll = scrollers().map((box) => box.scrollTop);
    drawnFor = now;
  };
  // The range and view the hours were last opened at seven for: once the
  // first entries of a new range or view are drawn, and only then
  // ('whenShown'). FullCalendar scrolls to `scrollTime` when it draws the
  // grid, before the row of whole days and the rows of the hours have
  // their heights, and the hours then open later in the day.
  let openedFor = null;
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
    if (focused instanceof HTMLElement && place.contains(focused) && focused.classList.contains("calendar-day-link") && focused.dataset.date === day) keepFocus({ date: day });
    queueMicrotask(() => oneDateRead(node, Boolean(page)));
    return { domNodes: [node] };
  };
  // The header of each day in the weeks and the day: a link to the day's
  // page when the day has one, by the same rule as a day's number in the
  // month, and FullCalendar's text when it has none. The month's headers
  // name the days of the week, and are FullCalendar's own. Drawn again,
  // and the focus kept, as a day's number is ('topContent').
  // FullCalendar hides a header's text from screen readers, beside a
  // whole date only they read, one element further out than in a month's
  // cell: the element around the text's is the place 'oneDateRead' shows
  // or hides.
  const headerContent = () => (info) => {
    if (info.view.type === "dayGridMonth" || info.inPopover) return true;
    const day = isoDay(info.date);
    const page = pages.get(day);
    const node = page ? dayLink(host, day, page.address, page.name, info.text) : document.createElement("span");
    if (page) node.classList.add("calendar-day-head");
    else node.textContent = info.text;
    const focused = document.activeElement;
    if (focused instanceof HTMLElement && place.contains(focused) && focused.classList.contains("calendar-day-link") && focused.dataset.date === day) keepFocus({ date: day });
    queueMicrotask(() => node.parentElement && oneDateRead(node.parentElement, Boolean(page)));
    return { domNodes: [node] };
  };
  // The date a view opens on when the reader leaves the month for it
  // ('openingDay'), or none: leaving a week or a day for the month,
  // FullCalendar opens the month of the date the view was opened or paged
  // to, a date of the days shown.
  const openingDate = (viewType) => {
    const view = calendar.view;
    if (view.type !== "dayGridMonth" || viewType === "dayGridMonth") return undefined;
    const clock = wallClock(now());
    return openingDay(viewType, view.currentStart, view.currentEnd, new Date(Date.UTC(clock.getUTCFullYear(), clock.getUTCMonth(), clock.getUTCDate())));
  };
  // The view a view's button shows, and the button's text and class. The
  // class names the button for the stylesheet, which hides the weeks'
  // buttons where the calendar is too narrow for them (calendar.css). A
  // click that opens the view on a date of its own ('openingDate') keeps
  // FullCalendar from changing the view again after it, which would tell
  // the range twice; any other is left to FullCalendar.
  const viewButton = (text, name, viewType) => ({
    text,
    class: `calendar-view-${name}`,
    click: (event) => {
      const date = openingDate(viewType);
      if (date === undefined) return;
      event.preventDefault();
      calendar.changeView(viewType, date);
    },
  });
  const calendar = new Calendar(place, {
    plugins: [dayGridPlugin, timeGridPlugin, classicTheme],
    initialView: "dayGridMonth",
    timeZone: "UTC",
    now: () => wallClock(now()),
    firstDay: 1,
    locale: "en-GB",
    headerToolbar: { start: "title", end: "dayGridMonth,timeGridWorkWeek,timeGridWeek,timeGridDay today prev,next" },
    buttons: {
      today: { text: "Today" },
      dayGridMonth: viewButton("Month", "month", "dayGridMonth"),
      timeGridWorkWeek: viewButton("5 days", "work-week", "timeGridWorkWeek"),
      timeGridWeek: viewButton("Week", "week", "timeGridWeek"),
      timeGridDay: viewButton("Day", "day", "timeGridDay"),
    },
    // The month as tall as its weeks; the weeks and the day a window of
    // about twelve hours, which scrolls through the day.
    // In the weeks and the day, two entries at one time are drawn side by
    // side, not over each other: an entry has no colour behind it. The row
    // of whole days is bounded by the stylesheet, and scrolls. The entries
    // of a day follow their time, and then their order on the day's page
    // (`place`), not their titles.
    views: {
      dayGridMonth: { height: "auto" },
      timeGridWorkWeek: { type: "timeGrid", duration: { weeks: 1 }, weekends: false },
    },
    slotEventOverlap: false,
    eventOrder: "start,place",
    contentHeight: 600,
    // The weeks and the day: the hours of a 24-hour clock, the entries of
    // the whole day in a row above them, the line of the present time (by
    // the reader's wall clock, as today's cell is marked in the month), and
    // the hours opened at seven in the morning.
    slotHeaderFormat: { hour: "2-digit", minute: "2-digit", hour12: false },
    allDayText: "All day",
    nowIndicator: true,
    scrollTime: openingTime,
    // A row of the hours, half an hour, at least as tall as a line of an
    // entry's text with the block's padding: FullCalendar makes the rows
    // lower in a narrow grid, and a block of half an hour then cuts the
    // bottoms of its letters.
    slotMinHeight: 24,
    dayHeaderContent: headerContent(),
    dayCellTopContent: topContent(),
    eventDisplay: "block",
    eventTimeFormat: { hour: "2-digit", minute: "2-digit", hour12: false },
    // An entry is drawn again, by FullCalendar, as its day's cell is: when
    // the entry that holds the focus is, the focus is given back to the
    // new one once the drawing is done, as for a day's link.
    eventContent: (arg) => {
      const focused = focusedEntry();
      const { date, start, end } = arg.event.extendedProps;
      if (sameEntry(focused, { date, entry: { time: timeOf(start, end), label: arg.event.title } })) keepFocus(focused);
      return entryContent(arg);
    },
    // Each entry's element says which entry it is: its date and its place
    // among its day's entries, which name it from one drawing to the next.
    eventDidMount: (info) => {
      info.el.dataset.entry = info.event.extendedProps.key;
      if (info.event.extendedProps.titled && !info.el.title) info.el.title = nameOf(info.event);
    },
    // A plain click on an entry, a link to its day's page, is the
    // application's, as a click on the day's number is; any other is the
    // browser's.
    eventClick: (info) => {
      if (!plainLeftClick(info.jsEvent)) return;
      info.jsEvent.preventDefault();
      host.dispatchEvent(new CustomEvent("wiki-calendar-day", { detail: info.event.extendedProps.date }));
    },
    // The range shown, told to the page when it is drawn, when the reader
    // pages, and when the reader changes the view. The entries are given
    // again ('drawEntries'): a new view draws them to other ends, and
    // until the page tells the entries of the new range, the month does
    // not say it has drawn them.
    datesSet: (info) => {
      const name = viewNames[info.view.type];
      shownRange = `${name} ${isoDay(info.start)} ${isoDay(info.end)}`;
      // A time grid shown again after the month is a new one: it opens at
      // seven again ('openedFor').
      if (info.view.type === "dayGridMonth") openedFor = null;
      if (name) host.dispatchEvent(new CustomEvent("wiki-calendar-range", { detail: shownRange }));
      if (drawnView !== null) drawEntries();
    },
  });
  // The entries as FullCalendar's events: those the view shows, each a
  // link to its day's page. The month runs in UTC, so a time written
  // without an offset is drawn as written. They are given again when the
  // days change, since an entry's link is its day's. FullCalendar makes
  // every entry's element anew when they are given again: an entry that
  // holds the focus then is kept, by its date and place, and the focus
  // given back to it once the drawing is done ('keepFocus').
  let told = toldOf(entries);
  let source = null;
  // The view the entries were last given for, null before the first
  // drawing; and the range shown, as `wiki-calendar-range` names it.
  let drawnView = null;
  let shownRange = null;
  const eventOf = (viewType, entry) => ({
    title: labelOf(entry),
    start: entry.start ? drawnTimes(viewType, entry).start : entry.date,
    end: entry.start ? drawnTimes(viewType, entry).end : undefined,
    allDay: !entry.start,
    url: pages.get(entry.date)?.address,
    // Drawn as text: no colour behind it, and the text's colour the page's,
    // the palette's red for a missed task, muted for a done one.
    color: "transparent",
    contrastColor: entry.missed ? "var(--c-red)" : entry.task === true ? "var(--muted)" : "var(--text)",
    className: [
      "calendar-entry",
      viewType !== "dayGridMonth" && entry.start && "calendar-entry-timed",
      entry.highlight && "calendar-entry-highlight",
      entry.task === true && "calendar-entry-done",
      entry.missed && "calendar-entry-missed",
    ]
      .filter(Boolean)
      .join(" "),
    extendedProps: {
      date: entry.date,
      key: `${entry.date}:${entry.place}`,
      place: entry.place,
      task: entry.task,
      missed: entry.missed,
      start: entry.start,
      end: entry.end,
      timeHidden: timeHiddenIn(viewType, entry),
      // How a block of the hours is laid out ('entryContent'): on one line
      // when it is shorter than an hour, else on two.
      block: viewType !== "dayGridMonth" && entry.start ? (drawnTimes(viewType, entry).length < 60 ? "short" : "tall") : null,
      // Whether the block is drawn from another time than the entry's: its
      // clock, which says so, then keeps its width ('entryContent').
      moved: viewType !== "dayGridMonth" && Boolean(entry.start) && drawnTimes(viewType, entry).moved,
      titled: inWeek(viewType, entry),
    },
  });
  // Keep the entry that holds the focus, if one does, before anything of
  // the month is drawn again: a change of the days draws the cells again,
  // and the entries in them with them.
  const keepFocusedEntry = () => {
    const entry = focusedEntry();
    if (entry) keepFocus(entry);
  };
  // Once the entries drawn are shown (FullCalendar shows a new one a frame
  // or so after it draws it, once measured), give back the focus an entry
  // held, and say in `data-entries` how many entries the month was told,
  // and in `data-view` the view they were drawn for ("week"), when they
  // are those of the range shown; else neither: what the browser suite
  // waits for. A later drawing watches in the place of this one's; it
  // waits a second at most, then gives up waiting.
  let watching = 0;
  const whenShown = (viewType) => {
    const watch = ++watching;
    let frames = 0;
    const check = () => {
      if (watch !== watching || !place.isConnected) return;
      const hidden = [...place.querySelectorAll(".calendar-entry")].some((node) => getComputedStyle(node).visibility === "hidden");
      if (hidden && frames++ < 60) {
        requestAnimationFrame(check);
        return;
      }
      const now = `${viewType} ${shownRange}`;
      if (viewType !== "dayGridMonth" && openedFor !== now && (told.older || told.range === shownRange)) {
        // The scrolls kept from a drawing of this range's entries before
        // it are FullCalendar's first, not the reader's.
        pendingScroll = null;
        calendar.scrollToTime(openingTime);
        openedFor = now;
      }
      giveFocusBack(true);
      if (told.older || (told.range !== null && told.range === shownRange)) {
        host.dataset.entries = String(told.entries.length);
        host.dataset.view = viewNames[viewType] ?? viewType;
      } else {
        delete host.dataset.entries;
        delete host.dataset.view;
      }
    };
    check();
  };
  const drawEntries = () => {
    const viewType = calendar.view.type;
    drawnView = viewType;
    // The entries told for this view, or none for another's.
    const shown = told.older
      ? told.entries.filter((entry) => viewType !== "dayGridMonth" || entry.highlight)
      : told.range?.split(" ")[0] === viewNames[viewType]
        ? told.entries
        : [];
    keepScroll();
    calendar.batchRendering(() => {
      source?.remove();
      source = calendar.addEventSource(shown.map((entry) => eventOf(viewType, entry)));
    });
    whenShown(viewType);
  };
  calendar.render();
  drawEntries();
  return {
    days: (list) => {
      keepFocusedEntry();
      pages = byDay(list);
      calendar.setOption("dayCellTopContent", topContent());
      calendar.setOption("dayHeaderContent", headerContent());
      drawEntries();
    },
    entries: (given) => {
      keepFocusedEntry();
      told = toldOf(given);
      drawEntries();
    },
    destroy: () => {
      calendar.destroy();
      place.remove();
      watching += 1;
      delete host.dataset.entries;
      delete host.dataset.view;
    },
  };
};
