---
pr: 405
title: A calendar shows a week or a day, with every entry
---

## New features

- A calendar's page has buttons beside its month: "5 days" (Monday to
  Friday), "Week" (Monday to Sunday) and "Day". They show every entry of
  the days' lists, not only the highlighted ones: an entry with a time at
  its hours, from 00:00 to 23:59, and an entry for the whole day in the
  row "All day" above them. A highlighted entry is bold; a done task is
  struck through and a missed one red, as in the month. A line marks the
  time now. The hours open at 07:00 and scroll through the day. A day's
  page `2026-11-23` with

  ```markdown
  {.day}
  - ! 09:00 Standup
  - Lunch
  - [ ] 10:00 Call the bank
  ```

  shows in that week "Standup" in bold at 09:00, "Call the bank" at
  10:00 (in red once 10:00 has passed and it is not ticked), and "Lunch"
  under "All day". The month shows "Standup" only.

- In a week, the name of a day that has a page ("Mon 23") is a link to
  its page, as the day's number is in the month. Click an entry to open
  its day's page.

- The calendar opens on the month each time. On a phone, the month and
  the day are offered; the weeks need a wider screen.
