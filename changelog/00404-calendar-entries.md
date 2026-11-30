---
pr: 404
title: A calendar's month shows its highlighted entries
---

## New features

- A calendar's month now shows the highlighted entries of its days: the
  items marked `!` in a day's list (`{.day}`) on each day's page, at
  their day, in bold, with their time when they have one. A task shows
  its box: a done task is struck through, and a missed one is red, as on
  the day's page. Click an entry to open its day's page. A day's page
  `2026-11-26` with

  ```markdown
  {.day}
  - ! 09:00 Standup
  - Lunch
  - [x] ! Pay the invoice
  - [ ] ! 10:00 Call the bank
  ```

  shows on the 26th "09:00 Standup", "Pay the invoice" struck through,
  and, from the 27th on, "10:00 Call the bank" in red; "Lunch" is not
  highlighted and is not shown in the month. Tick "Call the bank" on the
  day's page, come back, and the month shows it done. A calendar left
  open turns a task red when its hour passes. This works in an
  encrypted space too: the days' pages are read and decrypted in your
  browser.

- When the entries of some days could not be read, a line under the
  month says how many ("The entries of 2 days could not be read."), with
  "Try again".
