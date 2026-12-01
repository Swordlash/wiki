---
pr: 407
title: The start page shows "Today" from your calendars
---

## New features

- Once you subscribe to a calendar (the button "Subscribe" on its page),
  the start page shows "Today" above its text: the entries of today's
  page of every calendar you subscribed to, in one list. Entries for the
  whole day come first, then the others by the hour, each with its
  calendar's name in small letters and a link to its day's page. A
  highlighted entry is bold, a done task is struck through, and a task
  whose hour has passed is red.

  Under "Still to do" come the highlighted tasks of the last two weeks
  that are not done yet, under their dates, until you tick them or move
  them to another day. A calendar with no page for today is named, with
  a link to it. With calendars "Work" and "Home", and Work's page for
  today

  ```markdown
  {.day}
  - ! Plan the week
  - [ ] ! 09:00 Call the bank
  - 15:00 Review
  ```

  the start page shows, at noon:

  ```text
  Today
  Plan the week                 Work
  ☐ 09:00 Call the bank         Work     (in red)
  15:00 Review                  Work
  No page for today in Home.
  ```

  Calendars in encrypted spaces are read and shown in your browser, as
  on their own pages; one this browser cannot open yet says so, with a
  link to open it. A calendar you subscribed to that is gone has a
  button "Unsubscribe".
