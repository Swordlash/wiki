---
pr: 408
title: Tick a task from "Today" on the start page
---

## New features

- A task under "Today" on the start page, and under "Still to do", has a
  box you can tick there, without opening its day's page. The tick is
  saved on the day's page as if you ticked it there: only the box changes,
  and the page gets one more version. With Work's page for today

  ```markdown
  {.day}
  - [ ] ! 09:00 Call the bank
  ```

  a click on the box beside "Call the bank" (or Space, with the box
  focused) saves

  ```markdown
  {.day}
  - [x] ! 09:00 Call the bank
  ```

  The box shows the new state at once and turns busy until the page is
  saved. A task missed on an earlier day leaves "Still to do" once its
  tick is saved. If the save fails, the box goes back and says why. If
  someone else saved the page since "Today" read it, nothing is written,
  and "Today" says "The page changed; tick again." with the page as it is
  now.

  You can tick a box only on a calendar whose pages you may edit.
  Elsewhere the box shows whether the task is done, and is not a control.
  In an encrypted space the page is saved encrypted, as on its own page.

  A tick from "Today" leaves your unpublished draft of the day's page as
  it was. When you open the page in the editor, it offers the draft, as
  after anyone else's save, since the page has changed since the draft
  began.
