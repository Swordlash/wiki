---
pr: 413
title: Add an expense from a budget's sheet
---

## New features

- A budget's sheet has a form to add an expense, for everyone who may edit
  the page: the day (today to start with), the category, the amount and a
  note. Enter in the amount or the note adds it. For example, on 2 December, with the
  category "food", the amount and the note typed as

  ```text
  Amount: 12,30
  Note:   Bread
  ```

  the expense shows at once under the form as "Adding…", the form is empty
  again for the next one, with the cursor in its amount (what you type
  there stays while the first one is added), and a moment later the row is in the sheet's
  list and its sums. On December's page under the sheet the table has one
  more row:

  ```markdown
  | 2026-12-02 | food | 12.30 |  | Bread |
  ```

  The first expense of a month makes that month's page. An amount takes a
  comma or a point; one that cannot be read is said beside the field, and
  nothing is added.

- With "Settlement" on, the expense is paid by you. The space's
  administrators and the sheet's author also get a field "Paid by", which
  starts with their own `@login`: type another `@login`, or the name of
  someone without an account (`Mama`), or leave it empty for nobody.

- An expense that could not be added stays under the form with why, and
  "Try again" and "Discard". While it is there, a link followed asks
  first: "This page has an expense that was not added. Leave the page and
  lose it?", with Leave and Stay; closing the tab asks too. "Try again"
  or "Discard" under that question closes it, and you stay on the sheet:
  follow the link again to leave. When the page also has ticked tasks not
  saved, or an expense still being added, the one question names them
  all.

- When the answer to adding an expense is lost on the way (the connection
  dropped), the expense stays under the form as "It may have been added",
  with a link to each of that month's pages to look at, and "Add again" and
  "Discard"; it is never added a second time by itself. The sheet lists
  its month's pages again, so a page the lost answer made shows up; if
  the connection is still down, the sheet and the expenses under its form
  stay as they are.

- A link followed while an expense is being added waits for it: the page
  says a change is being saved, then opens the page you asked for once it
  is saved, or stays on the sheet and shows why when it could not be. A
  button "Leave without waiting" leaves at once. Closing the tab in the
  meantime asks first.
