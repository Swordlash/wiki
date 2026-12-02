---
pr: 415
title: Correct or delete an expense from a budget's sheet
---

## New features

- Each expense in a budget's list has "Edit" and "Delete", for everyone
  who may edit the page. "Edit" puts a form in the row's place, with the
  expense's day, category, amount and note filled in; change what is
  wrong and press "Save", or "Cancel" to leave it as it was. For example,
  the rent written as 2100.00 on 1 December, with the amount changed to

  ```text
  Amount: 2000
  ```

  shows as "Changing…" under the add form, and a moment later the row in
  the list and the sums say 2000.00. On December's page only the cells
  you changed are written again; the row's other cells keep their text
  as it was, formatting included, and no other line changes:

  ```markdown
  | 2026-12-01 | home | 2000.00 | @ania | Rent for **December** |
  ```

  Who paid stays as it was; the space's administrators and the sheet's
  author also get "Paid by" in the form, to change it. The day must stay
  in the expense's month: to move an expense to another month, delete it
  and add it again.

- "Delete" asks in the row, "Delete this expense?", with "Delete" and
  "Cancel". The expense shows as "Deleting…" until its month's page is
  read again without it. A delete is not undone from the sheet; the
  page's history has the version before it.

- A correction or a delete is made on the month's page as you saw it, or
  not at all. If anything on that page changed in between (someone added
  an expense there, or changed one), or the sheet's settings did,
  nothing is written, and the expense shows "Not changed: This expense's
  page changed since you saw it." with "Discard". The sheet reads the
  page again; open the expense again to change it. So two equal rows
  stay two expenses, and two people who each delete the first of them
  delete one row, not both.

- A form you have open closes when the sheet reads its page again and
  finds it changed, and says why: "This expense was changed or deleted
  since you saw it." when the row is gone, "This expense's page changed
  since you saw it. Open the expense again to change it." when the row
  is still there, and "This expense's page is no longer this month's
  page." when the page was renamed or moved away. An expense you add
  yourself to the same month changes its page too, so save an open
  correction before you add.

- While an expense is being added to a month's page, or a correction or
  a delete of it is under way, or was refused and is still shown, the
  rows of that page have no "Edit" or "Delete": each one waits for the
  page to be read again.

- When the answer to a correction or a delete is lost on the way, it
  shows "It may have been changed" or "It may have been deleted", with a
  link to the month's page and "Discard". It is never sent again: look at
  the page and correct it there if needed.

- A link followed while a correction or a delete is under way waits for
  it, as for an expense added, and one followed while one is refused asks
  first: "This page has a change to its expenses that was not saved.
  Leave the page and lose it?"
