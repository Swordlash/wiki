---
pr: 411
title: Budgets, sheets of expenses by week, month and year
---

## New features

- "New page" offers a new kind of page, Budget, with two templates:
  "Budget" and "Budget with settlement". A budget's page is a sheet. Its
  settings are a short list in its own text, which you change in the
  editor:

  ```markdown
  {.budget}
  - Currency: PLN
  - Settlement: on
  - Categories:
    - home
    - transport
    - food (was groceries)
  ```

  Write the currency's code after "Currency:". With "Settlement" on, the
  sheet shows who paid each expense. A renamed category keeps its old name
  in brackets, so expenses written under the old name count under the new
  one.

- A month's expenses are on a page under the sheet titled with the month,
  such as `2026-12`, in a table. For now you add an expense by editing
  that page and writing one more row:

  ```markdown
  | Day | Category | Amount | Paid by | Note |
  |---|---|--:|---|---|
  | 2026-12-01 | home | 2100.00 | @ania | Rent |
  | 2026-12-02 | food | 42,50 |  | Market, **fresh** |
  ```

  The day can also be just its number (`2`), and an amount can have a
  comma or a point and the currency's code (`42,50 PLN`).

- The sheet shows the expenses of this week, this month or this year,
  sorted by date or by category, and a summary per category or per day,
  week or month, with the total. For the sheet above, the month shows
  "home 2100.00 PLN, food 42.50 PLN, Total 2142.50 PLN". A row it cannot
  read, such as a day of another month, is listed under "Not counted"
  with why and a link to its page, and so is a page that has no table of
  expenses. If two pages have the same month, both are read and the sheet
  says so. A note is shown with its emphasis and its links to other
  sites; anything else in it, such as a link to a wiki page or an image,
  is shown as text, and the month's page has it whole.

- Budgets are a built-in plugin. You can turn it off in Settings, under
  "Plugins", and the administrator can turn it off for the whole wiki.
  While it is off, "New page" does not offer budgets, and a sheet's page
  shows only its text, as a document does.
