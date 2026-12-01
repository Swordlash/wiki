---
pr: 410
title: The written format of budgets, read and written in wiki-core
technical: true
---

## Other changes

- The first part of budgets (#399): the code that reads a budget sheet's
  settings from its `{.budget}` list, reads a month's expenses from the
  table on the month's page, and adds one expense to that table, or makes
  the table on a page that has none. An expense that cannot be read is
  kept as it is written, and an addition that would change anything but
  its own line is refused. Amounts are read with a comma or a point,
  groups of thousands and a sign, and written as `-1234.50`. Nothing of
  this is on the wiki's pages yet.
