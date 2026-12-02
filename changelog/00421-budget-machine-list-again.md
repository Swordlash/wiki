---
pr: 421
title: A moved month page of a budget is found after a correction that changed nothing
---

## Bug fixes

- When you saved a budget's expense without changing any of its values,
  and someone had moved that month's page since the sheet was shown, the
  sheet kept the page's old address and did not look for the page again.
  A later read of the month could then fail. The sheet now lists the pages
  again in that case, as it already did after a change that was saved.
