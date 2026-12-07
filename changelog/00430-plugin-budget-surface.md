---
pr: 430
title: The budget's sheet moves into the budget plugin's own package
technical: true
---

## Other changes

- The code that draws a budget's sheet (the expenses, the summary, the
  form to add an expense) moves from the application into the package of
  the plugin "budget", beside the budget's format, sums and machine. The
  whole plugin now builds against the plugins' interface alone, so the
  compiler keeps it from the application's inside. Nothing changes on the
  wiki's pages.
