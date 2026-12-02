---
pr: 419
title: The budget's code moves into a package of its own
technical: true
---

## Other changes

- The code that reads and writes a budget's sheet, adds up its sums and
  runs its reads and writes moves from the wiki's core and application
  into a package of its own, `wiki-plugin-budget`, with its tests. It is
  the first step of putting each plugin in a package of its own.
  Nothing changes on the wiki's pages.
