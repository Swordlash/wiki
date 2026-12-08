---
pr: 433
title: The writing assistant moves into a package of its own
technical: true
---

## Other changes

- The code of the plugin "Writing assistant" (its buttons in the editor,
  its chat panel and its section of the settings) moves from the
  application into a package of its own, `wiki-plugin-assistant`, with its
  tests. Like the budget, the calendar and the errors of formulas and
  diagrams, the plugin now builds against the plugins' interface alone, so
  the compiler keeps it from the application's inside. The calls to the
  model providers and the keys' places stay in the application. Nothing
  changes on the wiki's pages.
