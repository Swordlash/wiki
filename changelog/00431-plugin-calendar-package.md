---
pr: 431
title: The calendar moves into a package of its own
technical: true
---

## Other changes

- The code of the plugin "calendar" (a calendar's page with its month and
  its list of days, the start page's "Today", the reader's calendars in
  the settings) moves from the application into a package of its own,
  `wiki-plugin-calendar`, with its tests. Like the budget, the whole
  plugin now builds against the plugins' interface alone, so the compiler
  keeps it from the application's inside. Nothing changes on the wiki's
  pages.
