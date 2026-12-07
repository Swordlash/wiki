---
pr: 429
title: The compiler keeps the host's half of the plugins' interface from plugins
technical: true
---

## Other changes

- The parts of the plugins' interface that only the wiki itself may use
  (making a link, a reference to a page, an open chat of the assistant)
  move into a library of their own, `wiki-plugin-api:host`. A plugin's
  package does not depend on it, so the compiler refuses a plugin that
  imports them, and the check of the packages refuses a plugin package
  that lists it. Nothing changes on the wiki's pages.
