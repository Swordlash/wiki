---
pr: 426
title: The plugins' interface moves into a package of its own
technical: true
---

## Other changes

- What a plugin may give the wiki and ask of it, the plugins' interface,
  moves from the application into a package of its own,
  `wiki-plugin-api`, so that a plugin's own package can build on it
  without the rest of the application. The check of the plugins' imports
  now covers that package too, and reads a few more ways of writing a
  dependency or an import. Nothing changes on the wiki's pages.
