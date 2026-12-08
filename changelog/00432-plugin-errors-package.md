---
pr: 432
title: The errors of formulas and diagrams move into a package of their own
technical: true
---

## Other changes

- The code of the plugin "Errors of formulas and diagrams" (it marks in
  the editor's text the formulas, Mermaid diagrams and TikZ pictures that
  cannot be drawn, with the reason) moves from the application into a
  package of its own, `wiki-plugin-errors`, with its tests. Like the
  budget and the calendar, the plugin now builds against the plugins'
  interface alone, so the compiler keeps it from the application's
  inside. Nothing changes on the wiki's pages.
