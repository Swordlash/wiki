---
pr: 0
title: A presentation embedded in a page is read once for each change
---

## Bug fixes

- A presentation embedded in a page could be read from the server twice
  when the page changed twice quickly, for example when you signed out
  just after the page was reloaded. The two answers could then come back
  in either order, and the embed could show the older version of the
  presentation. Now the embed reads the presentation once for each
  change and shows that answer.
