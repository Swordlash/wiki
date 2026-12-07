---
pr: 427
title: A presentation embedded in a page is read once for each change
---

## Bug fixes

- A presentation embedded in a page could be read from the server twice
  when what the page shows changed twice in quick succession. The two
  answers could come back in either order, and the embed could then show
  the older version of the presentation. Now the embed reads the
  presentation once for each change, and shows that read's answer.
