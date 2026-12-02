---
pr: 420
title: The cursor stays where you type while a page is busy
---

## Bug fixes

- Typing in the middle of a text while the page was still busy drawing
  sent the cursor to the end of the field, and the next letters you typed
  went there instead of where you were. The cursor now stays where you
  type. Only letters typed faster than the busy page can take them can
  still move it.
