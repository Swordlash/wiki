---
pr: 414
title: Characters typed while a page is busy are no longer lost
---

## Bug fixes

- Text typed into a field while the page was still busy drawing could lose
  characters, or go back to what it said before. Typing a search or a comment
  quickly, right after a page opened, could leave "meetng" for

  ```text
  meeting
  ```

  The field now keeps what you typed. When this happens while you type in
  the middle of a text, the cursor can still jump to the end of the field.
