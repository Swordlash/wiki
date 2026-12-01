---
pr: 0
title: Characters typed while a page is busy are no longer lost
---

## Bug fixes

- Text typed into a field while the page was still busy drawing could lose
  characters, or go back to what it said before. Typing a search or a comment
  quickly, right after a page opened, could leave "meetng" for

  ```text
  meeting
  ```

  The field now keeps what you typed. For a moment it can still show the
  older text before your typing comes back.
