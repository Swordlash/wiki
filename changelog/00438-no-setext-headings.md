---
pr: 438
title: Headings are written with # only, never with a line of - or = under them
---

## Bug fixes

- A list started under a paragraph no longer shows the paragraph's line as
  a heading for a moment. While `-` was typed and its space not yet, the
  line above it was read as a heading, in the preview and in the editor;
  in a presentation it even opened a slide, gone again with the space:

  ```markdown
  Things to bring:
  - a pen
  ```

## Other changes

- A line of text with a line of `-` or `=` under it is no longer a heading,
  on the page, in the editor, in a presentation's slides, in the contents
  and in the exports. Three dashes or more under a paragraph are a rule
  after it; one or two dashes, and any number of `=`, are the paragraph's
  text:

  ```markdown
  Results
  ---

  Totals
  ===
  ```

  shows "Results" and a rule under it, then the paragraph "Totals" with
  `===` on its second line.
- A page that wrote a heading this way shows that line as text now. Write
  the heading with `#` signs, one for each level, as every other heading of
  the wiki is written:

  ```markdown
  ## Results
  ```
