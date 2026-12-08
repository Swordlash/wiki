---
pr: 434
title: Smaller or larger text on one slide, or on a part of a slide
---

## New features

- One slide of a presentation can have a size of text of its own:
  `small`, `normal` or `large` in the braces after its heading. The
  other slides keep the size of the whole deck. For a slide with a long
  list that does not quite fit, while the rest of the deck stays as it
  is:

  ```markdown
  ## Plan {size=small}
  ```

  A title slide's heading, `# Talk {size=large}`, takes one too.

- A part of a slide can have a size of its own: put it between
  `[[!div]]{size=…}` and `[[/div]]`. Any box takes a size in its
  marker's braces, so `[[!incremental]]{size=small}` shows its items one
  at a time in small text. For one sentence that should stand
  out on a slide of small text:

  ```markdown
  ## Plan {size=small}

  - many
  - short
  - points

  [[!div]]{size=large}
  The one thing to remember.
  [[/div]]
  ```

  A size is the same wherever it is written: `normal` inside a small
  slide is the deck's usual normal size, not a size relative to the
  slide. Both show the same on the page, in "Present", in the editor's
  preview and its own window, in a presentation shown inside another
  page and in print, and the editor's mark of whether a slide fits
  follows. The Beamer PDF export sets the slide's or the part's text in
  the same size (9pt, 11pt or 12pt); a slide's title there keeps the
  deck's size. A size is written in lower case in the heading's own
  braces or the marker's own, not on a line of its own before them. The
  editor marks a size it does not know, such as `size=huge` or
  `size=Small`, in yellow, and nothing changes. On a document page both
  do nothing.
