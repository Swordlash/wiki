---
pr: 422
title: Smaller or larger text on a presentation's slides
---

## New features

- A presentation's `[[!style]]` line takes the size of the text on its
  slides: `small`, `normal` (the size until now, and still the default
  when the line does not say) or `large`. With `small`, a slide holds
  more lines before it is cut; with `large`, a few words fill a room.
  It is the whole deck's: every slide changes together. Paste this at
  the top of a presentation:

  ```markdown
  [[!style]]{size=small}
  ```

  or beside a theme and an aspect:

  ```markdown
  [[!style]]{theme=dark aspect=4:3 size=small}
  ```

  On the page, in "Present", in the editor's preview, in the preview's
  own window and in a presentation shown inside another page,
  everything on a slide is smaller or larger together (the title, the
  text, code and listings that scroll, tables, footnotes and the
  footer), and the slide keeps its shape. The
  editor's mark of whether a slide fits follows the new size. The
  Beamer PDF export uses the same size: 9pt for `small` and 12pt for
  `large` instead of Beamer's usual 11pt, so a slide that fits on the
  page at a size fits in the PDF about as well. The editor marks a size
  it does not know, such as `size=huge`, in yellow, and the slides keep
  the normal size. The PowerPoint export keeps its own size of text.
