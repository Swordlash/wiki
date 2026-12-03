---
pr: 423
title: A list right after a paragraph sits closer to it
---

## Bug fixes

- The preview beside the editor, and the preview in a window of its
  own, now space a text's blocks as the page does. Before, every gap
  between two paragraphs, lists, headings or boxes there was twice the
  page's.

## Other changes

- A list that comes right after a paragraph now sits close under it,
  rather than as far below it as the next paragraph would be. The text
  and its list read as one, and a slide has more room. For example:

  ```markdown
  We need three things:
  - a room,
  - a projector,
  - coffee.
  ```

  The same holds on a page, in the editor's previews, on a slide, in a
  comment, and inside a box, a quotation, a spoiler or a list's item;
  numbered lists and lists of tasks too. A list after a heading, two
  lists one after the other, and a paragraph after a list keep the
  spacing they had. The PDF export is as it was.
