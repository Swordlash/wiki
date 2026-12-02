---
pr: 424
title: The cursor and selection in a slide's text; a preview that kept resizing
---

## Bug fixes

- In a presentation edited slide by slide, a click in a slide's text shows
  the cursor where you clicked, and what you type goes there. Before, the
  cursor was not drawn until you pressed an arrow key, and a click in
  another slide's text could leave the cursor at that slide's start.
- In a slide's text, a double click selects the word, and a selection
  dragged with the mouse stays drawn while you drag and ends where you let
  go. Before, the selection disappeared and came back as you dragged.
- The preview beside a presentation's slides no longer jumps between two
  sizes for ever when a slide with its notes is just as tall as the
  preview.
- When the cursor goes to another slide, the preview beside a
  presentation's text shows that slide from its top, whether it shows that
  slide alone or the whole deck, and so does the preview in a window of
  its own when it shows one slide. Before, the preview beside the slides
  could stay scrolled as far down as the notes of the slide before,
  showing only the foot of the new slide, and the whole deck did not
  follow the cursor at all.
