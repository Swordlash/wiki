---
pr: 428
title: The preview of a presentation follows the cursor from slide to slide
---

## Bug fixes

- When the cursor goes to another slide, the preview beside a
  presentation's text shows that slide from its top, whether it shows that
  slide alone or the whole deck, and so does the preview in a window of
  its own. The same happens when the editor turns from the whole deck to
  one slide or back, and when the preview beside the text is opened after
  the cursor moved. Near the end of the deck, the preview scrolls as far
  as it can. Before, the preview beside the slides could stay scrolled as
  far down as the notes of the slide before, showing only the foot of the
  new slide, and the whole deck did not follow the cursor at all.
- In a presentation edited slide by slide, Undo Selection (Ctrl+U) after
  an arrow key and a quick click in a slide's text first takes the cursor
  back to where the arrow key left it, then to where it was before.
  Before, it went back past both at once.
