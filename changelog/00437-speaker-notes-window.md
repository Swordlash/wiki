---
pr: 437
title: The speaker's notes in a window of their own, to read on another screen
---

## New features

- "Present" has a new button, "Notes window". It opens the speaker's
  notes in a small window of their own, which you can move to your
  laptop's screen while the slides fill the projector. The window shows
  the number of the slide being presented, its title and its notes
  ("No notes for this slide" where there are none), with buttons to the
  step before and the step after. For a slide written as

  ```markdown
  ## Plan

  - first
  - second

  [[!notes]]
  Start with the second point; it is the one they asked about.
  [[/notes]]
  ```

  the notes window shows the slide's number out of the deck's, its title
  "Plan" and the sentence of the notes, large enough to read from a step away, while the projector
  shows only the list.

  The two windows move together. When the slides move on, the notes
  follow; and the arrows, Space, PageUp, PageDown, Home and End pressed
  in the notes window move the slides, so you can keep your eyes on your
  notes. A link in the notes opens in a new tab, so the window stays on
  the notes. Clicking "Notes window" again brings the window forward. When
  you close "Present", the notes window says "The presentation was
  closed" and keeps the last notes; open "Present" again and it follows
  again.

  The notes window reads the page itself, as "Present" does, so it works
  in an encrypted space too, with your key.

- The "Notes" button in "Present" is now called "Notes under the slide",
  which is what it does: it shows the notes below the slide, in the same
  window. The key **n** does the same, as before.
