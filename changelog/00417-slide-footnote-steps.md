---
pr: 417
title: A slide's footnote appears with the text that refers to it
---

## New features

- On a slide shown in steps, each footnote at the slide's foot now
  appears in the same step as the text with its number, and stays.
  Before, all of a slide's footnotes appeared together at the step of
  the slide's last pause: sometimes before their text, sometimes after.
  For example, on this slide "Note one." shows from the first step and
  "Note two." from the second, with "Then this":

  ```markdown
  ## A claim

  First this.[^1]

  [[!pause]]

  Then this.[^2]

  [^1]: Note one.

  [^2]: Note two.
  ```

  The line above the footnotes appears with the first of them. A
  footnote referred to in an incremental list's item appears with that
  item, and one referred to twice on a slide appears with the earlier of
  the two. The footnotes keep their numbers and their place at the
  slide's end. A footnote referred to from another footnote's text
  appears with that footnote, if not sooner. A slide has as many steps
  as before: a pause at the end of a slide, with nothing after it but
  footnotes, still makes a last step, in which nothing new appears.
