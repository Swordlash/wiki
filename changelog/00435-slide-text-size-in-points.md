---
pr: 435
title: Sizes of a presentation's text in points, from 8pt to 14pt
---

## New features

- The size of a presentation's text can be written in points: `8pt`,
  `9pt`, `10pt`, `11pt`, `12pt` or `14pt`, wherever `small`, `normal`
  and `large` can be written. Three sizes are new: `8pt` is smaller
  than `small`, `10pt` is between `small` and `normal`, and `14pt` is
  larger than `large`. For a whole deck whose text is a little smaller
  than the usual size:

  ```markdown
  [[!style]]{size=10pt}
  ```

  And for one slide with a long list, while the other slides keep the
  deck's size:

  ```markdown
  ## Plan {size=8pt}
  ```

  A box takes them too, `[[!div]]{size=14pt}`. `small`, `normal` and
  `large` stay, and are the same as `9pt`, `11pt` and `12pt`. A size in
  points is shown that many elevenths of the usual size, in "Present",
  in the editor's preview and in print, and the Beamer PDF export uses
  the same size in points. The size is written in lower case, with no
  space before `pt`; the editor marks anything else, such as `10PT` or
  `13pt`, in yellow, and lists the sizes it takes.

## Other changes

- For whoever runs a server from `toolchain/deploy-local.sh` with its own
  TeX Live: run the deploy with `--texlive` once more, so that it adds the
  TeX package the Beamer PDF export needs at `8pt`, `small` or `9pt`, and
  `14pt`.
