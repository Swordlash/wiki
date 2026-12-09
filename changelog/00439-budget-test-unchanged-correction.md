---
pr: 439
title: The budget's test of a correction that writes nothing, made exact
technical: true
---

## Other changes

- A test of the budget sheet failed by chance. A correction saved with
  every field unchanged writes nothing, and its answer gives the page's
  version from the moment the write ran. The test compared that version
  with the server at the moment the answer arrived. So when someone else
  changed or deleted the page in between, the test failed, though the sheet
  was right. The test now compares with the page as the write left it, and
  the case it found is kept as an example of its own. Nothing changes on
  the wiki's pages.
