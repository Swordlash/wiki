---
pr: 425
title: DOMPurify 3.5.1
technical: true
---

## Other changes

- The library that cleans the HTML of diagrams and formulas before it is
  shown, DOMPurify, goes from 3.4.17 to 3.5.1. The release closes a way
  around one of its options, which the wiki does not use; the check of the
  page's JavaScript dependencies (`npm audit`) refuses the older version.
