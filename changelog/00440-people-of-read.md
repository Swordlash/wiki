---
pr: 440
title: Names mentioned in a space just encrypted are no longer sent to the server
technical: false
---

## Bug fixes

- When a page, its comments, an embedded presentation or the editor's
  preview mentioned someone (`@editor`), and the page's space had been
  encrypted after you opened the view, the names could be sent to the
  server to be looked up, although the server must not read anything of
  an encrypted page. They are now looked up among the space's readers in
  your browser, as for any page of an encrypted space, and a name that
  is not among them is shown as it is written.
