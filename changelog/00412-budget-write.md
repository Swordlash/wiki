---
pr: 412
title: A plugin's page can ask the wiki to write a page under it
technical: true
---

## Other changes

- The third part of budgets (#399): a plugin that brings a kind of page
  can ask the wiki to write a page directly under a page of that kind,
  such as a month's page under a budget sheet. The wiki chooses the space
  and the parent, checks when the write runs that the sheet is still of
  the plugin's kind, makes the page when it is not there yet, and keeps
  the reader's draft of a page it saves. When someone else saved the page
  in the meantime, the wiki reads it again and tries up to three times.
  In an encrypted space the page is sealed in the browser as usual. The
  plugin is also told the reader's login and name, and whether the
  reader administers the space. Nothing uses this on the wiki's pages
  yet: the budget's form to add an expense comes next.
