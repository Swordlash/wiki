---
pr: 441
title: Signing out while the preview looks up a name sends that name nowhere
technical: false
---

## Bug fixes

- When you mentioned someone in a draft (`@editor`) and signed out, or
  signed in as someone else, while the preview was still checking the
  page, the name could still be sent to the server to be looked up once
  the check answered. Now nothing is sent: the preview looks the names
  up again for whoever is signed in by then.
