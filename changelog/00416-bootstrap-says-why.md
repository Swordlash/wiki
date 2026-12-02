---
pr: 416
title: The deploy and the toolchain's bootstrap always say why they stopped
technical: true
---

## Bug fixes

- `npm run deploy-local` could stop right after "installing or checking GHC
  and cabal" with nothing more on the screen. One way it did: a proxy
  refused GitHub, and the toolchain was under a directory that holds a
  `cabal.project`. cabal no longer reads such a project there, and a
  bootstrap or a deploy that stops now always says why: the step, its log,
  and the deploy's own last line with the command and its status.

## Other changes

- When a download fails, the message names the address and what to set
  behind a proxy or a firewall, for example:

  ```text
  bootstrap: updating cabal's package index failed; the end of /home/me/.wiki-toolchain/bootstrap.log:
  ...
  curl: (7) CONNECT tunnel failed, response 403
  bootstrap: this step downloads from hackage.haskell.org and the mirrors it names (hackage-mirror.haskell.foundation and others). If the lines above show a connection refused or failed (a proxy's 403 or 407, "CONNECT tunnel failed", "Could not resolve host", "Failed to connect", a timeout), a proxy or a firewall is in the way of this machine.
  bootstrap: behind a proxy, export its address and run this again, as https_proxy=http://proxy.example:3128 and http_proxy=http://proxy.example:3128: ...
  bootstrap: where Hackage cannot be reached but a mirror of it can, --hackage-mirror=URL takes cabal's index and packages from the mirror (toolchain/deploy-local.sh takes the same option).
  deploy-local: installing GHC and cabal failed: sh toolchain/bootstrap.sh maker ended with status 1; the lines above say why, and its log is /home/me/.wiki-toolchain/bootstrap.log
  ```

- A failure that no step expected ends with one line, such as
  `bootstrap: stopped while writing the environment file
  /home/me/.wiki-toolchain/env (status 1) without saying why; the end of
  /home/me/.wiki-toolchain/bootstrap.log may say more:`, and the end of the
  log.
