---
pr: 416
title: The deploy and the toolchain's bootstrap always say why they stopped
technical: true
---

## Bug fixes

- `npm run deploy-local` could stop right after "installing or checking GHC
  and cabal" with nothing more on the screen. A stop of the deploy or of the
  toolchain's bootstrap now always names its step, its status and its log. A
  failure that no step expected ends with one line, for example:

  ```text
  bootstrap: stopped while writing the environment file /home/me/.wiki-toolchain/env (status 1) without saying why; the end of its log, /home/me/.wiki-toolchain/bootstrap.log, may say more
  ```

  and when the bootstrap fails, the deploy's last line is:

  ```text
  deploy-local: installing GHC and cabal failed: toolchain/bootstrap.sh maker ended with status 1; the lines above say why, and its log, if it got as far as writing one, is /home/me/.wiki-toolchain/bootstrap.log
  ```

- cabal no longer reads a `cabal.project` above the toolchain's directory
  (a deploy's `--prefix` inside the checkout), whose git packages it tried
  to clone from GitHub: behind a proxy that refused GitHub, that was the
  silent stop.

## Other changes

- A download that fails adds one sentence: a proxy or a firewall may be in
  the way, and curl and git read `https_proxy`, `http_proxy` and
  `ALL_PROXY`.
