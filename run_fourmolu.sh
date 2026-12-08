#!/bin/sh
# Format every Haskell source in the repository with fourmolu, with the
# settings in fourmolu.yaml (haskell-halogen's): in place by default, or with
# the fourmolu options given instead, as `npm run format-check` (and CI) runs
# it with `--mode check` to fail on anything it would change.
set -eu
cd "$(dirname "$0")"
[ "$#" -gt 0 ] || set -- --mode inplace
fourmolu "$@" wiki-core/src wiki-core/test wiki-core/test-html wiki-core/bench wiki-plugin-budget/src wiki-plugin-budget/test wiki-plugin-budget/test-machine wiki-plugin-calendar/src wiki-plugin-calendar/test wiki-plugin-calendar/test-machine wiki-plugin-errors/src wiki-plugin-errors/test wiki-plugin-assistant/src wiki-plugin-assistant/test wiki-api/src wiki-api/test wiki-api/test-server wiki-plugin-api/src wiki-plugin-api/host wiki-app/src wiki-app/app wiki-app/test wiki-app/contract wiki-server/src wiki-server/app wiki-server/test wiki-server/test-memory wiki-server/bench wiki-smoke/src wiki-smoke/screenshots wiki-smoke/waits wiki-smoke/demo wiki-smoke/passkeys wiki-smoke/server wiki-smoke/test maker/src maker/app maker/tui maker/test
