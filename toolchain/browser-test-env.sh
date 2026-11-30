# Sourced by the test wrappers, which own and remove browser_test_dir. Each
# suite gets its own storage file even when Cabal runs suites concurrently.
browser_test_tools=$(CDPATH= cd "$(dirname "$0")" && pwd)
NODE_OPTIONS="${NODE_OPTIONS:+$NODE_OPTIONS }--experimental-webstorage --localstorage-file=\"$browser_test_dir/local\" --require=\"$browser_test_tools/browser-test-globals.cjs\""
export NODE_OPTIONS
# The page is drawn in DejaVu Sans, as on GitHub's runners, when this machine
# has it (toolchain/test-fonts.conf): a layout that depends on the width of
# the font fails here as it would in CI.
if command -v fc-list >/dev/null 2>&1 && fc-list "DejaVu Sans" family | grep -q .; then
  FONTCONFIG_FILE="$browser_test_tools/test-fonts.conf"
  export FONTCONFIG_FILE
fi
