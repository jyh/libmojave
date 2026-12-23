#!/bin/bash
# no_skip.sh COMMAND [ARGS]: run a test command, show its output, and fail
# when it fails or when a test in it was skipped.
#
# A test that needs a TCP socket or a pseudo-terminal prints one SKIP line
# where the environment refuses one, and the suite still passes
# (test/skip_filter.ml). Someone building in a sandbox wants that. CI does not:
# nothing refuses these there, so a SKIP line means that a test stopped
# running, and nothing else would say so.
set -euo pipefail

if [ $# -eq 0 ]; then
  echo "usage: no_skip.sh COMMAND [ARGS]" >&2
  exit 2
fi

log=$(mktemp)
trap 'rm -f "$log"' EXIT

"$@" 2>&1 | tee "$log"

if grep -a 'SKIP: ' "$log" > /dev/null; then
  echo "no_skip.sh: skipped, so not tested here:" >&2
  grep -a 'SKIP: ' "$log" >&2
  exit 1
fi
