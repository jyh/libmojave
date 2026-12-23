#!/bin/bash
# no_skip.sh COMMAND [ARGS]: run a test command, show its output, and fail
# when it fails or when a test in it was skipped.
#
# A test that needs a TCP socket or a pseudo-terminal prints one SKIP line
# where the environment refuses one, and the suite still passes
# (test/skip_filter.ml). Someone building in a sandbox wants that. CI does not:
# nothing refuses these there, so a SKIP line means that a test stopped
# running, and nothing else would say so.
#
# `dune build` runs the tests too, so when CI comes here after a build in the
# same profile most are done and do not run again. A test that can be skipped
# has (deps (universe)) in test/dune: that is what makes it run again, and
# print its line, under this script. Without it a skip in the build step would
# not be seen.
set -euo pipefail

if [ $# -eq 0 ]; then
  echo "usage: no_skip.sh COMMAND [ARGS]" >&2
  exit 2
fi

log=$(mktemp)
trap 'rm -f "$log"' EXIT

"$@" 2>&1 | tee "$log"

found=0
LC_ALL=C grep -a 'SKIP: ' "$log" > /dev/null || found=$?
if [ "$found" -gt 1 ]; then
  echo "no_skip.sh: grep failed ($found), so nobody knows whether a test was skipped" >&2
  exit 1
elif [ "$found" -eq 0 ]; then
  echo "no_skip.sh: skipped, so not tested here:" >&2
  LC_ALL=C grep -a 'SKIP: ' "$log" >&2
  exit 1
fi
