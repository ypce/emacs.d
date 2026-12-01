#!/bin/sh
# Smoke test in the sandbox (see smoke.el). Opens a frame for a few
# seconds. Prints the failures and the count; exit 1 if a check failed.
# Usage: smoke.sh [DIR]
set -u
dir=${1:-${TMPDIR:-/tmp}/emacs-sandbox}
rm -f "$dir"/.emacs.desktop* "$dir/smoke.log"
emacs --init-directory="$dir" -l "$(cd "$(dirname "$0")" && pwd)/smoke.el" 2>/dev/null &
pid=$!
# Watchdog: a prompt in the sandbox must not leave a frame open.
( sleep 90; kill "$pid" 2>/dev/null ) &
dog=$!
wait "$pid"
status=$?
kill "$dog" 2>/dev/null
grep -v '^ok' "$dir/smoke.log" || { echo "no smoke.log"; exit 1; }
grep -c '^ok' "$dir/smoke.log" | sed 's/$/ passed/'
exit "$status"
