#!/bin/sh
# Copy the config to the sandbox, then byte-compile it and run the
# smoke test. Usage: check.sh [DIR]
set -eu
here=$(cd "$(dirname "$0")" && pwd)
dir=$("$here/sandbox.sh" "$@")
"$here/compile.sh" "$dir"
"$here/smoke.sh" "$dir"
