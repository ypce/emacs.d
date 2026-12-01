#!/bin/sh
# Copy the config to a sandbox for tests. Usage: sandbox.sh [DIR]
# The copy has no desktop file, so no session restores. The package
# quickstart keeps its absolute paths: the sandbox reads package code
# from ~/.emacs.d/elpa and never writes there. The copied eln-cache
# matches those paths, so nothing recompiles.
set -eu
src=$(cd "$(dirname "$0")/../.." && pwd)
dst=${1:-${TMPDIR:-/tmp}/emacs-sandbox}
mkdir -p "$dst"
rsync -a --delete \
  --include package-quickstart.elc --include "elpa/***" \
  --exclude .git --exclude REVIEW --exclude ".emacs.desktop*" \
  --exclude backup --exclude auto-save-list --exclude "*.elc" --exclude "*.log" --exclude /elc --exclude /smoke \
  "$src/" "$dst/" >&2
echo "$dst"
