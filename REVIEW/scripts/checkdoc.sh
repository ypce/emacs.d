#!/bin/sh
# Run checkdoc on the config's own Lisp files. Usage: checkdoc.sh [DIR]
set -eu
dir=${1:-${TMPDIR:-/tmp}/emacs-sandbox}
cd "$dir"
emacs --batch --eval "
(progn
  (require 'checkdoc)
  (dolist (f '(\"early-init.el\" \"init.el\" \"lisp/vp-sidebar.el\" \"lisp/vp-pomodoro.el\"
               \"lisp/vp-claude.el\"))
    (checkdoc-file f)))" 2>&1
