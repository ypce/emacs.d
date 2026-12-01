#!/bin/sh
# Byte-compile every config file in the sandbox; print the warnings.
# The .elc files go to DIR/elc, so the sandbox still loads the sources.
# Usage: compile.sh [DIR]
set -eu
dir=${1:-${TMPDIR:-/tmp}/emacs-sandbox}
mkdir -p "$dir/elc"
cd "$dir"
emacs --batch --init-directory="$dir" --eval "
(progn
  (package-activate-all)
  (add-to-list 'load-path (expand-file-name \"lisp\" user-emacs-directory))
  (setq byte-compile-dest-file-function
        (lambda (f) (expand-file-name (concat (file-name-nondirectory f) \"c\")
                                      (expand-file-name \"elc\" user-emacs-directory))))
  (dolist (f '(\"early-init.el\" \"init.el\" \"lisp/vp-sidebar.el\" \"lisp/vp-pomodoro.el\"
               \"lisp/vp-claude.el\" \"themes/dracula-pro-pro-theme.el\"))
    (byte-compile-file f)))" 2>&1 | grep -v '^Wrote ' || true
