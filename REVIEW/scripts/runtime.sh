#!/bin/sh
# Measure the cost of the sidebar's timer functions in the sandbox:
# first as the config loads them (source), then byte-compiled.
# Opens a frame, shows the sidebar, prints milliseconds per call.
# Usage: runtime.sh [DIR]
set -eu
dir=${1:-${TMPDIR:-/tmp}/emacs-sandbox}
out="$dir/runtime.log"
mkdir -p "$dir/elc"
rm -f "$dir"/.emacs.desktop* "$out"
emacs --init-directory="$dir" --eval "
(run-with-idle-timer 0.5 nil
  (lambda ()
    (unwind-protect
        (condition-case err
            (let ((byte-compile-dest-file-function
                   (lambda (f) (expand-file-name (concat (file-name-nondirectory f) \"c\")
                                                 (expand-file-name \"elc\" user-emacs-directory))))
                  (measure
                   (lambda (label)
                     (dolist (row '((\"hue tick (5 per s, always)\"
                                     (progn (set-cursor-color (vp/sidebar--focus-color 0.7))
                                            (with-current-buffer vp/sidebar-name
                                              (vp/sidebar--bar-frame))))
                                    (\"animation tick (6.7 per s, busy)\"
                                     (with-current-buffer vp/sidebar-name (vp/sidebar--animate)))
                                    (\"full redraw (per buffer change)\"
                                     (vp/sidebar--update t))
                                    (\"hue tick and its redisplay\"
                                     (progn (with-current-buffer vp/sidebar-name
                                              (vp/sidebar--bar-frame))
                                            (redisplay t)))))
                       (garbage-collect)
                       (let ((r (eval (list 'benchmark-run 300 (cadr row)) t)))
                         (append-to-file
                          (format \"%-9s %-34s %.3f ms  (%d GCs)\n\" label (car row)
                                  (* 1000 (/ (car r) 300)) (cadr r))
                          nil \"$out\"))))))
              (find-file (expand-file-name \"init.el\" user-emacs-directory))
              (find-file (expand-file-name \"early-init.el\" user-emacs-directory))
              (vp/sidebar-toggle)
              (redisplay)
              (funcall measure \"source\")
              (byte-compile-file (expand-file-name \"lisp/vp-sidebar.el\" user-emacs-directory))
              (load (expand-file-name \"elc/vp-sidebar.elc\" user-emacs-directory))
              (funcall measure \"compiled\"))
          (error (append-to-file (format \"error: %S\n\" err) nil \"$out\")))
      (kill-emacs))))" 2>/dev/null &
pid=$!
# Watchdog: a prompt in the sandbox must not leave a frame open.
( sleep 90; kill "$pid" 2>/dev/null ) &
dog=$!
wait "$pid" 2>/dev/null || true
kill "$dog" 2>/dev/null || true
cat "$out"
