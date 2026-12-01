#!/bin/sh
# Measure GUI startup in the sandbox. Usage: startup.sh [DIR] [RUNS]
# Each run opens a frame for about a second, then quits.
# Columns: init = emacs-init-time, idle = time to the first idle moment.
set -eu
dir=${1:-${TMPDIR:-/tmp}/emacs-sandbox}
runs=${2:-5}   # plus one warm-up run, not counted
out="$dir/startup.log"
: > "$out"
i=0
while [ "$i" -le "$runs" ]; do
  rm -f "$dir"/.emacs.desktop*
  emacs --init-directory="$dir" --eval "
(add-hook 'emacs-startup-hook
  (lambda ()
    (run-with-idle-timer 0 nil
      (lambda ()
        (append-to-file
          (format \"init %.3f  idle %.3f  gcs %d  gc-time %.3f  features %d\n\"
                  (float-time (time-subtract after-init-time before-init-time))
                  (float-time (time-subtract nil before-init-time))
                  gcs-done gc-elapsed (length features))
          nil \"$out\")
        (with-current-buffer (messages-buffer)
          (write-region nil nil \"$dir/messages.log\"))
        (when (get-buffer \"*Warnings*\")
          (with-current-buffer \"*Warnings*\"
            (write-region nil nil \"$dir/warnings.log\")))
        (kill-emacs)))))"
  i=$((i + 1))
done
cat "$out"
awk 'NR>1 {n++; i+=$2; d+=$4; g+=$6} END {printf "mean of %d (first run dropped): init %.3f  idle %.3f  gcs %.1f\n", n, i/n, d/n, g/n}' "$out"
