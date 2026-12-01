;;; vp-pomodoro.el --- Pomodoro in the sidebar footer -*- lexical-binding: t; -*-
;;; Commentary:
;; A focus ends in the over state; a click starts the break. A break
;; ends the pomodoro. A click on the footer segment goes on (see
;; `vp/pomodoro').
;;; Code:

(require 'vp-sidebar)

(defvar vp/pomodoro-minutes '((focus . 25) (break . 5))
  "Minutes of a pomodoro focus and of the break after it.")

(defface vp/pomodoro-focus '((t :inherit vp/sidebar-claude))
  "Face whose foreground is the color of a running focus."
  :group 'convenience)

(defface vp/pomodoro-break '((t :inherit font-lock-keyword-face))
  "Face whose foreground is the color of a running break."
  :group 'convenience)

(defvar vp/pomodoro--state nil
  "The running phase as (PHASE . END), or nil.
PHASE is focus or break until the float time END, or over: the focus
is over, and the break waits for a click.")

(defvar vp/pomodoro--timer nil
  "Timer that shows the minutes left and ends a phase.")

(defun vp/pomodoro--set (phase)
  "Go to PHASE (see `vp/pomodoro--state'), or stop if PHASE is nil."
  (when vp/pomodoro--timer
    (cancel-timer vp/pomodoro--timer)
    (setq vp/pomodoro--timer nil))
  (let ((minutes (alist-get phase vp/pomodoro-minutes)))
    (setq vp/pomodoro--state
          (and phase (cons phase (and minutes (+ (float-time) (* 60 minutes))))))
    (when minutes
      (setq vp/pomodoro--timer (run-with-timer 60 60 #'vp/pomodoro--tick))))
  (when (eq phase 'over)
    (vp/sidebar-tick-start))
  (force-mode-line-update t))

(defun vp/pomodoro--tick ()
  "Show the minutes left; at the end of a phase, notify and go on."
  (pcase-let ((`(,phase . ,end) vp/pomodoro--state))
    (if (> (- end (float-time)) 1)
        (force-mode-line-update t)
      (ns-do-applescript
       (format "display notification %S with title \"Pomodoro\""
               (if (eq phase 'focus) "Take a break." "Back to work.")))
      (vp/pomodoro--set (and (eq phase 'focus) 'over)))))

(defun vp/pomodoro ()
  "Start a pomodoro focus; after a focus, start the break.
Stop the pomodoro while a phase runs."
  (interactive)
  (vp/pomodoro--set (pcase (car vp/pomodoro--state)
                      ('nil 'focus)
                      ('over 'break))))

(defun vp/pomodoro--over-p ()
  "Non-nil while the break waits for a click: the footer animates."
  (eq (car vp/pomodoro--state) 'over))

(defvar-keymap vp/pomodoro--map
  "<mode-line> <mouse-1>" #'vp/pomodoro)

(defun vp/pomodoro-footer ()
  "Sidebar footer segment: the pomodoro.
A dim timer when off. While a phase runs, an hourglass whose sand
runs out with the phase, and the minutes left. They go from the muted
color of the phase to the rainbow as the phase runs out. After a
focus, a rainbow that runs, as on a buffer that waits. Hover colors
it; `mode-line-highlight' would draw a border."
  (propertize
   (pcase-let ((`(,phase . ,end) vp/pomodoro--state))
     (concat
      " "
      (pcase phase
        ('nil (nerd-icons-mdicon "nf-md-timer_outline" :face 'vp/sidebar-dim))
        ('over (concat (nerd-icons-mdicon "nf-md-party_popper"
                                          :face `(:foreground ,(vp/sidebar-rainbow-color 1)))
                       (vp/sidebar-painted " break" #'vp/sidebar-rainbow-face)))
        (_ (let* ((left (- end (float-time)))
                  (done (min 1 (max 0 (- 1 (/ left 60 (alist-get phase vp/pomodoro-minutes))))))
                  ;; The phase color, half way to dim.
                  (base (color-blend
                         (color-name-to-rgb (face-foreground (if (eq phase 'focus)
                                                                 'vp/pomodoro-focus
                                                               'vp/pomodoro-break)
                                                             nil t))
                         (color-name-to-rgb (face-foreground 'vp/sidebar-dim nil t))
                         0.5))
                  (color (lambda (step)
                           (apply #'color-rgb-to-hex
                                  `(,@(color-blend (color-name-to-rgb
                                                    (vp/sidebar-rainbow-color step))
                                                   base done)
                                    2)))))
             (concat (nerd-icons-mdicon (aref ["nf-md-timer_sand_full"
                                               "nf-md-timer_sand"
                                               "nf-md-timer_sand_empty"]
                                              (min 2 (floor (* 3 done))))
                                        :face `(:foreground ,(funcall color 1)))
                     (vp/sidebar-painted (format " %dm" (ceiling left 60))
                                         (lambda (i _)
                                           `(:foreground ,(funcall color (- i)))))))))
      " "))
   'mouse-face (vp/sidebar-hover-face)
   'help-echo (pcase (car vp/pomodoro--state)
                ('nil "mouse-1: start a pomodoro")
                ('over "mouse-1: start the break")
                (_ "mouse-1: stop the pomodoro"))
   'keymap vp/pomodoro--map))

;; Last: after the Claude cost.
(add-hook 'vp/sidebar-footer-functions #'vp/pomodoro-footer 90)
(add-hook 'vp/sidebar-footer-animate-functions #'vp/pomodoro--over-p)

(provide 'vp-pomodoro)
;;; vp-pomodoro.el ends here
