;;; vp-sidebar.el --- Buffer sidebar -*- lexical-binding: t; -*-
;;; Commentary:
;; A left side window that lists buffers as vertical tabs: one row
;; each, in the order they opened, the *scratch* notes first. A Claude
;; Code session shows the terminal title that Claude Code sets. The
;; super keys follow the rows (see `vp/sidebar-next-buffer'). Each row
;; carries its buffer in the `vp/sidebar' text property.
;; Commands look for the sidebar on the selected frame; hooks and
;; timers look on all frames.
;;; Code:

(require 'color)
(require 'nerd-icons)

(defvar ghostel-title)
(defvar system-taskbar-mode)
(declare-function system-taskbar-badge "system-taskbar")
(defvar desktop-globals-to-save)

;;; Options

(defconst vp/sidebar-name "*Sidebar*")

(defvar vp/sidebar-width 22
  "Sidebar width in columns.
A drag of its border sets it, and the desktop saves it. A long row
ends in the truncation glyph.")

(defvar vp/sidebar-hide-notes nil
  "Non-nil hides the *scratch* notes row while no window shows them.
The desktop saves it; see `vp/sidebar-toggle-notes'.")

(defvar vp/sidebar-focus-colors
  [ansi-color-green ansi-color-cyan ansi-color-blue ansi-color-magenta ansi-color-yellow]
  "Colors of the focus bar: faces or color names.
A face gives its foreground, which the theme sets. The bar goes
through the colors in `vp/sidebar-focus-period' seconds; one color
keeps it still.")

(defvar vp/sidebar-focus-lightness 0.6
  "HSL lightness of the focus bar colors.
The theme's accents are pastel, about 0.75; lower is more vivid.")

(defvar vp/sidebar-focus-period 15
  "Seconds of one round of `vp/sidebar-focus-colors'.")

(defvar vp/sidebar-cursor-hue 0.7
  "Non-nil gives the cursor the hue of the focus bar.
A number is its lightness, as `vp/sidebar-focus-lightness' is the bar's.")

(defvar vp/sidebar-footer-animate-functions nil
  "Functions that return non-nil while a footer segment animates.
The animation then runs with Emacs in the background too, as for a
buffer that waits. Call `vp/sidebar-tick-start' when one starts.")

(defconst vp/sidebar-grow [0.2 0.45 0.7 0.9 1.0]
  "Height of the focus bar at each step of its grow-in on a new row.
Each height is a part of the full height. A step is 30 ms.")

(defconst vp/sidebar-spinner ["·" "✢" "✳" "✶" "✻" "✽" "✻" "✶" "✳" "✢"]
  "Frames of the working spinner, as Claude Code draws it.")

(defconst vp/sidebar-shimmer ["#f6cbb7" "#eaa283"]
  "Colors of the shimmer peak and its edges on a working session's name.
The rest of the name is `vp/sidebar-claude'.")

(defface vp/sidebar-claude '((t :foreground "#d97757"))
  "Face for the spinner of a working Claude Code session (Claude orange)."
  :group 'convenience)

;; The theme sets the faces below.

(defface vp/sidebar-modified '((t :inherit warning))
  "Face whose foreground colors the bar of a buffer with unsaved changes.
The focus bar covers it: the mode line shows that state anyway."
  :group 'convenience)

(defface vp/sidebar-dim '((t :inherit shadow))
  "Face for the dim parts: an idle session, a footer segment that is off."
  :group 'convenience)

(defface vp/sidebar-hover '((t :inherit success))
  "Mouse face of the rows and footer buttons."
  :group 'convenience)

;;; State

(defvar vp/sidebar--order nil
  "Listed buffers in the order they opened.")

(defvar vp/sidebar--rows nil
  "Rows as last drawn: ((STATE . BUFFER)...).
STATE is what a row shows; see `vp/sidebar--row-state'.")

(defvar vp/sidebar--attention nil
  "Buffers that wait for user action while not displayed.")

(defvar vp/sidebar--timer nil
  "Timer of the pending `vp/sidebar--update'.")

(defvar vp/sidebar--ticks 0
  "Animation steps so far: the spinner frame and the shimmer position.")

(defvar vp/sidebar--tick-timer nil
  "Timer that steps the animation while a session works or a buffer waits.")

(defvar vp/sidebar--grow nil
  "Step of the grow-in in `vp/sidebar-grow', or nil when done.")

(defvar vp/sidebar--grow-timer nil)

(defvar vp/sidebar--hue-timer nil
  "Timer that changes the focus bar color.")

(defvar vp/sidebar--cursor-color nil
  "The cursor color that `vp/sidebar--hue-tick' set last.")

(defvar-local vp/sidebar--working nil
  "Non-nil while a Claude session works on a prompt.
Claude Code hooks set it; see `vp/sidebar-set-working'.")

(defvar-local vp/sidebar--activity nil
  "What a working Claude session does now, such as \"Edit init.el\".")

;; Local to the sidebar buffer.

(defvar-local vp/sidebar--bar nil
  "Overlay that shows the focus bar on the row at point.")

(defvar-local vp/sidebar--ghost nil
  "Overlay of the focus bar that fades out on the row it left.")

(defvar-local vp/sidebar--marked nil
  "Buffer of the row that the focus bar marks.")

(defvar-local vp/sidebar--font-width nil
  "Width in pixels of the sidebar's default font at the last draw.")

(defvar-local vp/sidebar--font nil
  "The frame's default font at the last `vp/sidebar--font-check'.")

;;; Helpers

(defmacro vp/sidebar--cancel (timer)
  "Cancel the timer in the variable TIMER, and set TIMER to nil."
  `(when ,timer
     (cancel-timer ,timer)
     (setq ,timer nil)))

(defun vp/sidebar--hex (rgb)
  "RGB, a list of three 0-1 values, as #RRGGBB."
  (apply #'color-rgb-to-hex (append rgb '(2))))

;;; Model

(defun vp/sidebar--notes-p (buf)
  "Non-nil if BUF is the *scratch* notes."
  (with-current-buffer buf (bound-and-true-p remember-notes-mode)))

(defun vp/sidebar--session-p (buf)
  "Non-nil if BUF is a Claude Code session."
  (string-prefix-p "*claude-code[" (buffer-name buf)))

(defun vp/sidebar--listed-p (buf)
  "Non-nil if BUF gets a row.
Internal buffers stay out; terminals (Claude Code too), eshells and
file buffers with a starred name (the *scratch* notes) stay in,
unless `vp/sidebar-hide-notes'."
  (let ((name (buffer-name buf)))
    (not (or (string-prefix-p " " name)
             (and vp/sidebar-hide-notes
                  (vp/sidebar--notes-p buf)
                  (not (get-buffer-window buf t)))
             (and (string-prefix-p "*" name)
                  (not (buffer-file-name buf))
                  (not (provided-mode-derived-p
                        (buffer-local-value 'major-mode buf)
                        '(ghostel-mode eshell-mode))))))))

(defun vp/sidebar--row-label (buf)
  "Label of BUF: a session's activity or terminal title, else its name.
Claude Code sets the title from the first request; /rename changes it.
A newline would split the row, so it becomes a space."
  (string-replace
   "\n" " "
   (or (and (vp/sidebar--session-p buf)
            (seq-find (lambda (s) (length> s 0))
                      (list (buffer-local-value 'vp/sidebar--activity buf)
                            (buffer-local-value 'ghostel-title buf))))
       ;; *claude-code[proj:x]* -> proj:x, *eshell*<2> -> eshell<2>
       (replace-regexp-in-string
        "\\`\\*\\(?:claude-code\\[\\(.*\\)\\]\\|\\(.*?\\)\\)\\*\\(<[0-9]+>\\)?\\'"
        "\\1\\2\\3" (buffer-name buf)))))

(defun vp/sidebar-working-p (buf)
  "Non-nil if BUF, a Claude session, works on a prompt.
A dead claude process runs no Stop hook, so it counts as idle."
  (and (buffer-local-value 'vp/sidebar--working buf)
       (process-live-p (get-buffer-process buf))))

(defun vp/sidebar--row-state (buf)
  "(LABEL MODIFIED WORKING WAITING MODE) of BUF: what its row shows.
MODIFIED is non-nil for a file buffer with unsaved changes, WORKING
for a Claude session that works on a prompt, WAITING for a buffer
that waits for user action. MODE picks the icon."
  (list (vp/sidebar--row-label buf)
        (and (buffer-file-name buf) (buffer-modified-p buf) t)
        (and (vp/sidebar-working-p buf) t)
        (and (memq buf vp/sidebar--attention) t)
        (buffer-local-value 'major-mode buf)))

(defun vp/sidebar--track ()
  "Bring `vp/sidebar--order' up to date.
Drop the buffers that are gone or unlisted, and add the new ones at
the end. It runs while the sidebar is closed too, so the order stays
the open order."
  (let ((live (seq-filter #'vp/sidebar--listed-p (buffer-list))))
    (setq vp/sidebar--order
          (nconc (seq-filter (lambda (b) (memq b live)) vp/sidebar--order)
                 (seq-remove (lambda (b) (memq b vp/sidebar--order)) live)))))

(defun vp/sidebar--collect ()
  "Listed buffers as ((STATE . BUFFER)...), in tab order.
The *scratch* notes come first, then `vp/sidebar--order'. A change of
STATE makes `vp/sidebar--update' redraw."
  (mapcar (lambda (buf) (cons (vp/sidebar--row-state buf) buf))
          (sort vp/sidebar--order
                :key (lambda (b) (if (vp/sidebar--notes-p b) 0 1)))))

;;; Working sessions
;; Claude Code hooks report the state: UserPromptSubmit starts work,
;; PreToolUse names the activity, Stop ends it (see `vp/claude-hook').

(defun vp/sidebar-set-working (buf working &optional activity)
  "Mark BUF, a Claude session, as WORKING with ACTIVITY, or idle.
While it works, ACTIVITY replaces the title in its row."
  (with-current-buffer buf
    (setq vp/sidebar--working working
          vp/sidebar--activity (and working activity)))
  (when working
    (vp/sidebar-tick-start))
  (vp/sidebar--schedule))

(defun vp/sidebar-tick-start ()
  "Start `vp/sidebar--tick' unless it runs."
  (unless vp/sidebar--tick-timer
    (setq vp/sidebar--tick-timer (run-with-timer 0 0.15 #'vp/sidebar--tick))))

(defun vp/sidebar--spinner-frame ()
  "The current frame of `vp/sidebar-spinner'."
  (aref vp/sidebar-spinner (mod vp/sidebar--ticks (length vp/sidebar-spinner))))

(defun vp/sidebar-rainbow-color (step)
  "The rainbow color STEP hue steps on from now.
20 steps go round the hue circle, one per tick, so the images stay few."
  (vp/sidebar--hex
   (color-hsl-to-rgb (/ (mod (+ step vp/sidebar--ticks) 20) 20.0) 1.0 0.72)))

;; Faces of character I of a text N characters long, for the step of now.

(defun vp/sidebar--shimmer-face (i n)
  "Face of character I of N: a bright peak that sweeps over the text.
The peak goes a few columns past each end."
  (pcase (abs (- i (- (mod vp/sidebar--ticks (+ n 6)) 3)))
    (0 `(:foreground ,(aref vp/sidebar-shimmer 0)))
    (1 `(:foreground ,(aref vp/sidebar-shimmer 1)))
    (_ 'vp/sidebar-claude)))

(defun vp/sidebar-rainbow-face (i _n)
  "Face of character I: a rainbow that runs over the text."
  `(:foreground ,(vp/sidebar-rainbow-color (- i))))

(defun vp/sidebar--paint (prop face)
  "Give each character of each run of PROP text a face from FACE.
FACE is a function of the character's index and the run length."
  (let ((pos (point-min)))
    (while (setq pos (text-property-any pos (point-max) prop t))
      (let* ((end (next-single-property-change pos prop nil (point-max)))
             (n (- end pos)))
        (dotimes (i n)
          (put-text-property (+ pos i) (+ pos i 1) 'face (funcall face i n)))
        (setq pos end)))))

(defun vp/sidebar-painted (text face)
  "TEXT with each character in a face from FACE.
FACE is a function of the character's index and the length of TEXT.
For the footer, which is no buffer text."
  (let ((n (length text)))
    (apply #'concat
           (seq-map-indexed (lambda (c i) (propertize (string c) 'face (funcall face i n)))
                            text))))

(defun vp/sidebar--animate ()
  "Draw the animation step of now.
Only text properties change, not the rows. A working session: the
spinner glyph, and a bright peak that sweeps over the name, as in
Claude Code's status line. A buffer that waits: a rainbow that runs
over the icon and name, and the bar in the rainbow, which breathes."
  (with-silent-modifications
    (let ((pos (point-min))
          (frame (vp/sidebar--spinner-frame))
          (bar (vp/sidebar--bar-image
                ;; It runs down the bar as over the name.
                (mapcar #'vp/sidebar-rainbow-color '(3 1 -1))
                (+ 0.8 (* 0.05 (round (* 4 (abs (sin (* 0.3 vp/sidebar--ticks))))))))))
      (while pos
        (pcase (get-text-property pos 'vp/sidebar-anim)
          ('spinner (put-text-property pos (1+ pos) 'display frame))
          ('bar (put-text-property pos (1+ pos) 'display bar))
          ;; Two columns before the name: the icon and a space.
          ('icon (put-text-property
                  pos (next-single-property-change pos 'vp/sidebar-anim nil (point-max))
                  'face (list `(:foreground ,(vp/sidebar-rainbow-color 2))
                              (get-text-property pos 'vp/sidebar-icon-face)))))
        (setq pos (next-single-property-change pos 'vp/sidebar-anim))))
    (vp/sidebar--paint 'vp/sidebar-shimmer #'vp/sidebar--shimmer-face)
    (vp/sidebar--paint 'vp/sidebar-rainbow #'vp/sidebar-rainbow-face)))

(defun vp/sidebar--tick ()
  "Step the animation of the rows and the footer.
Stop when no session works, no buffer waits and no footer segment
animates. Draw nothing while nobody sees it: the sidebar is closed,
or Emacs is in the background and nothing waits."
  (setq vp/sidebar--ticks (1+ vp/sidebar--ticks))
  (let ((footer (run-hook-with-args-until-success
                 'vp/sidebar-footer-animate-functions)))
    (when-let* ((win (get-buffer-window vp/sidebar-name t))
                ((or vp/sidebar--attention footer
                     (frame-focus-state (window-frame win)))))
      (with-current-buffer vp/sidebar-name
        (vp/sidebar--animate)
        (when footer
          (force-mode-line-update))))
    (unless (or vp/sidebar--attention footer
                (seq-some #'vp/sidebar-working-p (buffer-list)))
      (vp/sidebar--cancel vp/sidebar--tick-timer))))

;;; Drawing

(defun vp/sidebar--edge-width ()
  "Width in pixels of the first column, which holds the bar.
It is a column and two pixels, so the glow does not touch the icon."
  (+ vp/sidebar--font-width 2))

(defun vp/sidebar--bar-image (color &optional size alpha)
  "The bar at the left edge in COLOR, as an image.
It has SIZE (0-1) of its full height and is ALPHA opaque. COLOR is a
color, which gets lighter to the top, or a list of colors from top to
bottom.
An SVG, as wide as `vp/sidebar--edge-width' and as tall as the line:
a round bar with a gradient, a glow, a shine and a spark at the top.
A space cannot look like that, and a ▌ glyph is a pixel taller than
the font on some lines, which moves all lines below. It is drawn at
the frame's pixel density, so it stays sharp on Retina."
  (let* ((w (vp/sidebar--edge-width))
         (h (default-line-height))
         (k (frame-scale-factor))
         (colors (if (stringp color)
                     (list (vp/sidebar--hex
                            (color-blend '(1 1 1) (color-name-to-rgb color) 0.35))
                           color color)
                   color))
         (stops (let ((n (1- (length colors))))
                  (mapconcat (lambda (i)
                               (format "<stop offset='%g' stop-color='%s'/>"
                                       (/ i (float n)) (nth i colors)))
                             (number-sequence 0 n))))
         (bw (max 2 (/ vp/sidebar--font-width 2.0))) ; the extra pixel stays a gap
         ;; The bar shrinks to its middle; the ends stay round.
         (bh (max bw (* (- h 4) (or size 1))))
         (y (/ (- h bh) 2)))
    (create-image
     (format "<svg xmlns='http://www.w3.org/2000/svg' width='%g' height='%g' \
viewBox='0 0 %d %d'><g opacity='%g'><defs>\
<linearGradient id='g' x2='0' y2='1'>%s</linearGradient>\
<filter id='f' x='-1' y='-1' width='3' height='3'>\
<feGaussianBlur stdDeviation='1.8'/></filter></defs>\
<rect x='1' y='%g' width='%g' height='%g' rx='%g' fill='url(#g)' filter='url(#f)'/>\
<rect x='1' y='%g' width='%g' height='%g' rx='%g' fill='url(#g)'/>\
<rect x='%g' y='%g' width='%g' height='%g' rx='%g' fill='white' opacity='0.45'/>\
<path d='M%g %gl.35 .9 .9 .35-.9 .35-.35 .9-.35-.9-.9-.35 .9-.35z' fill='white'/></g></svg>"
             (* k w) (* k h) w h (or alpha 1)
             stops
             y bw bh (/ bw 2)
             y bw bh (/ bw 2)
             (+ 1 (/ bw 5)) (+ y 2) (/ bw 5) (/ bh 2.5) (/ bw 10)
             (+ 1 (* bw 0.62)) (+ y 1.2))
     'svg t :scale (/ 1.0 k) :ascent 'center)))

(defun vp/sidebar--insert-row (row)
  "Insert a line for ROW, a (STATE . BUFFER) pair.
The first column is the bar (see `vp/sidebar--bar-image'): in
`vp/sidebar-modified' for unsaved changes, under the focus overlay of
`vp/sidebar--mark'. `vp/sidebar--animate' draws a working session
and a buffer that waits."
  (pcase-let ((`((,label ,modified ,working ,waiting) . ,buf) row))
    (insert
     (propertize
      (concat
       (cond (waiting (propertize " " 'vp/sidebar-anim 'bar))
             (modified (propertize " " 'display (vp/sidebar--bar-image
                                                 (face-foreground 'vp/sidebar-modified nil t))))
             (t (propertize " " 'display `(space :width (,(vp/sidebar--edge-width))))))
       (if working
           (propertize "·" 'face 'vp/sidebar-claude 'vp/sidebar-anim 'spinner)
         (let ((icon (if (vp/sidebar--session-p buf) ; sessions are ghostel too
                         (nerd-icons-mdicon "nf-md-robot" :face 'vp/sidebar-dim)
                       (with-current-buffer buf (nerd-icons-icon-for-buffer)))))
           (if waiting
               ;; The rainbow goes over the icon face, which keeps the font.
               (propertize icon 'vp/sidebar-anim 'icon
                           'vp/sidebar-icon-face (get-text-property 0 'face icon))
             icon)))
       " "
       (propertize label
                   'vp/sidebar-shimmer working
                   'vp/sidebar-rainbow (and waiting (not working)))
       "\n")
      'vp/sidebar buf
      'mouse-face (vp/sidebar-hover-face)
      ;; A function: an eshell cd runs no redraw.
      'help-echo (lambda (&rest _)
                   (abbreviate-file-name
                    (or (buffer-file-name buf)
                        (buffer-local-value 'default-directory buf))))))))

(defun vp/sidebar--pos (buf)
  "Position of the row of BUF, or nil."
  (and buf (text-property-any (point-min) (point-max) 'vp/sidebar buf)))

(defun vp/sidebar--draw ()
  "Redraw the sidebar from `vp/sidebar--rows'."
  (with-current-buffer vp/sidebar-name
    (let* ((at (get-text-property (point) 'vp/sidebar))
           (win (get-buffer-window nil t))
           ;; The erase moves it to the top, which undoes a scroll.
           (start (window-start win))
           (inhibit-read-only t))
      (erase-buffer)
      (setq vp/sidebar--font-width (default-font-width))
      (mapc #'vp/sidebar--insert-row vp/sidebar--rows)
      (vp/sidebar--animate)
      ;; The erase moved it to the first row too.
      (delete-overlay vp/sidebar--ghost)
      (vp/sidebar--bar-frame)
      (goto-char (or (vp/sidebar--pos at) (point-min)))
      (vp/sidebar--mark)
      (set-window-start win (min start (point-max)) t))))

;;; Focus bar
;; The bar at the left edge of the row of the selected window's buffer.
;; Its color goes round `vp/sidebar-focus-colors'.

(defun vp/sidebar--focus-color (&optional lightness)
  "The focus bar color now, at LIGHTNESS or `vp/sidebar-focus-lightness'.
It is a blend of two neighbors in `vp/sidebar-focus-colors', in 16
steps per pair, so the images stay few."
  (let* ((colors (mapcar (lambda (c)
                           (color-name-to-rgb
                            (if (symbolp c) (face-foreground c nil t) c)))
                         vp/sidebar-focus-colors))
         (n (length colors))
         (rgb (if (= n 1)
                  (car colors)
                (let* ((x (* n (/ (mod (float-time) vp/sidebar-focus-period)
                                  vp/sidebar-focus-period)))
                       (i (floor x)))
                  (color-blend (nth (mod (1+ i) n) colors) (nth i colors)
                               (/ (round (* 16 (- x i))) 16.0))))))
    (pcase-let ((`(,h ,s ,_) (apply #'color-rgb-to-hsl rgb)))
      (vp/sidebar--hex (color-hsl-to-rgb h s (or lightness vp/sidebar-focus-lightness))))))

(defun vp/sidebar-hover-face ()
  "Mouse face of rows and footer buttons: `vp/sidebar-hover'.
A new list each call: equal values on adjacent rows would highlight
them as one span."
  (list 'vp/sidebar-hover))

(defun vp/sidebar--bar-frame ()
  "Draw the focus bar in the color of now, at the grow-in size.
The copy on the row it left fades out meanwhile."
  (let ((color (vp/sidebar--focus-color))
        (size (if vp/sidebar--grow (aref vp/sidebar-grow vp/sidebar--grow) 1)))
    (overlay-put vp/sidebar--bar 'display (vp/sidebar--bar-image color size))
    (overlay-put vp/sidebar--ghost 'display (vp/sidebar--bar-image color 1 (- 1 size)))))

(defun vp/sidebar--mark ()
  "Put the focus bar on the row at point.
On a new row it grows in, and a copy fades out on the row it left."
  (let ((buf (get-text-property (pos-bol) 'vp/sidebar))
        (old vp/sidebar--marked))
    (move-overlay vp/sidebar--bar (pos-bol) (1+ (pos-bol)))
    (setq vp/sidebar--marked buf)
    (when (and old buf (not (eq old buf)))
      (if-let* ((from (vp/sidebar--pos old)))
          (move-overlay vp/sidebar--ghost from (1+ from))
        (delete-overlay vp/sidebar--ghost))
      (setq vp/sidebar--grow 0)
      (vp/sidebar--bar-frame)
      (unless vp/sidebar--grow-timer
        (setq vp/sidebar--grow-timer (run-with-timer 0.03 0.03 #'vp/sidebar--grow-tick))))))

(defun vp/sidebar--grow-tick ()
  "Step the grow-in; stop after the last step."
  (if (not (get-buffer vp/sidebar-name))
      (setq vp/sidebar--grow nil)
    (with-current-buffer vp/sidebar-name
      (setq vp/sidebar--grow (and vp/sidebar--grow (1+ vp/sidebar--grow)))
      (unless (and vp/sidebar--grow (< vp/sidebar--grow (length vp/sidebar-grow)))
        (setq vp/sidebar--grow nil)
        (delete-overlay vp/sidebar--ghost))
      (vp/sidebar--bar-frame)))
  (unless vp/sidebar--grow
    (vp/sidebar--cancel vp/sidebar--grow-timer)))

(defun vp/sidebar--hue-tick ()
  "Show the focus bar and the cursor in the color of now.
The cursor only if `vp/sidebar-cursor-hue'. Not while Emacs is in the
background."
  (when (frame-focus-state)
    (when-let* ((hue vp/sidebar-cursor-hue)
                (color (vp/sidebar--focus-color (and (numberp hue) hue)))
                ((not (equal color vp/sidebar--cursor-color))))
      (set-cursor-color (setq vp/sidebar--cursor-color color)))
    (when-let* (((get-buffer-window vp/sidebar-name))
                ((not vp/sidebar--grow)))
      (with-current-buffer vp/sidebar-name
        (vp/sidebar--bar-frame)))))

;; At load, not with the mode: the cursor takes the color with the
;; sidebar closed too. A step of the color is a period / (colors × 16):
;; no need for more.
(unless (or vp/sidebar--hue-timer (length= vp/sidebar-focus-colors 1))
  (setq vp/sidebar--hue-timer (run-with-timer 0 0.2 #'vp/sidebar--hue-tick)))

(defun vp/sidebar--follow (&rest _)
  "Move the focus bar to the buffer of the selected window."
  (when-let* ((win (get-buffer-window vp/sidebar-name))
              ((not (eq win (selected-window))))
              ;; Else every minibuffer entry drops the bar.
              ((not (minibufferp (window-buffer)))))
    (let ((buf (window-buffer)))
      (with-current-buffer vp/sidebar-name
        (if-let* ((pos (vp/sidebar--pos buf)))
            (progn (goto-char pos)
                   (set-window-point win pos)
                   (vp/sidebar--mark))
          (delete-overlay vp/sidebar--bar))))))

;;; Update

(defun vp/sidebar--update (&optional force)
  "Redraw the sidebar if it is on screen and its rows changed.
FORCE non-nil redraws anyway."
  (vp/sidebar--cancel vp/sidebar--timer)
  (vp/sidebar--track)
  (when (get-buffer-window vp/sidebar-name t)
    (let ((rows (vp/sidebar--collect)))
      (when (or force (not (equal rows vp/sidebar--rows)))
        (setq vp/sidebar--rows rows)
        (vp/sidebar--draw)))
    (vp/sidebar--follow)))

(defun vp/sidebar--redraw (&rest _)
  "Redraw the sidebar."
  (vp/sidebar--update t))

(defun vp/sidebar--schedule (&rest _)
  "Update the sidebar and the tab order once the current command is done.
The buffer list changes several times per command, and a new buffer
gets its name, mode, and directory after the change."
  (unless vp/sidebar--timer
    (setq vp/sidebar--timer (run-at-time 0 nil #'vp/sidebar--update))))

(defun vp/sidebar--first-change ()
  "Update the unsaved mark. Temp buffers run this hook too."
  (when buffer-file-name
    (vp/sidebar--schedule)))

(defun vp/sidebar--after-undo ()
  "Update the unsaved mark after an undo.
An undo can make a buffer unmodified again, and that runs no hook."
  (when (memq this-command '(undo undo-only undo-redo))
    (vp/sidebar--schedule)))

(add-hook 'buffer-list-update-hook #'vp/sidebar--schedule)
(add-variable-watcher 'ghostel-title #'vp/sidebar--schedule) ; session titles
;; The unsaved mark.
(add-hook 'first-change-hook #'vp/sidebar--first-change)
(add-hook 'after-save-hook #'vp/sidebar--schedule)
(add-hook 'after-revert-hook #'vp/sidebar--schedule)
(add-hook 'post-command-hook #'vp/sidebar--after-undo)
;; The focus bar.
(add-hook 'window-buffer-change-functions #'vp/sidebar--follow)
(add-hook 'window-selection-change-functions #'vp/sidebar--follow)

;;; Attention

(defun vp/sidebar--set-attention (bufs)
  "Make BUFS the buffers that wait for user action.
The Dock icon shows their number."
  (setq vp/sidebar--attention bufs)
  (when bufs
    (vp/sidebar-tick-start))
  (when (bound-and-true-p system-taskbar-mode)
    (system-taskbar-badge (and bufs (length bufs))))
  (vp/sidebar--schedule))

(defun vp/sidebar-attention-mark (&rest _)
  "Mark the current buffer as waiting for user action, unless visible.
Fits `ghostel-notification-functions'."
  (unless (or (get-buffer-window nil t)
              (memq (current-buffer) vp/sidebar--attention))
    (vp/sidebar--set-attention (cons (current-buffer) vp/sidebar--attention))))

(defun vp/sidebar--attention-prune (&rest _)
  "Drop the marks of buffers that are on screen or dead."
  (let ((kept (seq-remove (lambda (buf)
                            (or (not (buffer-live-p buf))
                                (get-buffer-window buf t)))
                          vp/sidebar--attention)))
    (unless (length= kept (length vp/sidebar--attention))
      (vp/sidebar--set-attention kept))))

(add-hook 'window-buffer-change-functions #'vp/sidebar--attention-prune)
;; It runs after a kill too, when the buffer is dead.
(add-hook 'buffer-list-update-hook #'vp/sidebar--attention-prune)

;;; Footer
;; The sidebar's mode line, so it stays at the bottom while rows scroll.

(defvar vp/sidebar-footer-functions nil
  "Functions that return a footer segment, or nil to show none.
The mode line re-runs them at each redisplay, so they must be fast.
vp-claude adds the Claude cost, vp-pomodoro the pomodoro.")

(defun vp/sidebar--footer ()
  "The footer: the segments of `vp/sidebar-footer-functions'."
  (string-join (delq nil (mapcar #'funcall vp/sidebar-footer-functions)) " "))

;;; Commands

(defun vp/sidebar--main-window ()
  "Leave the sidebar window for the last used main window."
  (when-let* (((window-parameter nil 'window-side))
              ;; Dedicated too: else a frame whose other windows are all
              ;; dedicated gives nil.
              (win (get-mru-window nil t t t)))
    (select-window win)))

(defun vp/sidebar--show-buffer (buf)
  "Show BUF in the last used main window."
  (vp/sidebar--main-window)
  (switch-to-buffer buf))

(defun vp/sidebar-next ()
  "Move to the next row."
  (interactive)
  (forward-line 1)
  ;; The empty line after the last row.
  (when (eobp) (forward-line -1)))

(defun vp/sidebar-previous ()
  "Move to the previous row."
  (interactive)
  (forward-line -1))

(defun vp/sidebar-visit ()
  "Show the buffer at point in the last used main window."
  (interactive)
  (when-let* ((buf (get-text-property (pos-bol) 'vp/sidebar)))
    (vp/sidebar--show-buffer buf)))

(defun vp/sidebar--at-event (event)
  "The buffer of the row under EVENT, or nil."
  (let* ((posn (event-start event))
         (pos (posn-point posn)))
    ;; The sidebar need not be the current buffer.
    (with-current-buffer (window-buffer (posn-window posn))
      (and pos (get-text-property pos 'vp/sidebar)))))

(defun vp/sidebar-mouse-visit (event)
  "Visit the row at EVENT."
  (interactive "e")
  (when-let* ((buf (vp/sidebar--at-event event)))
    (mouse-set-point event)
    (vp/sidebar--show-buffer buf)))

(defun vp/sidebar-mouse-kill (event)
  "Kill the buffer of the row at EVENT."
  (interactive "e")
  (when-let* ((buf (vp/sidebar--at-event event)))
    (kill-buffer buf)))

(defun vp/sidebar-toggle-notes ()
  "Hide or show the *scratch* notes row."
  (interactive)
  (setq vp/sidebar-hide-notes (not vp/sidebar-hide-notes))
  (vp/sidebar--update))

(defun vp/sidebar-wheel (event)
  "Scroll the sidebar with the wheel EVENT, only when its rows do not fit."
  (interactive "e")
  (let ((win (posn-window (event-start event))))
    (with-current-buffer (window-buffer win)
      (unless (and (= (window-start win) (point-min))
                   (pos-visible-in-window-p (point-max) win))
        (mwheel-scroll event)))))

(defun vp/sidebar--neighbor (n)
  "The buffer N rows away from the current one, wrapping around."
  (when-let* ((bufs (mapcar #'cdr vp/sidebar--rows)))
    (let ((i (seq-position bufs (current-buffer))))
      (nth (mod (if i (+ i n) (if (> n 0) 0 -1)) (length bufs)) bufs))))

(defun vp/sidebar--cycle (n)
  "Show the buffer N rows away in sidebar order.
With no sidebar on screen, step N buffers in the window's history."
  (if (get-buffer-window vp/sidebar-name)
      (progn (vp/sidebar--main-window)
             (when-let* ((buf (vp/sidebar--neighbor n)))
               (switch-to-buffer buf)))
    (if (> n 0) (next-buffer) (previous-buffer))))

(defun vp/sidebar-next-buffer ()
  "Show the next buffer in sidebar order."
  (interactive)
  (vp/sidebar--cycle 1))

(defun vp/sidebar-previous-buffer ()
  "Show the previous buffer in sidebar order."
  (interactive)
  (vp/sidebar--cycle -1))

(defun vp/sidebar-kill-buffer ()
  "Kill the current buffer and show the next one in sidebar order."
  (interactive)
  (vp/sidebar--main-window)
  (let ((next (and (get-buffer-window vp/sidebar-name)
                   (vp/sidebar--neighbor 1)))
        (buf (current-buffer)))
    (when (and (kill-buffer buf)
               next (not (eq next buf)) (buffer-live-p next))
      (switch-to-buffer next))))

;;; Mode

(defvar-keymap vp/sidebar-mode-map
  :doc "n / e step, RET visits, g redraws. Mouse: 1 visits, 2 kills."
  "n" #'vp/sidebar-next
  "e" #'vp/sidebar-previous
  ;; Arrows and C-n / C-p too: else they stop on the empty last line.
  "<remap> <next-line>" #'vp/sidebar-next
  "<remap> <previous-line>" #'vp/sidebar-previous
  "RET" #'vp/sidebar-visit
  "<down-mouse-1>" #'ignore             ; no drag region, no flashing
  "<drag-mouse-1>" #'ignore
  "<mouse-1>" #'vp/sidebar-mouse-visit
  "<mouse-2>" #'vp/sidebar-mouse-kill
  "<wheel-up>" #'vp/sidebar-wheel
  "<wheel-down>" #'vp/sidebar-wheel
  "<wheel-left>" #'ignore
  "<wheel-right>" #'ignore)

(defun vp/sidebar--font-check (_win)
  "Redraw after the default font changes: the bar width depends on it.
Fits the local `pre-redisplay-functions'. A change of the global
default face (`global-text-scale-adjust') runs no hook that tells."
  (unless (equal (face-font 'default) vp/sidebar--font)
    (setq vp/sidebar--font (face-font 'default))
    ;; Not during redisplay.
    (run-at-time 0 nil #'vp/sidebar--redraw)))

(defun vp/sidebar--resized (win)
  "Keep the new width of WIN, the sidebar.
Fits the local `window-size-change-functions'. A resize does not
update the preserved size, so a later frame change would undo a drag
without the new pin. A new window has an old width of 0."
  (unless (memq (window-old-pixel-width win) (list 0 (window-pixel-width win)))
    (window-preserve-size win t t)
    (setq vp/sidebar-width (window-total-width win))))

(define-derived-mode vp/sidebar-mode special-mode "Sidebar"
  "Buffers as vertical tabs."
  (setq-local mode-line-format '((:eval (vp/sidebar--footer)))
              ;; A long row ends in the truncation glyph of
              ;; `standard-display-table'.
              truncate-lines t
              auto-hscroll-mode nil     ; else C-e on a long row scrolls it
              cursor-type nil           ; the focus bar shows the row
              ;; The frame border is the gutter. The first column holds
              ;; the focus bar; the right margin pads the other side.
              left-fringe-width 0
              right-fringe-width 0
              right-margin-width 1
              ;; Else its map shadows the wheel keys above.
              pixel-scroll-precision-mode nil
              revert-buffer-function #'vp/sidebar--redraw)
  ;; Redraws record no undo.
  (buffer-disable-undo)
  (add-hook 'window-size-change-functions #'vp/sidebar--resized nil t)
  (add-hook 'pre-redisplay-functions #'vp/sidebar--font-check nil t)
  ;; Row motion and clicks move point.
  (add-hook 'post-command-hook #'vp/sidebar--mark nil t)
  (setq vp/sidebar--bar (make-overlay 1 1)
        vp/sidebar--ghost (make-overlay 1 1))
  (delete-overlay vp/sidebar--ghost))

(defun vp/sidebar--show ()
  "Show the sidebar without selecting it; return its window.
It is not in the `other-window' cycle."
  (with-current-buffer (get-buffer-create vp/sidebar-name)
    (unless (derived-mode-p 'vp/sidebar-mode)
      (vp/sidebar-mode)))
  (prog1 (display-buffer
          vp/sidebar-name
          `(display-buffer-in-side-window
            (side . left) (slot . 0)
            (window-width . ,vp/sidebar-width)
            ;; Else a frame resize changes the width.
            (preserve-size . (t . nil))
            ;; Else other-window displays reuse it.
            (dedicated . t)
            (window-parameters (no-delete-other-windows . t)
                               (no-other-window . t))))
    (vp/sidebar--update t)))

(defun vp/sidebar-toggle ()
  "Open and focus the sidebar; focus it if open; close it if focused."
  (interactive)
  (let ((win (get-buffer-window vp/sidebar-name)))
    (cond ((eq win (selected-window)) (delete-window win))
          (win (select-window win))
          ((setq win (vp/sidebar--show)) (select-window win)))))

;;; Desktop
;; A flag, not the buffer: the frameset restore drops the window
;; parameters and preserved width that `vp/sidebar--show' sets.

(defvar vp/sidebar-open nil
  "Non-nil if the sidebar was on screen at the last desktop save.")

(defvar vp/sidebar-order nil
  "Buffer names in tab order at the last desktop save.")

(defun vp/sidebar-desktop-save ()
  "Record whether the sidebar is on screen, and the tab order.
Fits `desktop-save-hook'."
  (setq vp/sidebar-open (and (get-buffer-window vp/sidebar-name t) t)
        vp/sidebar-order (seq-keep #'buffer-name vp/sidebar--order)))

(defun vp/sidebar-desktop-restore ()
  "Show the sidebar again if it was on screen at the last save.
Fits `desktop-after-read-hook'."
  (setq vp/sidebar--order (seq-keep #'get-buffer vp/sidebar-order))
  (when vp/sidebar-open
    (vp/sidebar--show)))

(with-eval-after-load 'desktop
  (dolist (var '(vp/sidebar-open vp/sidebar-order vp/sidebar-hide-notes
                 vp/sidebar-width))
    (add-to-list 'desktop-globals-to-save var))
  (add-hook 'desktop-save-hook #'vp/sidebar-desktop-save))

(provide 'vp-sidebar)
;;; vp-sidebar.el ends here
