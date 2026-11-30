;;; vp-sidebar.el --- Buffer sidebar -*- lexical-binding: t; -*-
;;; Commentary:
;; A left side window that lists buffers by remote host, org,
;; project, or else directory. Claude Code sessions go in the group
;; of their directory, named by the terminal title that Claude Code
;; sets. The super keys follow its order (see
;; `vp/sidebar-next-buffer'). Each buffer line carries its buffer in
;; the `vp/sidebar' text property. A group tag carries its key in
;; `vp/sidebar-group' instead, so row motion and the focus bar skip it.
;; Commands look for the sidebar on the selected frame; hooks and
;; timers look on all frames.
;;; Code:

(require 'face-remap)
(require 'project)
(require 'nerd-icons)
(require 'text-property-search)

(defvar ghostel-title)
(defvar system-taskbar-mode)
(declare-function system-taskbar-badge "system-taskbar")
(declare-function magit-status-setup-buffer "magit-status")
(defvar desktop-globals-to-save)

(defconst vp/sidebar-name "*Sidebar*")

(defvar vp/sidebar-width 22
  "Sidebar width in columns. It stays fixed; `vp/sidebar--cap' cuts long
rows with a ….")

(defface vp/sidebar-attention '((t :foreground "#ff2d55"))
  "Face for a buffer that waits for user action."
  :group 'convenience)

(defface vp/sidebar-tag '((t :weight bold))
  "Face for a group name."
  :group 'convenience)

(defface vp/sidebar-count '((t :foreground "#9580FF" :weight bold))
  "Face for the icon and buffer count of a folded group."
  :group 'convenience)

(defface vp/sidebar-dim '((t :foreground "#6E6A86"))
  "Face for the dim parts: open group icon, parent folder, unsaved mark,
idle session."
  :group 'convenience)

(defface vp/sidebar-hover '((t :foreground "#9580FF"))
  "Mouse face of rows and footer buttons: the text and icon change
color, not the background."
  :group 'convenience)

(defface vp/sidebar-focus '((t :foreground "#9580FF"))
  "Face of the bar at the left edge of the row at point."
  :group 'convenience)

(defface vp/sidebar-claude '((t :foreground "#d97757"))
  "Face for the spinner of a working Claude Code session (Claude orange)."
  :group 'convenience)

(defconst vp/sidebar-spinner ["·" "✢" "✳" "✶" "✻" "✽" "✻" "✶" "✳" "✢"]
  "Frames of the working spinner, as Claude Code draws it.")

(defconst vp/sidebar-shimmer ["#f6cbb7" "#eaa283"]
  "Colors of the shimmer peak and its edges on a working session's name.
The rest of the name is `vp/sidebar-claude'.")

(defvar vp/sidebar-git-interval 10
  "Seconds before the git state of a group is checked again.")

(defvar vp/sidebar-hide-notes nil
  "Non-nil hides the *scratch* notes row while no window shows them.
The desktop saves it; see `vp/sidebar-toggle-notes'.")

(defvar vp/sidebar--attention nil
  "Buffers that wait for user action while not displayed.")

(defvar vp/sidebar--folded nil
  "Keys of the folded groups. The desktop saves them.")

(defvar vp/sidebar--groups nil
  "Groups as last drawn: ((GROUP (STATE . BUFFER)...)...).
STATE is what a row shows; see `vp/sidebar--row-state'.")

(defvar vp/sidebar--timer nil)

(defvar vp/sidebar--tick-timer nil
  "Timer that turns the spinner while a session works.")

(defvar vp/sidebar--ticks 0
  "Animation steps so far: the spinner frame and the shimmer position.")

(defvar vp/sidebar--git (make-hash-table :test #'equal)
  "Group key -> (STATE . CHECKED-AT).
STATE is t (dirty), nil (clean), or `none' (no repo, or not known
yet). A CHECKED-AT of 0 forces a check at the next update.")

(defvar-local vp/sidebar--group-cache nil
  "(DIRECTORY . GROUP); project lookup is too slow per redraw.
Keyed on the directory, so Dired and Eshell regroup when they move.")

(defvar-local vp/sidebar--working nil
  "Non-nil while a Claude session works on a prompt.
Claude Code hooks set it; see `vp/sidebar-set-working'.")

(defvar-local vp/sidebar--bar nil
  "Overlay that shows the focus bar on the row at point.")

(defvar-local vp/sidebar--font-width nil
  "Width of the sidebar's default font at the last draw.")

(defvar-local vp/sidebar--activity nil
  "What a working Claude session does now, such as \"Edit init.el\".")

;;; Model

(defun vp/sidebar--listed-p (buf)
  "Non-nil if BUF gets a row.
Internal buffers stay out; terminals (Claude Code too), eshells and
file buffers with a starred name (the *scratch* notes) stay in,
unless `vp/sidebar-hide-notes'."
  (let ((name (buffer-name buf)))
    (not (or (string-prefix-p " " name)
             (and vp/sidebar-hide-notes
                  (with-current-buffer buf (bound-and-true-p remember-notes-mode))
                  (not (get-buffer-window buf t)))
             (and (string-prefix-p "*" name)
                  (not (buffer-file-name buf))
                  (not (provided-mode-derived-p
                        (buffer-local-value 'major-mode buf)
                        '(ghostel-mode eshell-mode))))))))

(defun vp/sidebar--session-p (buf)
  "Non-nil if BUF is a Claude Code session."
  (string-prefix-p "*claude-code[" (buffer-name buf)))

(defun vp/sidebar--dir-group (dir)
  "Group key of directory DIR: @host, org, the project root, or DIR.
A path keys the group, so folders that share a name stay apart;
`vp/sidebar--group-label' shows only its last part."
  (cond ((file-remote-p dir) (concat "@" (file-remote-p dir 'host)))
        ((and (bound-and-true-p org-directory)
              (file-in-directory-p dir org-directory))
         "org")
        (t (abbreviate-file-name
            (directory-file-name
             (if-let* ((pr (project-current nil dir))) (project-root pr) dir))))))

(defun vp/sidebar--group-label (group)
  "GROUP as shown: the last part of a path, else GROUP itself."
  (let ((base (file-name-nondirectory group)))
    (if (string-empty-p base) group base)))

(defun vp/sidebar--group-parent (group)
  "Name of the folder above GROUP if GROUP is a path, else nil.
It shows after the group name: B4-4 alone says little."
  (when-let* (((file-name-absolute-p group))
              (dir (file-name-directory group))
              (dir (directory-file-name dir))
              ((not (equal dir group))))   ; / is its own parent
    (vp/sidebar--group-label dir)))

(defun vp/sidebar--group-dir (group)
  "Directory of GROUP if GROUP is a local path, else nil."
  (and group (file-name-absolute-p group) (expand-file-name group)))

(defun vp/sidebar--group (buf)
  "Group of BUF: the group of its directory, or nil for the *scratch*
notes, which belong to no folder."
  (with-current-buffer buf
    (unless (bound-and-true-p remember-notes-mode)
      (unless (equal (car vp/sidebar--group-cache) default-directory)
        (setq vp/sidebar--group-cache
              (cons default-directory (vp/sidebar--dir-group default-directory))))
      (cdr vp/sidebar--group-cache))))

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

(defun vp/sidebar--buffer-path (buf)
  "File of BUF, else its directory, abbreviated."
  (abbreviate-file-name (or (buffer-file-name buf)
                            (buffer-local-value 'default-directory buf))))

(defun vp/sidebar--collect ()
  "Listed buffers as ((GROUP (STATE . BUFFER)...)...).
Groups sort by label, rows by buffer name, so positions stay stable.
Groups of one row come before the others: they draw as one block.
A change of STATE makes `vp/sidebar--update' redraw."
  (let (groups)
    (dolist (buf (buffer-list))
      (when (vp/sidebar--listed-p buf)
        (push (cons (vp/sidebar--row-state buf) buf)
              (alist-get (vp/sidebar--group buf) groups nil nil #'equal))))
    (sort (mapcar (lambda (g)
                    (cons (car g) (sort (cdr g) :key (lambda (r) (buffer-name (cdr r))))))
                  groups)
          ;; The nil group (no folder) comes first.
          :key (lambda (g) (if (car g)
                               (list (if (cddr g) 2 1) (vp/sidebar--group-label (car g)) (car g))
                             (list 0)))
          :in-place t)))

;;; Working sessions
;; Claude Code hooks report the state: UserPromptSubmit starts work,
;; PreToolUse names the activity, Stop ends it (see `vp/claude-hook').

(defun vp/sidebar-set-working (buf working &optional activity)
  "Mark BUF, a Claude session, as WORKING with ACTIVITY, or idle.
While it works, ACTIVITY replaces the title in its row."
  (with-current-buffer buf
    (setq vp/sidebar--working working
          vp/sidebar--activity (and working activity)))
  (when (and working (not vp/sidebar--tick-timer))
    (setq vp/sidebar--tick-timer (run-with-timer 0 0.15 #'vp/sidebar--tick)))
  (vp/sidebar--schedule))

(defun vp/sidebar--spinner-frame ()
  "The current frame of `vp/sidebar-spinner'."
  (aref vp/sidebar-spinner (mod vp/sidebar--ticks (length vp/sidebar-spinner))))

(defun vp/sidebar--shimmer-face (i peak)
  "Face of character I of a name whose shimmer peak is at PEAK."
  (pcase (abs (- i peak))
    (0 `(:foreground ,(aref vp/sidebar-shimmer 0)))
    (1 `(:foreground ,(aref vp/sidebar-shimmer 1)))
    (_ 'vp/sidebar-claude)))

(defun vp/sidebar--tick ()
  "Step the animation of working sessions; stop when none works.
Only text properties change, not the rows: the spinner glyph's
`display', and the faces of the name, where a bright peak sweeps
from left to right as in Claude Code's status line."
  (setq vp/sidebar--ticks (1+ vp/sidebar--ticks))
  ;; Nobody sees it: the sidebar is closed or Emacs is in the background.
  (when-let* ((win (get-buffer-window vp/sidebar-name t))
              ((frame-focus-state (window-frame win))))
    (with-current-buffer vp/sidebar-name
      (with-silent-modifications
        (save-excursion
          (goto-char (point-min))
          (let ((frame (vp/sidebar--spinner-frame)))
            (while-let ((m (text-property-search-forward 'vp/sidebar-spinner t t)))
              (put-text-property (prop-match-beginning m) (prop-match-end m)
                                 'display frame))))
        (let ((pos (point-min)))
          (while (setq pos (text-property-any pos (point-max) 'vp/sidebar-shimmer t))
            (let* ((end (next-single-property-change pos 'vp/sidebar-shimmer nil (point-max)))
                   (n (- end pos))
                   ;; The peak runs a few columns past each end.
                   (peak (- (mod vp/sidebar--ticks (+ n 6)) 3)))
              (dotimes (i n)
                (put-text-property (+ pos i) (+ pos i 1) 'face
                                   (vp/sidebar--shimmer-face i peak)))
              (setq pos end)))))))
  (unless (seq-some #'vp/sidebar-working-p (buffer-list))
    (cancel-timer vp/sidebar--tick-timer)
    (setq vp/sidebar--tick-timer nil)))

;;; Git state
;; `git status' runs async per group, at most once per
;; `vp/sidebar-git-interval'; a save or a Magit refresh forces it.

(defun vp/sidebar--git-mark (group)
  "⎇ for a git repo GROUP, as in the mode line, or nil: dim when
clean, `warning' with uncommitted changes, as last checked."
  (when-let* ((entry (gethash group vp/sidebar--git))
              ((not (eq (car entry) 'none))))
    (propertize " ⎇" 'face (if (car entry) 'warning 'vp/sidebar-dim))))

(defun vp/sidebar--git-check (groups)
  "Start `git status' for each group in GROUPS whose state is stale."
  (dolist (g groups)
    (let* ((group (car g))
           (entry (gethash group vp/sidebar--git))
           ;; A new group shows no mark until git answers.
           (state (if entry (car entry) 'none))
           (dir (vp/sidebar--group-dir group)))
      (when (and dir (file-directory-p dir)
                 ;; Not a repo: check again only when forced stale.
                 (not (and entry (eq state 'none) (> (cdr entry) 0)))
                 (> (- (float-time) (or (cdr entry) 0)) vp/sidebar-git-interval))
        (puthash group (cons state (float-time)) vp/sidebar--git)
        (vp/sidebar--git-run group dir state)))))

(defun vp/sidebar--git-run (group dir old)
  "Run `git status' in DIR for GROUP; redraw if it differs from OLD."
  (let ((default-directory dir)
        (dirty nil))
    (make-process
     :name "vp-sidebar-git"
     ;; Any output means dirty, so git's warnings must not count.
     :command '("sh" "-c" "exec git status --porcelain 2>/dev/null")
     :noquery t
     :filter (lambda (_proc _out) (setq dirty t))
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (let ((state (cond ((/= (process-exit-status proc) 0) 'none)
                            (dirty t))))
           (puthash group (cons state (float-time)) vp/sidebar--git)
           (unless (eq state old)
             (vp/sidebar--update t))))))))

(defun vp/sidebar--git-stale (&rest _)
  "Make the next update check git again for the current group.
Fits `after-save-hook' and `magit-post-refresh-hook': a Magit buffer
is in the group of its repo."
  (when-let* ((entry (gethash (vp/sidebar--group (current-buffer)) vp/sidebar--git)))
    (setcdr entry 0))
  (vp/sidebar--schedule))

(add-hook 'after-save-hook #'vp/sidebar--git-stale)
(add-hook 'magit-post-refresh-hook #'vp/sidebar--git-stale)

;;; Drawing

(defun vp/sidebar--spacer ()
  "Insert a thin blank line, unless one is just above."
  (unless (or (bobp) (get-text-property (1- (point)) 'vp/sidebar-spacer))
    (insert (propertize "\n" 'face '(:height 0.2) 'vp/sidebar-spacer t))))

(defun vp/sidebar--insert-row (row indent &optional group)
  "Insert a line for ROW, a (STATE . BUFFER) pair, after INDENT.
GROUP, if non-nil, shows dim after the label. A long label ends in …
(see `vp/sidebar--cap'). A working session shows the spinner and
shimmer of `vp/sidebar--tick'."
  (pcase-let ((`((,label ,modified ,working ,waiting) . ,buf) row))
    (insert
     (propertize
      (concat
       " " indent
       (cond (working (propertize "·" 'face 'vp/sidebar-claude
                                  'display (vp/sidebar--spinner-frame)
                                  'vp/sidebar-spinner t))
             ((vp/sidebar--session-p buf) ; sessions are ghostel too
              (nerd-icons-mdicon "nf-md-robot" :face 'vp/sidebar-dim))
             (t (with-current-buffer buf (nerd-icons-icon-for-buffer))))
       " "
       (propertize label
                   'face (cond (working 'vp/sidebar-claude)
                               (waiting 'vp/sidebar-attention))
                   'vp/sidebar-shimmer working
                   'vp/sidebar-cut t)
       (when group
         (propertize (concat " " (vp/sidebar--group-label group))
                     'face 'vp/sidebar-dim 'vp/sidebar-cut t))
       (when modified (propertize " ●" 'face 'vp/sidebar-dim))
       " \n")
      'vp/sidebar buf
      ;; A new list per row: equal values on adjacent rows would
      ;; highlight the whole group as one span.
      'mouse-face (list 'vp/sidebar-hover)
      'help-echo (vp/sidebar--buffer-path buf)))))

(defun vp/sidebar--group-icon (group face)
  "Icon of GROUP in FACE: a server for @host, Org for org, else a folder."
  (cond ((string-prefix-p "@" group) (nerd-icons-mdicon "nf-md-server" :face face))
        ((equal group "org") (nerd-icons-sucicon "nf-custom-orgmode" :face face))
        (t (nerd-icons-mdicon "nf-md-folder" :face face))))

(defun vp/sidebar--insert-group (name rows)
  "Insert group NAME (a key) as a bold tag, then ROWS (STATE . BUFFER).
A nil NAME (no folder) gets no tag. The icon of the tag is in the
icon column of the ungrouped rows; the rows of the group are one
column further in. A folded group colors its icon and shows its
count dim after the name, both red when one of its buffers waits.
The parent folder comes last in the cut text, so `vp/sidebar--cap'
cuts it first; the count stays.
Hovering shows the key."
  (let ((folded (and name (member name vp/sidebar--folded))))
    (vp/sidebar--spacer)
    (when name
      (let ((face (cond ((not folded) 'vp/sidebar-dim)
                        ((seq-some (lambda (row) (nth 3 (car row))) rows)
                         'vp/sidebar-attention)
                        (t 'vp/sidebar-count))))
        (insert
         (propertize
          (concat
           " " (vp/sidebar--group-icon name face) " "
           (propertize
            (concat
             (propertize (vp/sidebar--group-label name) 'face 'vp/sidebar-tag)
             (vp/sidebar--git-mark name)
             (when-let* ((parent (vp/sidebar--group-parent name)))
               (propertize (concat " " parent) 'face 'vp/sidebar-dim)))
            'vp/sidebar-cut t)
           (when folded
             (propertize (format " %d" (length rows))
                         'face (if (eq face 'vp/sidebar-attention) face 'vp/sidebar-dim)))
           " \n")
          'vp/sidebar-group name 'help-echo name))))
    (unless folded
      (dolist (row rows)
        (vp/sidebar--insert-row row (if name " " ""))))
    (vp/sidebar--spacer)))

(defun vp/sidebar--wraps-p (bol win)
  "Non-nil if the line at BOL takes more than one screen line in WIN."
  (save-excursion
    (goto-char bol)
    (let ((eol (pos-eol)))
      (and (= (vertical-motion 1 win) 1) (< (point) eol)))))

(defun vp/sidebar--cap (win)
  "Cut each line that does not fit on one screen line in WIN.
The longest start of its `vp/sidebar-cut' text that fits stays, with
a …. Rows wrap only so that the display tells what fits; a binary
search finds it, as icons and text scale make the room hard to compute."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (let ((bol (point)))
        (when-let* (((vp/sidebar--wraps-p bol win))
                    (beg (text-property-any bol (pos-eol) 'vp/sidebar-cut t)))
          (let* ((end (next-single-property-change beg 'vp/sidebar-cut nil (pos-eol)))
                 (text (buffer-substring beg end))
                 (lo 0)
                 (hi (1- (length text)))
                 (cut (lambda (n)
                        (delete-region beg end)
                        (goto-char beg)
                        (insert (substring text 0 n)
                                (apply #'propertize "…"
                                       (text-properties-at (max 0 (1- n)) text)))
                        (setq end (point)))))
            (while (< lo hi)
              (let ((mid (/ (+ lo hi 1) 2)))
                (funcall cut mid)
                (if (vp/sidebar--wraps-p bol win)
                    (setq hi (1- mid))
                  (setq lo mid))))
            (funcall cut lo)))
        (goto-char bol)
        (forward-line 1)))))

(defun vp/sidebar--draw ()
  "Redraw the sidebar from `vp/sidebar--groups'."
  (with-current-buffer vp/sidebar-name
    (let* ((at (get-text-property (point) 'vp/sidebar))
           (win (get-buffer-window nil t))
           ;; The erase moves it to the top, which undoes a scroll.
           (start (window-start win))
           (inhibit-read-only t))
      (erase-buffer)
      (pcase-dolist (`(,name . ,rows) vp/sidebar--groups)
        ;; A group of one row is just that row, with the group after
        ;; its label: a tag per buffer would nest for nothing.
        (if (and name (not (cdr rows)))
            (vp/sidebar--insert-row (car rows) "" name)
          (vp/sidebar--insert-group name rows)))
      (vp/sidebar--cap win)
      (setq vp/sidebar--font-width (default-font-width))
      (goto-char (or (vp/sidebar--pos at) (point-min)))
      ;; Point stays on rows: the bar would mark a tag or a gap.
      (unless (get-text-property (point) 'vp/sidebar)
        (vp/sidebar-next))
      (vp/sidebar--mark)
      (set-window-start win (min start (point-max)) t))))

(defun vp/sidebar--pos (value)
  "Position of the line whose `vp/sidebar' property is VALUE, or nil."
  (when value
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward 'vp/sidebar value t)))
        (prop-match-beginning match)))))

(defun vp/sidebar--mark (&optional pos)
  "Put the focus bar on the line at POS, else at point.
The bar shows in place of the space that starts each line."
  (let ((bol (save-excursion (goto-char (or pos (point))) (pos-bol))))
    (move-overlay vp/sidebar--bar bol (1+ bol))))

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
          ;; In a folded group, the bar marks its tag; point stays on rows.
          (if-let* (((vp/sidebar--listed-p buf))
                    (group (vp/sidebar--group buf))
                    (tag (save-excursion
                           (goto-char (point-min))
                           (text-property-search-forward 'vp/sidebar-group group t))))
              (vp/sidebar--mark (prop-match-beginning tag))
            (delete-overlay vp/sidebar--bar)))))))

(defun vp/sidebar--update (&optional force)
  "Redraw the sidebar if it is on screen and its rows changed.
FORCE non-nil redraws anyway."
  (when vp/sidebar--timer
    (cancel-timer vp/sidebar--timer)
    (setq vp/sidebar--timer nil))
  (when (get-buffer-window vp/sidebar-name t)
    (let ((groups (vp/sidebar--collect)))
      (vp/sidebar--git-check groups)
      (when (or force (not (equal groups vp/sidebar--groups)))
        (setq vp/sidebar--groups groups)
        (vp/sidebar--draw)))
    (vp/sidebar--follow)))

(defun vp/sidebar--schedule (&rest _)
  "Update the sidebar once the current command is done.
The buffer list changes several times per command, and a new buffer
gets its name, mode, and directory after the change."
  (unless (or vp/sidebar--timer (not (get-buffer-window vp/sidebar-name t)))
    (setq vp/sidebar--timer (run-at-time 0 nil #'vp/sidebar--update))))

(defun vp/sidebar-retitle (_title)
  "Update the sidebar for a new terminal title or directory; return nil.
Fits `ghostel-buffer-name-function', which ghostel calls on both;
nil keeps the buffer name, which claude-code-ide looks sessions up by."
  (ignore (vp/sidebar--schedule)))

(add-hook 'buffer-list-update-hook #'vp/sidebar--schedule)
;; claude-code-ide clears `ghostel-buffer-name-function' in its
;; buffers, so `vp/sidebar-retitle' misses session titles.
(add-variable-watcher 'ghostel-title #'vp/sidebar--schedule)
(add-hook 'eshell-directory-change-hook #'vp/sidebar--schedule)
;; The unsaved mark: the first change, a revert; a save is in
;; `vp/sidebar--git-stale'.
(add-hook 'first-change-hook #'vp/sidebar--schedule)
(add-hook 'after-revert-hook #'vp/sidebar--schedule)

(defun vp/sidebar--after-undo ()
  "Update the unsaved mark after an undo.
An undo can make a buffer unmodified again, and that runs no hook."
  (when (memq this-command '(undo undo-only undo-redo))
    (vp/sidebar--schedule)))
(add-hook 'post-command-hook #'vp/sidebar--after-undo)
(add-hook 'window-buffer-change-functions #'vp/sidebar--follow)
(add-hook 'window-selection-change-functions #'vp/sidebar--follow)

;;; Attention

(defun vp/sidebar--badge ()
  "Show the number of waiting buffers on the Dock icon."
  (when (bound-and-true-p system-taskbar-mode)
    (system-taskbar-badge (and vp/sidebar--attention
                               (length vp/sidebar--attention)))))

(defun vp/sidebar--set-attention (bufs)
  "Make BUFS the buffers that wait for user action."
  (setq vp/sidebar--attention bufs)
  (vp/sidebar--badge)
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

(defvar vp/sidebar-footer-functions (list #'vp/sidebar--footer-pomodoro)
  "Functions that return a footer segment, or nil to show none.
The mode line re-runs them at each redisplay, so they must be fast.
vp-claude adds the Claude cost.")

(defvar-local vp/sidebar--footer-scale nil
  "Face remap cookies that scale the footer with the rows.")

(defun vp/sidebar--scale-footer ()
  "Scale the footer as `text-scale-mode' scales the rows.
Fits the local `text-scale-mode-hook'."
  (mapc #'face-remap-remove-relative vp/sidebar--footer-scale)
  (setq vp/sidebar--footer-scale
        (mapcar (lambda (face)
                  (face-remap-add-relative
                   face :height (expt text-scale-mode-step text-scale-mode-amount)))
                '(mode-line-active mode-line-inactive))))

(defvar vp/sidebar-pomodoro '((focus . 25) (break . 5))
  "Minutes of a pomodoro focus and of the break after it.")

(defvar vp/sidebar--pomodoro nil
  "(PHASE . END) of the running pomodoro: focus or break, until the
float time END.")

(defvar vp/sidebar--pomodoro-timer nil)

(defun vp/sidebar--pomodoro-set (phase)
  "Start PHASE of the pomodoro, or stop it if PHASE is nil."
  (when vp/sidebar--pomodoro-timer
    (cancel-timer vp/sidebar--pomodoro-timer))
  (let ((minutes (alist-get phase vp/sidebar-pomodoro)))
    (setq vp/sidebar--pomodoro (and phase (cons phase (+ (float-time) (* 60 minutes))))
          vp/sidebar--pomodoro-timer
          (and phase (run-with-timer 60 60 #'vp/sidebar--pomodoro-tick))))
  (force-mode-line-update t))

(defun vp/sidebar--pomodoro-tick ()
  "Show the minutes left; at the end of a phase, notify and go on."
  (pcase-let ((`(,phase . ,end) vp/sidebar--pomodoro))
    (if (> (- end (float-time)) 1)
        (force-mode-line-update t)
      (ns-do-applescript
       (format "display notification %S with title \"Pomodoro\""
               (if (eq phase 'focus) "Take a break." "Back to work.")))
      (vp/sidebar--pomodoro-set (and (eq phase 'focus) 'break)))))

(defun vp/sidebar-pomodoro ()
  "Start a pomodoro: a focus, then a break. Stop it if one runs."
  (interactive)
  (vp/sidebar--pomodoro-set (and (not vp/sidebar--pomodoro) 'focus)))

(defun vp/sidebar--footer-pomodoro ()
  "The pomodoro: a dim timer when off, else the minutes left in the
color of the phase. A click on its padded box starts or stops it.
Hover colors it; `mode-line-highlight' would draw a border."
  (propertize
   (pcase-let* ((`(,phase . ,end) vp/sidebar--pomodoro)
                (face (pcase phase
                        ('focus 'vp/sidebar-claude)
                        ('break 'vp/sidebar-count)
                        (_ 'vp/sidebar-dim))))
     (concat " "
             (if phase
                 (nerd-icons-mdicon "nf-md-timer_sand" :face face)
               (nerd-icons-mdicon "nf-md-timer_outline" :face face))
             (when phase
               (propertize (format " %dm" (ceiling (- end (float-time)) 60))
                           'face face))
             " "))
   'mouse-face 'vp/sidebar-hover
   'help-echo (if vp/sidebar--pomodoro "mouse-1: stop the pomodoro"
                "mouse-1: start a pomodoro")
   'keymap (define-keymap "<mode-line> <mouse-1>" #'vp/sidebar-pomodoro)))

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
  (when-let* ((match (text-property-search-forward 'vp/sidebar nil nil t)))
    (goto-char (prop-match-beginning match))))

(defun vp/sidebar-previous ()
  "Move to the previous row."
  (interactive)
  (text-property-search-backward 'vp/sidebar nil nil t))

(defun vp/sidebar-visit ()
  "Show the buffer at point in the last used main window."
  (interactive)
  (when-let* ((buf (get-text-property (pos-bol) 'vp/sidebar)))
    (vp/sidebar--show-buffer buf)))

(defun vp/sidebar--at-event (event)
  "(BUFFER . GROUP) under EVENT: a row's buffer and its group, or nil
and the group of a tag."
  (let* ((posn (event-start event))
         (pos (posn-point posn)))
    ;; The sidebar need not be the current buffer.
    (with-current-buffer (window-buffer (posn-window posn))
      (when pos
        (if-let* ((buf (get-text-property pos 'vp/sidebar)))
            (cons buf (vp/sidebar--group buf))
          (cons nil (get-text-property pos 'vp/sidebar-group)))))))

(defun vp/sidebar-mouse-visit (event)
  "Visit the row at EVENT, or fold the group whose tag is at EVENT.
Point does not move to a tag or a gap."
  (interactive "e")
  (pcase-let ((`(,buf . ,group) (vp/sidebar--at-event event)))
    (cond (buf (mouse-set-point event)
               (vp/sidebar--show-buffer buf))
          (group (vp/sidebar--toggle group)))))

(defun vp/sidebar-mouse-kill (event)
  "Kill the buffer of the row at EVENT."
  (interactive "e")
  (when-let* ((buf (car (vp/sidebar--at-event event))))
    (kill-buffer buf)))

(defun vp/sidebar--kill-group (group)
  "Kill the listed buffers of GROUP."
  (dolist (row (alist-get group vp/sidebar--groups nil nil #'equal))
    (kill-buffer (cdr row))))

(defun vp/sidebar--finder (path)
  "Show PATH in Finder: a file selected in its folder, a folder opened."
  (if (file-directory-p path)
      (call-process "open" nil 0 nil path)
    (call-process "open" nil 0 nil "-R" path)))

(defun vp/sidebar-toggle-notes ()
  "Hide or show the *scratch* notes row."
  (interactive)
  (setq vp/sidebar-hide-notes (not vp/sidebar-hide-notes))
  (vp/sidebar--update))

(defun vp/sidebar-mouse-menu (event)
  "Pop up the actions for the row or tag at EVENT, or for the sidebar.
Only actions that clicks do not cover: visit, kill and fold have
their own mouse buttons."
  (interactive "e")
  (pcase-let* ((`(,buf . ,group) (vp/sidebar--at-event event))
               (dir (and group (vp/sidebar--group-dir group))))
    (popup-menu
     `("Sidebar"
       [,(if vp/sidebar-hide-notes "Show notes" "Hide notes") vp/sidebar-toggle-notes]
       ,@(when buf
           (let* ((short (vp/sidebar--buffer-path buf))
                  (path (expand-file-name short)))
             `("---"
               ["Copy path" (kill-new ,short)]
               ["Show in Finder" (vp/sidebar--finder ,path)
                :active ,(not (file-remote-p path))])))
       ,@(when group
           `("---"
             ["Kill group" (vp/sidebar--kill-group ,group)]
             ["Open group in Finder" (vp/sidebar--finder ,dir) :active ,(and dir t)]
             ["Dired" (progn (vp/sidebar--main-window) (dired ,dir)) :active ,(and dir t)]
             ["Magit status"
              (progn (vp/sidebar--main-window) (magit-status-setup-buffer ,dir))
              :active ,(and dir (fboundp 'magit-status-setup-buffer) t)])))
     event)))

(defun vp/sidebar-wheel (event)
  "Scroll the sidebar with the wheel EVENT, only when its rows do not fit."
  (interactive "e")
  (let ((win (posn-window (event-start event))))
    (with-current-buffer (window-buffer win)
      (unless (and (= (window-start win) (point-min))
                   (pos-visible-in-window-p (point-max) win))
        (mwheel-scroll event)))))

(defun vp/sidebar--toggle (group)
  "Fold GROUP if it is open, else open it."
  (setq vp/sidebar--folded (if (member group vp/sidebar--folded)
                               (delete group vp/sidebar--folded)
                             (cons group vp/sidebar--folded)))
  (vp/sidebar--update t))

(defun vp/sidebar-fold ()
  "Fold or open the group of the row at point in the sidebar.
Elsewhere, the group of the current buffer."
  (interactive)
  (when-let* ((buf (if (derived-mode-p 'vp/sidebar-mode)
                       (get-text-property (pos-bol) 'vp/sidebar)
                     (current-buffer)))
              ((vp/sidebar--listed-p buf))
              (group (vp/sidebar--group buf)))
    (vp/sidebar--toggle group)))

(defun vp/sidebar--neighbor (n)
  "The buffer N stops away from the current one, wrapping around.
A folded group is one stop and stays folded: it yields its most
recently used buffer."
  (when-let* ((stops (mapcan (lambda (g)
                               (let ((bufs (mapcar #'cdr (cdr g))))
                                 (if (member (car g) vp/sidebar--folded)
                                     (list bufs)
                                   (mapcar #'list bufs))))
                             vp/sidebar--groups)))
    (let* ((i (seq-position stops (current-buffer) (lambda (s b) (memq b s))))
           (stop (nth (mod (if i (+ i n) (if (> n 0) 0 -1)) (length stops)) stops)))
      (seq-find (lambda (b) (memq b stop)) (buffer-list)))))

(defun vp/sidebar--cycle (n)
  "Show the buffer N stops away in sidebar order.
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

(defun vp/sidebar-text-scale ()
  "Scale the text of the sidebar if the mouse is over it, else of the
current buffer. The last key picks the step: - smaller, 0 reset, else
larger."
  (interactive)
  (pcase-let* ((`(,frame ,x . ,y) (mouse-position))
               (win (and x (window-at x y frame))))
    (with-current-buffer (if (and win (eq (window-buffer win) (get-buffer vp/sidebar-name)))
                             vp/sidebar-name
                           (current-buffer))
      (text-scale-increase (pcase (event-basic-type last-command-event)
                             (?- -1)
                             (?0 0)
                             (_ 1))))))

(defvar-keymap vp/sidebar-mode-map
  :doc "n / e step, RET visits, g redraws. Mouse: 1 visits a row or
folds a group, 2 kills, 3 opens the menu."
  "n" #'vp/sidebar-next
  "e" #'vp/sidebar-previous
  ;; Arrows and C-n / C-p also step by row, past the spacer lines.
  "<remap> <next-line>" #'vp/sidebar-next
  "<remap> <previous-line>" #'vp/sidebar-previous
  "RET" #'vp/sidebar-visit
  "<down-mouse-1>" #'ignore             ; no drag region, no flashing
  "<drag-mouse-1>" #'ignore
  "<mouse-1>" #'vp/sidebar-mouse-visit
  "<mouse-2>" #'vp/sidebar-mouse-kill
  "<mouse-3>" #'vp/sidebar-mouse-menu
  "<wheel-up>" #'vp/sidebar-wheel
  "<wheel-down>" #'vp/sidebar-wheel
  "<wheel-left>" #'ignore
  "<wheel-right>" #'ignore
  ;; The width stays fixed. A drag of the border would shrink it to
  ;; the minimum, then signal an error for each mouse motion.
  "<vertical-line> <down-mouse-1>" #'ignore
  "<vertical-line> <drag-mouse-1>" #'ignore
  "<vertical-line> <mouse-1>" #'ignore)

(defun vp/sidebar--redraw (&rest _)
  "Redraw the sidebar."
  (vp/sidebar--update t))

(defun vp/sidebar--font-check (_win)
  "Redraw after the font size changes: the cap depends on it.
Fits the local `pre-redisplay-functions'. A text scale or a change of
the global default face (`global-text-scale-adjust') runs no hook
that tells, so each redisplay compares the width."
  (unless (eql (default-font-width) vp/sidebar--font-width)
    (setq vp/sidebar--font-width (default-font-width))
    ;; Not during redisplay.
    (run-at-time 0 nil #'vp/sidebar--redraw)))

(defun vp/sidebar--resized (win)
  "Redraw if WIN, the sidebar, changed width.
Fits the local `window-size-change-functions'. A height change, as
when the minibuffer grows, does not change the cap. A new window has
an old width of 0, but `vp/sidebar--show' drew it already."
  (unless (memq (window-old-pixel-width win) (list 0 (window-pixel-width win)))
    (vp/sidebar--redraw)))

(define-derived-mode vp/sidebar-mode special-mode "Sidebar"
  "Buffers by remote host, org, project, or directory."
  (setq-local mode-line-format '((:eval (vp/sidebar--footer)))
              ;; Rows wrap, for `vp/sidebar--cap'; a side window
              ;; truncates by default.
              truncate-lines nil
              truncate-partial-width-windows nil
              cursor-type nil           ; the focus bar shows the row
              ;; The frame border is the gutter. Rows pad one column on
              ;; each side; the left one holds the focus bar.
              left-fringe-width 0
              right-fringe-width 0
              ;; Else its map shadows the wheel keys above.
              pixel-scroll-precision-mode nil
              revert-buffer-function #'vp/sidebar--redraw)
  ;; Redraws record no undo.
  (buffer-disable-undo)
  (add-hook 'window-size-change-functions #'vp/sidebar--resized nil t)
  (add-hook 'pre-redisplay-functions #'vp/sidebar--font-check nil t)
  (add-hook 'text-scale-mode-hook #'vp/sidebar--scale-footer nil t)
  ;; Until a redraw cuts a row that a resize made too long, it wraps.
  ;; With no fringes, the continuation glyph takes a column; blank it.
  (setq buffer-display-table (make-display-table))
  (set-display-table-slot buffer-display-table 'wrap ?\s)
  (setq vp/sidebar--bar (make-overlay 1 1))
  (overlay-put vp/sidebar--bar 'display (propertize "▎" 'face 'vp/sidebar-focus))
  ;; Row motion and clicks move point.
  (add-hook 'post-command-hook #'vp/sidebar--mark nil t))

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

(defun vp/sidebar-desktop-save ()
  "Record whether the sidebar is on screen. Fits `desktop-save-hook'."
  (setq vp/sidebar-open (and (get-buffer-window vp/sidebar-name t) t)))

(defun vp/sidebar-desktop-restore ()
  "Show the sidebar again if it was on screen at the last save.
Fits `desktop-after-read-hook'."
  (when vp/sidebar-open
    (vp/sidebar--show)))

(with-eval-after-load 'desktop
  (add-to-list 'desktop-globals-to-save 'vp/sidebar-open)
  (add-to-list 'desktop-globals-to-save 'vp/sidebar--folded)
  (add-to-list 'desktop-globals-to-save 'vp/sidebar-hide-notes)
  (add-hook 'desktop-save-hook #'vp/sidebar-desktop-save))

(provide 'vp-sidebar)
;;; vp-sidebar.el ends here
