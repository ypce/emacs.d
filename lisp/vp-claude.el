;;; vp-claude.el --- Claude Code sessions: resume, guard, restore -*- lexical-binding: t; -*-
;;; Commentary:
;; Glue for claude-code-ide on ghostel. It reads Claude Code's own
;; files, which are not a public API:
;;   ~/.claude/projects/*/<id>.jsonl  transcripts (cwd, aiTitle)
;;   ~/.claude/sessions/<pid>.json    the session of a live process
;; and the statusLine output (see `vp/claude-status-dir').
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'claude-code-ide)

(defvar desktop-save-buffer)
(declare-function vp/sidebar-set-working "vp-sidebar")
(declare-function vp/sidebar-working-p "vp-sidebar")
(declare-function ghostel-desktop-restore-buffer "ghostel-desktop")

(defun vp/claude-buffer-setup ()
  "Guard a Claude session against kills and save it with the desktop.
claude is the terminal's own process, so the default `auto' query
never sees a running command and kills a live session without asking."
  (when (string-prefix-p "*claude-code[" (buffer-name))
    (setq-local ghostel-query-before-killing t
                desktop-save-buffer #'vp/claude-desktop-misc)
    (add-hook 'pre-command-hook #'vp/claude--interrupt nil t)
    ;; A switch to a session changes the last used one.
    (add-hook 'window-buffer-change-functions #'vp/claude--cost-schedule nil t)
    (add-hook 'window-selection-change-functions #'vp/claude--cost-schedule nil t)))

;;; Working state
;; Claude Code hooks in ~/.claude/settings.json call `vp/claude-hook'
;; through emacsclient with $PPID, the pid of the claude process.

(defun vp/claude-hook (pid state &optional tool arg description)
  "Report STATE of the session of the claude process PID.
STATE is start, stop, or tool: Claude runs TOOL on ARG, a file path,
command or pattern, with DESCRIPTION, the line Claude Code shows
for it (Bash and Agent have one). A pid of a claude outside Emacs
matches no buffer and does nothing."
  (when-let* ((buf (seq-find
                    (lambda (b)
                      (when-let* ((s (buffer-local-value 'claude-code-ide--session b)))
                        (eql (claude-code-ide-mcp-session-cli-pid s) pid)))
                    (buffer-list))))
    (vp/sidebar-set-working buf (not (eq state 'stop))
                            (and tool (vp/claude--activity tool arg description))))
  ;; A claude outside Emacs adds to today's cost too.
  (when (eq state 'stop)
    (vp/claude--cost-schedule))
  nil)

(defun vp/claude--activity (tool arg description)
  "Short text for TOOL run on ARG, or DESCRIPTION if there is one.
The text is like \"Edit init.el\". An MCP tool drops its mcp__SERVER__
prefix; a path keeps its last part."
  (if (and description (not (string-empty-p description)))
      description
    (let ((arg (car (split-string (string-trim arg) "\n"))))
      (string-trim
       (concat (car (last (split-string tool "__"))) " "
               (if (file-name-absolute-p arg) (file-name-nondirectory arg) arg))))))

(defun vp/claude--interrupt ()
  "End the working state on Esc: Claude Code runs no hook on interrupt."
  (when (and (equal (this-command-keys-vector) [escape])
             (featurep 'vp-sidebar)
             (vp/sidebar-working-p (current-buffer)))
    (vp/sidebar-set-working (current-buffer) nil)))

(defun vp/claude--json (file)
  "FILE parsed as JSON alists, or nil if it does not parse."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents file)
      (json-parse-buffer :object-type 'alist :null-object nil))))

(defun vp/claude--pid-file (buf)
  "Claude Code's pid file of the session in BUF, parsed, or nil."
  (when-let* ((session (buffer-local-value 'claude-code-ide--session buf))
              (pid (claude-code-ide-mcp-session-cli-pid session)))
    (vp/claude--json (format "~/.claude/sessions/%s.json" pid))))

(defvar-local vp/claude--desktop-misc nil
  "The last (ID DIR INSTANCE) that `vp/claude-desktop-misc' read.")

(defun vp/claude-desktop-misc (_dirname)
  "This session as (ID DIR INSTANCE), from Claude Code's pid file.
At exit the pid file or the session can already be gone, so an
unreadable file gives the last value that the desktop auto-save read.
An error would stop the whole desktop save."
  (if-let* ((s (vp/claude--pid-file (current-buffer))))
      (setq vp/claude--desktop-misc
            (list (alist-get 'sessionId s) (alist-get 'cwd s)
                  (claude-code-ide-mcp-session-instance-name claude-code-ide--session)))
    vp/claude--desktop-misc))

(defun vp/claude-desktop-restore (file name misc)
  "Resume the session in MISC, (ID DIR INSTANCE), without showing it.
Return the new buffer; the frameset restore puts it in its window.
It replaces ghostel's handler, so a terminal that is no session, by
its NAME, goes to that one with FILE."
  (pcase-let ((`(,id ,dir ,instance) misc))
    (if (not (string-prefix-p "*claude-code[" name))
        (ghostel-desktop-restore-buffer file name misc)
      (when (and id (file-directory-p dir))
        (let ((display-buffer-overriding-action
               '(display-buffer-no-window (allow-no-window . t)))
              ;; The prefix forces the name prompt, which claude-code-ide
              ;; skips for a project's first instance; the stub answers it.
              (current-prefix-arg '(4))
              (before (buffer-list)))
          (cl-letf (((symbol-function 'claude-code-ide--read-instance-name)
                     (lambda (&rest _) instance)))
            (vp/claude--start dir id))
          (seq-find (lambda (b) (and (not (memq b before))
                                     (buffer-local-value 'claude-code-ide--session b)))
                    (buffer-list)))))))

(defun vp/claude--start (dir id)
  "Start claude-code-ide in DIR, resuming session ID.
Claude Code resumes a session only from its own cwd, so start there,
not at the project root."
  (let ((default-directory (file-name-as-directory dir))
        (project-find-functions nil)
        (claude-code-ide-cli-extra-flags
         (string-join (list claude-code-ide-cli-extra-flags "--resume" id) " ")))
    (claude-code-ide)))

(defun vp/claude--field (key backward)
  "Decoded JSON string KEY, searched BACKWARD or forward from point."
  (when (funcall (if backward #'re-search-backward #'re-search-forward)
                 (format "\"%s\":\\(\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\)" key) nil t)
    (json-parse-string (match-string 1))))

(defun vp/claude--sessions ()
  "Saved Claude Code sessions, newest first, as (LABEL ID . DIR).
The transcript head has the cwd; the newest title is near its end.
A session whose cwd is gone is struck through."
  (let (rows)
    (pcase-dolist (`(,f . ,attrs)
                   (sort (mapcar (lambda (f) (cons f (file-attributes f)))
                                 (file-expand-wildcards "~/.claude/projects/*/*.jsonl"))
                         :key (lambda (fa) (file-attribute-modification-time (cdr fa)))
                         :reverse t))
      (with-temp-buffer
        (insert-file-contents f nil 0 65536)
        (when-let* ((dir (vp/claude--field "cwd" nil)))
          (let ((size (file-attribute-size attrs)))
            (erase-buffer)
            (insert-file-contents f nil (max 0 (- size 262144)) size)
            (goto-char (point-max))
            (push (cons (format "%s  %s  %s"
                                (format-time-string
                                 "%m-%d %H:%M" (file-attribute-modification-time attrs))
                                (propertize
                                 (or (vp/claude--field "aiTitle" t) "untitled")
                                 'face (and (not (file-directory-p dir))
                                            '(:strike-through t)))
                                (propertize (abbreviate-file-name dir) 'face 'shadow))
                        (cons (file-name-base f) dir))
                  rows)))))
    (nreverse rows)))

(defun vp/claude-resume ()
  "Resume a saved Claude Code session from any directory."
  (interactive)
  (let* ((rows (vp/claude--sessions))
         (pick (cdr (assoc (completing-read
                            "Resume: "
                            (completion-table-with-metadata
                             rows '((display-sort-function . identity)))
                            nil t)
                           rows))))
    (unless pick
      (user-error "No session"))
    (unless (file-directory-p (cdr pick))
      (user-error "Directory is gone: %s" (cdr pick)))
    (vp/claude--start (cdr pick) (car pick))))

;;; Cost
;; The statusLine command etc/claude-status.sh keeps the
;; last status of each session here. Its header tells what .prior and
;; .day hold. A Stop hook and a switch to a session reread it.

(defvar vp/claude-status-dir "~/.cache/claude-status/")

(defvar vp/claude--cost nil
  "The costs in USD as (SESSION . TODAY).
SESSION is the cost of the last used session, or nil; TODAY is the
cost of all sessions today.")

(defvar vp/claude--cost-timer nil)

(defun vp/claude--cost-schedule (&rest _)
  "Update the cost in 2 s.
The status line can write after the Stop hook, and switches come in
bursts."
  (when vp/claude--cost-timer
    (cancel-timer vp/claude--cost-timer))
  (setq vp/claude--cost-timer (run-with-timer 2 nil #'vp/claude--cost-update)))

(defun vp/claude--cost-update ()
  "Read the costs into `vp/claude--cost'."
  (when (file-directory-p vp/claude-status-dir)
    (let* ((day (format-time-string "%F"))
           (last (seq-find (lambda (b) (buffer-local-value 'claude-code-ide--session b))
                           (buffer-list)))
           (id (and last (alist-get 'sessionId (vp/claude--pid-file last))))
           (session nil)
           (today 0))
      ;; One file per session: parse only today's and the last one.
      (dolist (f (directory-files vp/claude-status-dir t "\\.json\\'"))
        (let ((mtime (file-attribute-modification-time (file-attributes f))))
          (cond
           ((or (equal (file-name-base f) id)
                (equal day (format-time-string "%F" mtime)))
            (let-alist (vp/claude--json f)
              (when (and (equal .day.date day) .cost.total_cost_usd)
                (setq today (+ today (- .cost.total_cost_usd .day.base))))
              (when (equal .session_id id)
                (setq session (+ (or .cost.total_cost_usd 0) (or .prior 0))))))
           ;; A resume after 30 idle days restarts the session total at 0.
           ((time-less-p mtime (time-subtract nil (* 30 24 3600)))
            (delete-file f)))))
      (unless (equal (cons session today) vp/claude--cost)
        (setq vp/claude--cost (cons session today))
        (force-mode-line-update t)))))

(defun vp/claude--usd (x)
  "X dollars, with cents below $10."
  (format (if (< x 10) "$%.2f" "$%.0f") x))

(defun vp/claude-footer-cost ()
  "Sidebar footer segment: the cost of the last used session, then of today."
  (pcase-let ((`(,session . ,today) vp/claude--cost))
    (when (and today (> today 0))
      (propertize
       (concat (and session (concat (vp/claude--usd session) " · "))
               (propertize (vp/claude--usd today) 'face 'shadow))
       'help-echo (format "Claude cost: %s session, %s today"
                          (if session (vp/claude--usd session) "no")
                          (vp/claude--usd today))))))

(vp/claude--cost-update)
(with-eval-after-load 'vp-sidebar
  (add-hook 'vp/sidebar-footer-functions #'vp/claude-footer-cost))

(provide 'vp-claude)
;;; vp-claude.el ends here
