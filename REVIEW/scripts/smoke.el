;;; smoke.el --- Smoke test of the config -*- lexical-binding: t; -*-
;;; Commentary:
;; Run by smoke.sh in a sandbox, after init.  It opens a file of each
;; main mode, loads magit and the vp modules, and checks the key
;; bindings and the symbols of other packages that the config uses.
;; No language server starts, and vp-claude reads no status files.
;;; Code:

(defvar smoke-log (expand-file-name "smoke.log" user-emacs-directory))
(defvar smoke-failures 0)
(defvar vp/claude-status-dir "/nonexistent/")
(defalias 'eglot-ensure #'ignore)

(defun smoke-check (what ok)
  "Log WHAT as passed if OK is non-nil, else as failed."
  (unless ok (setq smoke-failures (1+ smoke-failures)))
  (append-to-file (format "%s  %s\n" (if ok "ok  " "FAIL") what) nil smoke-log))

(defun smoke-run ()
  "Run all checks, write `smoke-log', and exit."
  (unwind-protect
      (condition-case err
          (let ((dir (expand-file-name "smoke/" user-emacs-directory)))
            (make-directory dir t)
            ;; Major modes, and the minor modes their hooks turn on.
            (pcase-dolist (`(,file ,mode . ,minors)
                           '(("x.py" python-ts-mode flymake-mode hs-minor-mode
                              completion-preview-mode display-line-numbers-mode)
                             ("x.go" go-ts-mode flymake-mode)
                             ("x.sh" bash-ts-mode flymake-mode)
                             ("x.md" markdown-mode visual-line-mode)
                             ("README.md" gfm-mode)
                             ("x.org" org-mode org-modern-mode org-appear-mode
                              org-indent-mode visual-line-mode)
                             ("x.el" emacs-lisp-mode flymake-mode)))
              (with-current-buffer (find-file-noselect (expand-file-name file dir))
                (smoke-check (format "%s opens in %s" file mode) (eq major-mode mode))
                (dolist (minor minors)
                  (smoke-check (format "%s has %s" file minor)
                               (and (boundp minor) (symbol-value minor))))))
            ;; Libraries.
            (dolist (lib '(magit org-node vp-sidebar vp-pomodoro vp-claude ghostel
                           embark-consult dired esh-mode tramp))
              (smoke-check (format "%s loads" lib) (require lib nil t)))
            (dired dir)
            (smoke-check "dired has nerd-icons-dired-mode"
                         (bound-and-true-p nerd-icons-dired-mode))
            ;; Global modes.
            (dolist (mode '(vertico-mode marginalia-mode nerd-icons-completion-mode
                            which-key-mode desktop-save-mode recentf-mode savehist-mode
                            save-place-mode editorconfig-mode global-auto-revert-mode
                            repeat-mode winner-mode server-mode org-node-cache-mode
                            org-mem-updater-mode))
              ;; The live Emacs owns the server, so the sandbox starts none.
              (unless (eq mode 'server-mode)
                (smoke-check (format "%s is on" mode) (symbol-value mode))))
            ;; Keys.
            (pcase-dolist (`(,key . ,cmd)
                           '(("C-c a" . claude-code-ide-menu) ("C-c A" . vp/claude-resume)
                             ("C-c e" . vp/sidebar-toggle) ("C-c f" . consult-fd)
                             ("C-c s" . consult-ripgrep)
                             ("C-c l a" . eglot-code-actions) ("C-c l d" . eldoc-doc-buffer)
                             ("C-c l f" . eglot-format-buffer)
                             ("C-c l o" . eglot-code-action-organize-imports)
                             ("C-c l r" . eglot-rename)
                             ("C-c l x" . flymake-show-buffer-diagnostics)
                             ("C-c n a" . org-agenda) ("C-c n c" . org-capture)
                             ("C-c n f" . org-node-find) ("C-c n i" . org-node-insert-link)
                             ("C-c n g" . vp/notes-grep) ("C-c n b" . org-node-context-toggle)
                             ("C-c n p" . vp/new-project)
                             ("C-." . embark-act) ("M-o" . other-window)
                             ("C-x b" . consult-buffer) ("s-b" . consult-buffer)
                             ("M-y" . consult-yank-pop) ("M-g g" . consult-goto-line)
                             ("M-g i" . consult-imenu) ("M-s l" . consult-line)
                             ("M-g o" . consult-outline)
                             ("C-x k" . kill-current-buffer) ("C-x C-b" . ibuffer)
                             ("M-c" . capitalize-dwim) ("M-u" . upcase-dwim)
                             ("M-l" . downcase-dwim) ("M-S-<down>" . duplicate-dwim)
                             ("C-s-f" . toggle-frame-fullscreen)
                             ("<escape>" . keyboard-escape-quit)
                             ("C-x p t" . ghostel-project)
                             ("s-h" . windmove-left) ("s-n" . windmove-down)
                             ("s-e" . windmove-up) ("s-i" . windmove-right)
                             ("s-H" . windmove-swap-states-left)
                             ("s-N" . windmove-swap-states-down)
                             ("s-E" . windmove-swap-states-up)
                             ("s-I" . windmove-swap-states-right)
                             ("s-d" . split-window-right) ("s-D" . split-window-below)
                             ("s-w" . delete-window) ("s-o" . delete-other-windows)
                             ("s-T" . make-frame-command) ("s-W" . delete-frame)
                             ("s-O" . other-frame) ("s-t" . project-dired)
                             ("s-=" . global-text-scale-adjust)
                             ("s-l" . vp/sidebar-next-buffer)
                             ("s-u" . vp/sidebar-previous-buffer)
                             ("s-k" . vp/sidebar-kill-buffer)))
              (with-temp-buffer
                (let ((found (key-binding (kbd key) t)))
                  (smoke-check (format "%s -> %s%s" key cmd
                                       (if (eq found cmd) "" (format " (is %s)" found)))
                               (eq found cmd)))))
            (smoke-check "C-x C-z is free" (null (key-binding (kbd "C-x C-z"))))
            (dolist (key '("s-C" "s-q" "s-Q" "s-`" "s-m"))
              (smoke-check (format "%s is free" key) (null (key-binding (kbd key)))))
            (pcase-dolist (`(,map ,key . ,cmd)
                           '((dired-mode-map "h" . dired-up-directory)
                             (eshell-mode-map "C-r" . consult-history)
                             (flymake-mode-map "M-n" . flymake-goto-next-error)
                             (vertico-map "DEL" . vertico-directory-delete-char)
                             (completion-preview-active-mode-map
                              "M-f" . completion-preview-insert-word)
                             (ghostel-mode-map "<wheel-up>" . vp/ghostel-wheel)))
              (smoke-check (format "%s %s -> %s" map key cmd)
                           (eq (keymap-lookup (symbol-value map) key) cmd)))
            ;; Symbols of other packages; the -- ones are private API.
            (dolist (fn '(claude-code-ide claude-code-ide--read-instance-name
                          claude-code-ide-mcp-session-cli-pid
                          claude-code-ide-mcp-session-instance-name
                          claude-code-ide-emacs-tools-setup
                          ghostel-desktop-restore-buffer ghostel-alt-screen-p
                          ghostel-project ghostel-eshell-visual-command-mode
                          org-mem-all-entries org-mem-entry-file org-mem-entry-tags
                          org-mem-file-mtime org-node-prepend-olp
                          org-node-sort-by-file-mtime org-mindmap-mode
                          with-editor-export-editor nerd-icons-mdicon
                          nerd-icons-icon-for-buffer system-taskbar-badge color-blend))
              (smoke-check (format "function %s" fn) (fboundp fn)))
            (dolist (var '(claude-code-ide--session claude-code-ide-cli-extra-flags
                           ghostel-title ghostel-query-before-killing
                           ghostel-notification-functions org-node-file-slug-fn
                           org-mem-post-full-scan-functions
                           org-mem-post-targeted-scan-functions))
              (smoke-check (format "variable %s" var) (boundp var)))
            ;; The sidebar draws.
            (vp/sidebar-toggle)
            (redisplay)
            (smoke-check "sidebar shows rows"
                         (with-current-buffer vp/sidebar-name (> (buffer-size) 0)))
            (smoke-check "sidebar footer renders" (stringp (vp/sidebar--footer)))
            (smoke-check "agenda files are set" (consp org-agenda-files)))
        (error (smoke-check (format "no error: %S" err) nil)))
    (when-let* ((warnings (get-buffer "*Warnings*")))
      (smoke-check (format "no *Warnings*: %s"
                           (with-current-buffer warnings (buffer-string)))
                   nil))
    (append-to-file (format "%d failed\n" smoke-failures) nil smoke-log)
    (set-buffer-modified-p nil)
    (kill-emacs (min smoke-failures 1))))

(run-with-idle-timer 0.5 nil #'smoke-run)
;;; smoke.el ends here
