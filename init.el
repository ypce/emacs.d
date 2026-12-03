;;; init.el --- init -*- lexical-binding: t; -*-
;;; Commentary:
;; Built-in-first config.
;;; Code:

;;; PATH -----
;; A Dock or launchd start gets only the system PATH: add the nix
;; profile (claude), Homebrew, and ~/.local/bin. A directory that is
;; on the PATH already (emacs-plus) keeps its place.
(dolist (dir (reverse (list (concat "/etc/profiles/per-user/" user-login-name "/bin")
                            "/opt/homebrew/bin"
                            (expand-file-name "~/.local/bin"))))
  (when (and (file-directory-p dir) (not (member dir exec-path)))
    (push dir exec-path)
    (setenv "PATH" (concat dir ":" (getenv "PATH")))))

;; Claude sessions in Emacs must not inherit a parent session's env.
(setq process-environment
      (seq-remove (lambda (v) (string-match-p "\\`\\(CLAUDE\\|AI_AGENT=\\)" v))
                  process-environment))

;;; Server -----
;; Child processes (Claude Code's C-g, git) edit in this Emacs, and
;; emacsclient --eval hot-patches it.
(setenv "EDITOR" "emacsclient")
(use-package server
  :ensure nil
  :functions server-running-p
  :config
  (unless (server-running-p) (server-start)))


;;; Packages -----
(require 'use-package)

;; package.el loads only to install: it costs ~200 ms per start.
(use-package package
  :ensure nil
  :defer t
  :config
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t))

(setopt use-package-always-ensure t)
;; The stock ensure loads package.el to check what is installed.
(setopt use-package-ensure-function
        (lambda (name args state &rest _)
          (unless (and (eq (car args) t)
                       (memq (use-package-as-symbol name) package-activated-list))
            (use-package-ensure-elpa name args state))))

;; The vp-* modules. Not user-lisp/: its scrape costs 150 ms per start.
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))


;;; Mode line -----
;; " -branch" or " :branch": the branch starts at index 2.
(setopt vc-display-status 'no-backend)

(defconst vp/mode-line
  '((:eval (cond (buffer-read-only    (propertize " ⊘" 'face 'shadow))
                 ((buffer-modified-p) (propertize " ●" 'face 'error))
                 (t                   (propertize " ○" 'face 'shadow))))
    "  "
    (:propertize "%b" face (font-lock-constant-face bold))
    "  "
    (:propertize " %l:%c %p" face shadow)
    (:eval (when (and vc-mode buffer-file-name)
             (concat (propertize "  ⎇ " 'face 'shadow)
                     (propertize (substring-no-properties vc-mode 2)
                                 'face 'font-lock-keyword-face))))
    mode-line-format-right-align
    (:propertize (" " mode-name " ") face font-lock-function-name-face)
    " "
    mode-line-misc-info
    " "))


;;; Basic Emacs options -----
(use-package emacs
  :ensure nil
  :hook ((prog-mode . display-line-numbers-mode)
         ((prog-mode text-mode) . electric-pair-local-mode)
         (prog-mode . hs-minor-mode))
  :bind (("M-o" . other-window)
         ("<remap> <capitalize-word>" . capitalize-dwim)
         ("<remap> <upcase-word>" . upcase-dwim)
         ("<remap> <downcase-word>" . downcase-dwim)
         ("M-S-<down>" . duplicate-dwim)
         ("C-s-f" . toggle-frame-fullscreen)
         ("<escape>" . keyboard-escape-quit)
         ("<remap> <kill-buffer>" . kill-current-buffer)
         ("<remap> <list-buffers>" . ibuffer))
  :init
  ;; Not null-device: custom-save-all reads the file back and aborts.
  (setq custom-file (file-name-concat temporary-file-directory "emacs-custom.el"))
  :custom
  (use-short-answers t)
  (scroll-conservatively 101)
  (scroll-error-top-bottom t)
  (help-window-select t)
  (help-window-keep-selected t)
  (backup-by-copying t)
  (backup-directory-alist `(("." . ,(file-name-concat user-emacs-directory "backup/"))))
  (create-lockfiles nil)
  (delete-by-moving-to-trash t)
  (initial-major-mode 'text-mode)
  (initial-buffer-choice t)
  ;; *scratch* is the persistent scratchpad (file: notes).
  (remember-notes-buffer-name "*scratch*")
  ;; Else startup writes it into empty notes, and they save it.
  (initial-scratch-message nil)
  (kill-region-dwim 'emacs-word)
  (ring-bell-function 'ignore)
  (uniquify-buffer-name-style 'forward)
  (isearch-lazy-count t)
  (lazy-count-prefix-format "(%s/%s) ")
  (isearch-allow-motion t)
  (isearch-repeat-on-direction-change t)
  ;; "def foo" finds "def very_long_foo"; M-s SPC toggles it off.
  (search-whitespace-regexp ".*?")
  (sentence-end-double-space nil)
  (save-interprogram-paste-before-kill t)
  (kill-do-not-save-duplicates t)
  (tab-always-indent 'complete)
  (switch-to-buffer-obey-display-actions t)
  (ffap-machine-p-known 'reject)   ; never ping hostnames at point
  (ns-click-through nil)   ; the focus click does not also act
  ;; :custom, not setq: only the setter restarts show-paren-mode.
  (show-paren-delay 0.05)
  (show-paren-context-when-offscreen 'overlay)
  (view-read-only t)
  ;; TAB folds only on a block-start line.
  (hs-cycle-filter 'hs-hideable-block-p)
  (hs-show-indicators t)
  (quit-window-kill-buffer '(help-mode))
  ;; Flymake byte-compiles only trusted Lisp files.
  (trusted-content (list (abbreviate-file-name
                          (expand-file-name "lisp/" user-emacs-directory))))
  :config
  (setq-default truncate-lines t
                display-line-numbers-width 3
                indent-tabs-mode nil
                fill-column 100
                tab-width 4
                mode-line-format vp/mode-line)

  (auto-save-visited-mode 1)
  (remember-notes)
  (menu-bar-mode -1)
  (winner-mode 1)
  (undelete-frame-mode 1)
  (repeat-mode 1)
  (pixel-scroll-precision-mode 1)
  ;; No right fringe (early-init.el): mark cut lines with a dim ….
  (prettify-special-glyphs-mode 1)
  (set-display-table-slot standard-display-table 'truncation
                          (make-glyph-code ?… 'special-glyphs)))

(keymap-global-unset "C-x C-z")   ; suspend-frame, too easy to fat-finger


;;; Theme + Font -----
;; Vendored Dracula Pro, stripped to the faces this config uses.
(add-to-list 'custom-theme-load-path (expand-file-name "themes" user-emacs-directory))
(load-theme 'dracula-pro-pro t)

(set-face-attribute 'default nil
                    :family "AeonikMono Nerd Font Mono" :weight 'light :height 200)

;; "Monospace" resolves to a proportional font on macOS.
(set-face-attribute 'fixed-pitch nil :family 'unspecified :inherit 'default)


;;; Saving + Recent -----
;; So C-x b lists the dirs visited in dired and eshell.
(defun vp/recentf-track-dir ()
  "Add the current directory to `recentf-list'."
  ;; The desktop restores dired buffers before recentf loads.
  (when (bound-and-true-p recentf-mode)
    (recentf-add-file default-directory)))

(add-hook 'dired-mode-hook #'vp/recentf-track-dir)
(add-hook 'eshell-directory-change-hook #'vp/recentf-track-dir)

(use-package recentf
  :ensure nil
  :functions recentf-add-file
  :hook (after-init . recentf-mode)
  :custom
  (recentf-max-saved-items 300)
  (recentf-autosave-interval 300)   ; a session runs for weeks
  (recentf-show-messages nil)
  ;; pass decrypts entries into temp dirs.
  (recentf-exclude '("\\`/\\(private/\\)?\\(tmp\\|var/folders\\)/" "/\\.git/")))

(use-package savehist
  :ensure nil
  :hook (after-init . savehist-mode)
  :custom (savehist-additional-variables '(search-ring regexp-search-ring)))

;; Ships with Homebrew pass. Works inside a password prompt (recursive
;; minibuffers), then C-y.
(use-package password-store
  :ensure nil
  :commands (password-store-copy password-store-copy-field))

(use-package saveplace
  :ensure nil
  :hook (after-init . save-place-mode)
  :custom (save-place-autosave-interval 300))


;;; Completions (vertico + consult) -----
(use-package minibuffer
  :ensure nil
  :custom
  (enable-recursive-minibuffers t)
  :config
  (minibuffer-depth-indicate-mode 1))

(use-package vertico
  :custom (vertico-count 20)
  :config
  (vertico-mode 1)
  ;; Vertico wraps an input line past 80% of the width (long OneDrive
  ;; paths). Keep it one line: only that line scrolls, not the list.
  (cl-defmethod vertico--resize-window :after (_height)
    (setq-local truncate-lines t
                auto-hscroll-mode 'current-line)))

;; Bundled with vertico.
(use-package vertico-directory
  :ensure nil
  :after vertico
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy)
  :bind (:map vertico-map
         ("DEL" . vertico-directory-delete-char)
         ("M-DEL" . vertico-directory-delete-word)))

;; Descriptions in vertico lists, and so in the embark action list.
(use-package marginalia
  :config (marginalia-mode 1))

;; Actions on the thing at point or the minibuffer candidate.
;; C-. lists the actions as a vertico prompt: type to narrow, RET to act.
;; @ then a key acts at once.
(use-package embark
  :bind ("C-." . embark-act)
  :custom
  (embark-prompter #'embark-completing-read-prompter)
  ;; Not the mixed indicator: its key list window is redundant here.
  (embark-indicators '(embark-minimal-indicator embark-highlight-indicator
                       embark-isearch-highlight-indicator)))

;; E (export) on consult results gives a grep or dired buffer; embark
;; warns without it.
(use-package embark-consult
  :after (embark consult))

(use-package consult
  :bind (("<remap> <switch-to-buffer>" . consult-buffer)
         ("s-b" . consult-buffer)   ; ghostel sends C-x to the TUI
         ("<remap> <yank-pop>" . consult-yank-pop)
         ("<remap> <goto-line>" . consult-goto-line)
         ("<remap> <imenu>" . consult-imenu)
         ("M-s l" . consult-line)
         ("M-g o" . consult-outline))
  :custom
  (completion-in-region-function #'consult-completion-in-region)
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref))

(use-package orderless
  :defer t   ; the style and its functions are autoloaded
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (orderless-expand-substring nil))

(use-package completion-preview
  :ensure nil
  :hook ((prog-mode text-mode) . completion-preview-mode)
  :bind (:map completion-preview-active-mode-map
         ("M-f" . completion-preview-insert-word)))

(when (executable-find "rg")
  (setopt xref-search-program 'ripgrep))


;;; Keys (C-c) -----
;; User commands live on C-c <letter>, which the conventions reserve
;; for users. Modes own C-c with punctuation or control keys.
(defvar-keymap vp/code-map
  :doc "Code commands on C-c l (eglot, eldoc, flymake)."
  "a" '("code actions"     . eglot-code-actions)
  "d" '("doc at point"     . eldoc-doc-buffer)
  "f" '("format buffer"    . eglot-format-buffer)
  "o" '("organize imports" . eglot-code-action-organize-imports)
  "r" '("rename symbol"    . eglot-rename)
  "x" '("diagnostics"      . flymake-show-buffer-diagnostics))

(defvar-keymap vp/notes-map
  :doc "Notes and org commands on C-c n."
  "a" '("agenda"             . org-agenda)
  "c" '("capture (menu)"     . org-capture)
  "f" '("find/create note"   . org-node-find)
  "i" '("insert link"        . org-node-insert-link)
  "g" '("grep notes"         . vp/notes-grep)
  "b" '("backlinks/context"  . org-node-context-toggle)
  "p" '("new project hub"    . vp/new-project))

;; Shells open at the project root: C-x p e eshell, C-x p t ghostel.
(keymap-set project-prefix-map "t" #'ghostel-project)

(define-keymap :keymap mode-specific-map
  "a" '("claude"      . claude-code-ide-menu)
  "A" '("resume claude" . vp/claude-resume)
  "e" '("sidebar"     . vp/sidebar-toggle)
  "f" '("find file (fd)" . consult-fd)
  "l" (cons "code" vp/code-map)       ; l for LSP
  "n" (cons "notes" vp/notes-map)
  "s" '("search (rg)" . consult-ripgrep))


;;; Dired -----
(use-package dired
  :ensure nil
  :hook ((dired-mode . dired-hide-details-mode)
         (dired-mode . hl-line-mode))
  :bind (:map dired-mode-map
         ("h" . dired-up-directory)
         ("<mouse-2>" . dired-mouse-find-file))
  :init
  ;; BSD ls lacks -v and dirs-first; ls-lisp avoids coreutils.
  (setopt ls-lisp-use-insert-directory-program nil
          ls-lisp-dirs-first t)
  :custom
  (dired-listing-switches "-alhv")
  (dired-hide-details-hide-absolute-location t)
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-dwim-target t)
  (dired-isearch-filenames 'dwim)
  (dired-auto-revert-buffer 'dired-directory-changed-p)
  (dired-recursive-copies 'always)
  (dired-mouse-drag-files t)
  (dired-vc-rename-file t)
  (dired-create-destination-dirs 'ask))

(use-package nerd-icons
  :custom (nerd-icons-font-family "AeonikMono Nerd Font Mono"))

(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-completion
  :after nerd-icons
  :config (nerd-icons-completion-mode 1))


;;; Programming -----
(use-package treesit
  :ensure nil
  :when (treesit-available-p)
  ;; Not :custom: it loads treesit with a message in the echo area.
  :config
  ;; Needs git and a C compiler. Each mode pins its grammar source.
  (setopt treesit-auto-install-grammar 'always
          treesit-enabled-modes
          '(python-ts-mode bash-ts-mode go-ts-mode go-mod-ts-mode)))

(use-package eglot
  :ensure nil
  :functions (eglot-managed-p eglot-format-buffer)
  :hook ((python-ts-mode
          go-ts-mode
          bash-ts-mode
          markdown-mode) . eglot-ensure)
  :custom
  (eglot-autoshutdown t)
  (eglot-extend-to-xref t)
  (eglot-events-buffer-config '(:size 0)))

(use-package eldoc
  :ensure nil
  :custom
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-help-at-pt t))

(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode)
  :bind (:map flymake-mode-map
         ("M-n" . flymake-goto-next-error)
         ("M-p" . flymake-goto-prev-error)))

;; Must equal tab-width.
(setopt go-ts-indent-offset 4)

;; User saves only: auto-save-visited-mode saves with this-command nil.
(defun vp/eglot-format-on-save ()
  "Format the buffer with eglot before a user save, when a server is attached."
  (when (and this-command (eglot-managed-p))
    (eglot-format-buffer)))

(defun vp/go-format-on-save ()
  "Format this buffer with eglot before each user save."
  (add-hook 'before-save-hook #'vp/eglot-format-on-save nil t))
(add-hook 'go-ts-mode-hook #'vp/go-format-on-save)

(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  :hook ((markdown-mode . visual-line-mode)
         (markdown-mode . visual-wrap-prefix-mode))
  :custom
  (markdown-fontify-code-blocks-natively t)
  ;; Renders ```mermaid fences to inline SVG with mmdc.
  (markdown-command (concat "pandoc --lua-filter="
                            (expand-file-name "pandoc/mermaid-inline.lua"
                                              user-emacs-directory)))
  (markdown-split-window-direction 'right)
  ;; Vendored, so the preview works offline.
  (markdown-css-paths
   (mapcar (lambda (f) (concat "file://" (expand-file-name f user-emacs-directory)))
           '("assets/foghorn.css" "assets/foghorn-overrides.css"))))

(use-package editorconfig
  :ensure nil
  :hook (after-init . editorconfig-mode))


;;; Version Control -----
;; Not magit-auto-revert: its per-buffer git probe slows every file open.
(setopt auto-revert-avoid-polling t)
(global-auto-revert-mode 1)

(use-package magit
  ;; Idle, not on demand: git-commit-mode for an outside `git commit'
  ;; (eshell, ghostel) needs the find-file hook that loading installs.
  :defer 1
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))


;;; Windows, frames (super tier) -----
;; i3-style on super: Colemak hnei moves between windows, shift moves
;; the window itself. Lowercase is buffers (sidebar), uppercase frames.
(use-package windmove
  :ensure nil
  :bind (("s-h" . windmove-left)
         ("s-n" . windmove-down)
         ("s-e" . windmove-up)
         ("s-i" . windmove-right)
         ("s-H" . windmove-swap-states-left)
         ("s-N" . windmove-swap-states-down)
         ("s-E" . windmove-swap-states-up)
         ("s-I" . windmove-swap-states-right)))

;; iTerm convention.
(keymap-global-set "s-d" #'split-window-right)
(keymap-global-set "s-D" #'split-window-below)
(keymap-global-set "s-w" #'delete-window)
(keymap-global-set "s-o" #'delete-other-windows)   ; "only"
(keymap-global-set "s-T" #'make-frame-command)
(keymap-global-set "s-W" #'delete-frame)
(keymap-global-set "s-O" #'other-frame)
(keymap-global-set "s-t" #'project-dired)
;; All buffers, the sidebar too; the last key picks the step.
(dolist (key '("s-=" "s-+" "s--" "s-0"))
  (keymap-global-set key #'global-text-scale-adjust))
;; Defaults of the macOS port that repeat a C- or M- key. s-C, the
;; color panel, can freeze Emacs when it closes.
(dolist (key '("s-C" "s-q" "s-S" "s-p" "s-," "s-&" "s-^" "s-`" "s-~" "s-'"
               "s-g" "s-F" "s-j" "s-L" "s-|" "s-M" "s-?" "s-:" "s-y" "s-m"
               "s-<left>" "s-<right>" "s-<kp-bar>"))
  (keymap-global-unset key))

;;; Buffer sidebar -----
;; The Dock badge counts the buffers that wait for input.
(system-taskbar-mode 1)

;; Super keys pass through ghostel, so they work in Claude sessions.
(use-package vp-sidebar
  :ensure nil
  :commands (vp/sidebar-toggle
             vp/sidebar-attention-mark
             vp/sidebar-set-working
             vp/sidebar-desktop-restore)
  :bind (("s-l" . vp/sidebar-next-buffer)
         ("s-u" . vp/sidebar-previous-buffer)
         ("s-k" . vp/sidebar-kill-buffer)))

;; Its segment in the sidebar footer.
(use-package vp-pomodoro
  :ensure nil
  :after vp-sidebar)


;;; Org -----
(setopt org-directory (file-truename "~/Notes"))

(defvar org-directory)
(defvar org-agenda-files)
(defun vp/all-org-files ()
  "All org files under `org-directory' except archive/ (refile targets)."
  (directory-files-recursively
   org-directory "\\.org\\'" nil
   (lambda (dir) (not (string= (file-name-nondirectory dir) "archive")))))

(defun vp/refresh-agenda-files (&rest _)
  "Set `org-agenda-files' to inbox.org, agenda.org and the :agenda: files.
Notes with no :agenda: filetag stay out of the agenda but remain
searchable (C-c n f, C-c n g)."
  (interactive)
  (setq org-agenda-files
        (delete-dups
         (append
          (list (expand-file-name "inbox.org" org-directory)
                (expand-file-name "agenda.org" org-directory))
          (when (fboundp 'org-mem-all-entries)
            (mapcar #'org-mem-entry-file
                    (seq-filter
                     (lambda (e) (member "agenda" (org-mem-entry-tags e)))
                     (org-mem-all-entries))))))))

(use-package org
  :ensure nil
  ;; org-indent-mode (org-startup-indented) sets the wrap prefixes.
  :hook (org-mode . visual-line-mode)
  :custom
  (org-ellipsis " ⤵")
  (org-startup-indented t)
  (org-startup-folded 'content)
  (org-hide-emphasis-markers t)
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-tags-column 0)
  (org-fold-catch-invisible-edits 'show-and-error)
  (org-special-ctrl-a/e t)
  (org-return-follows-link t)
  (org-insert-heading-respect-content t)
  (org-agenda-inhibit-startup t)
  ;; inbox.org and agenda.org appear on first capture.
  (org-agenda-skip-unavailable-files t)
  (org-agenda-window-setup 'current-window)
  (org-src-window-setup 'current-window)
  (org-agenda-hide-tags-regexp "\\`agenda\\'")
  (org-agenda-block-separator ?─)
  (org-agenda-skip-scheduled-if-done t)
  (org-agenda-skip-deadline-if-done t)
  :config
  (make-directory org-directory t)
  ;; Not <file>.org_archive: only *.org is indexed and greppable.
  (setopt org-archive-location (concat org-directory "/archive/%s::"))
  (vp/refresh-agenda-files)

  (setopt org-agenda-custom-commands
        `(("o" "Overview: today · next · waiting · inbox"
           ((agenda "" ((org-agenda-span 'day)
                        (org-agenda-overriding-header "Today")))
            (todo "NEXT" ((org-agenda-overriding-header "Next")))
            (todo "WAIT" ((org-agenda-overriding-header "Waiting")))
            (todo "TODO"
                  ((org-agenda-files (list ,(expand-file-name "inbox.org" org-directory)))
                   (org-agenda-overriding-header "Inbox")))))))

  (setopt org-todo-keywords
          '((sequence "TODO(t)" "NEXT(n)" "WAIT(w)" "|" "DONE(d)" "CANCELLED(c)")))

  (setopt org-todo-keyword-faces
        '(("NEXT"      . (:inherit success :weight bold))
          ("WAIT"      . (:inherit warning))
          ("CANCELLED" . (:inherit shadow :strike-through t))))

  (setopt org-capture-templates
        `(("i" "Inbox" entry
           (file ,(expand-file-name "inbox.org" org-directory))
           "* TODO %?\n/Captured/ %U\n")

          ("m" "Meeting" entry
           (file+headline ,(expand-file-name "agenda.org" org-directory) "Meetings")
           ,(concat "* %? :meeting:\n"
                    "<%<%Y-%m-%d %a %H:00>>\n\n"
                    "** Attendees\n\n"
                    "** Notes\n\n"
                    "** Actions\n"))

          ("e" "Event" entry
           (file+headline ,(expand-file-name "agenda.org" org-directory) "Events")
           "* %?\n<%<%Y-%m-%d %a %H:00>>")))

  (setopt org-refile-targets '((vp/all-org-files :maxlevel . 3))
          org-refile-use-outline-path 'file
          org-outline-path-complete-in-steps nil)

  (add-hook 'org-capture-mode-hook #'delete-other-windows))

;;; Org visuals -----
(use-package org-modern
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda))
  :custom
  (org-modern-star 'replace)
  (org-modern-replace-stars "❯")
  (org-modern-list '((?* . "•") (?+ . "›") (?- . "–")))
  (org-modern-checkbox '((?X . "✓") (?\s . "☐") (?- . "–")))
  ;; No pill labels: plain keywords in `org-todo-keyword-faces'.
  (org-modern-todo nil)
  (org-modern-tag nil)
  (org-modern-timestamp nil))

(use-package org-appear
  :hook (org-mode . org-appear-mode)
  :custom
  (org-appear-autolinks t)
  (org-appear-autosubmarkers t))


;;; Org Node (notes) -----
(defun vp/org-node-affix (node title)
  "Affix TITLE of NODE: outline path, then tags and file date at the right.
The date is the file's last change; org-mem updates it on save."
  (let ((info (string-join
               (delq nil (list (and (org-mem-entry-tags node)
                                    (string-join (org-mem-entry-tags node) ","))
                               (format-time-string
                                "%Y-%m-%d" (org-mem-file-mtime node))))
               " ")))
    (list title
          (cadr (org-node-prepend-olp node title))
          (concat " "   ; a gap when the title reaches the right edge
                  (propertize " " 'display
                              `(space :align-to (- right ,(1+ (string-width info)))))
                  (propertize info 'face 'completions-annotations)))))

(use-package org-node
  :after org   ; load with org so the indexing modes start
  :functions (org-mem-all-entries org-mem-entry-file org-mem-entry-tags
              org-mem-file-mtime org-node-prepend-olp)
  :custom
  ;; Watch dirs are re-walked on the main thread; big trees stutter.
  (org-mem-watch-dirs (list org-directory))
  (org-node-file-directory-ask (file-name-concat org-directory "topics"))
  (org-node-display-sort-fn #'org-node-sort-by-file-mtime)
  (org-node-affixation-fn #'vp/org-node-affix)
  (org-node-alter-candidates t)   ; search matches tags and date too
  :config
  (make-directory org-node-file-directory-ask t)
  (org-mem-updater-mode)
  (org-node-cache-mode)
  (add-hook 'org-mem-post-full-scan-functions #'vp/refresh-agenda-files)
  (add-hook 'org-mem-post-targeted-scan-functions #'vp/refresh-agenda-files))

;; Its TAB, M-arrow and C-c C-c hooks search the buffer for a block on
;; each press, so turn it on only where a block exists. Insert a block
;; with C-c C-, m, then revert (C-x x g) to turn the mode on.
(defun vp/org-mindmap-maybe ()
  "Turn on `org-mindmap-mode' if the buffer has a mindmap block."
  (when (save-excursion
          (goto-char (point-min))
          (re-search-forward "^[ \t]*#\\+begin_mindmap\\b" nil t))
    (org-mindmap-mode 1)))

(use-package org-mindmap
  :after org   ; loads the C-c C-, m template
  :functions org-mindmap-mode
  :config (add-hook 'org-mode-hook #'vp/org-mindmap-maybe))

(defun vp/new-project (title)
  "Create the project hub projects/TITLE.org from the policy skeleton.
Open the hub if it already exists."
  (interactive "sProject title: ")
  (require 'org)   ; loads org-node
  (let* ((dir (file-name-concat org-directory "projects"))
         (file (file-name-concat
                dir (concat (funcall org-node-file-slug-fn title) ".org"))))
    (make-directory dir t)
    (find-file file)
    (when (= (buffer-size) 0)
      (insert ":PROPERTIES:\n"
              ":ID:       " (org-id-new) "\n"
              ":END:\n"
              "#+title: " title "\n"
              "#+filetags: :agenda:\n"
              "- dirs :: \n"
              "* Tasks\n\n"
              "* Log\n")
      ;; Save so org-mem indexes the hub and the agenda picks it up.
      (save-buffer))))

(defun vp/notes-grep ()
  "Live ripgrep over all notes."
  (interactive)
  (consult-ripgrep org-directory))


;;; Claude Code -----
(use-package ghostel
  :defer t
  :functions ghostel-alt-screen-p
  :custom
  ;; Outside elpa/ so package upgrades can't clobber a loaded module.
  (ghostel-module-directory (expand-file-name "ghostel/" user-emacs-directory))
  (ghostel-module-auto-install 'download)
  (ghostel-timer-delay 0.016)   ; 60 fps while output streams; 30 by default
  ;; The 0.0 default crushes tall symbols (⏵ ⏸).
  (ghostel-glyph-scale-floor 0.8)
  ;; A second, smaller frame on a session must not shrink the terminal.
  (window-adjust-process-window-size-function
   #'window-adjust-process-window-size-largest)
  :config
  ;; OSC 9 from a TUI that needs input. Desktop notifications still fire.
  (add-hook 'ghostel-notification-functions #'vp/sidebar-attention-mark)
  ;; On the alternate screen a wheel event can reach Emacs scrolling,
  ;; which moves the grid off the window until the TUI next redraws:
  ;; - in the text area, when the TUI does not track the mouse;
  ;; - over the mode line or fringe always: ghostel intercepts only
  ;;   bare wheel events.
  ;; The local nil stops the global mode's map shadowing these.
  (add-hook 'ghostel-mode-hook #'vp/ghostel-no-precision-scroll)
  (dolist (area '("" "<mode-line> " "<left-fringe> "))
    (dolist (wheel '("<wheel-up>" "<wheel-down>"))
      (keymap-set ghostel-mode-map (concat area wheel) #'vp/ghostel-wheel))))

(defun vp/ghostel-no-precision-scroll ()
  "Turn off `pixel-scroll-precision-mode' in this buffer."
  (setq-local pixel-scroll-precision-mode nil))

(declare-function pixel-scroll-precision "pixel-scroll")
(defun vp/ghostel-wheel (event)
  "Scroll the scrollback smoothly; ignore EVENT on the alternate screen."
  (interactive "e")
  (unless (ghostel-alt-screen-p)
    (pixel-scroll-precision event)))

(declare-function claude-code-ide--cleanup-all-sessions "claude-code-ide")
(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :commands claude-code-ide-menu
  :custom
  (claude-code-ide-terminal-backend 'ghostel)
  (claude-code-ide-use-side-window nil)
  :config
  (claude-code-ide-emacs-tools-setup)
  ;; The desktop saves the session buffers before this kills them.
  (remove-hook 'kill-emacs-hook #'claude-code-ide--cleanup-all-sessions)
  (add-hook 'kill-emacs-hook #'claude-code-ide--cleanup-all-sessions 90)
  (add-to-list 'display-buffer-alist
               '("\\`\\*claude-code\\[" (display-buffer-full-frame)))
  (add-hook 'ghostel-mode-hook #'vp/claude-buffer-setup))

(use-package vp-claude
  :ensure nil
  :commands (vp/claude-resume
             vp/claude-buffer-setup
             vp/claude-desktop-restore
             vp/claude-hook))

;;; Desktop -----
;; Restart restores files, windows, Claude sessions, and the sidebar.
(use-package desktop
  :ensure nil
  :custom
  (desktop-save t)
  (desktop-load-locked-desktop 'check-pid)  ; a crash leaves its lock
  :config
  ;; ghostel adds its own handler as it loads, ahead of an earlier one.
  (with-eval-after-load 'ghostel
    (setf (alist-get 'ghostel-mode desktop-buffer-mode-handlers)
          #'vp/claude-desktop-restore))
  (add-hook 'desktop-after-read-hook #'vp/sidebar-desktop-restore)
  ;; early-init.el sets these; a saved value must not override it.
  (dolist (p '(alpha-background ns-background-blur ns-alpha-elements))
    (setf (alist-get p frameset-filter-alist) :never))
  (desktop-save-mode 1))


;;; Eshell -----
(add-hook 'eshell-load-hook #'ghostel-eshell-visual-command-mode)

(setopt eshell-banner-message "")

;; In a remote dir, a leading / means the remote root.
(use-package esh-module
  :ensure nil
  :defer t
  :config
  (add-to-list 'eshell-modules-list 'eshell-elecslash))

(defun vp/eshell-wrap-lines ()
  "Wrap long lines in this eshell."
  (setq-local truncate-lines nil))

;; Not with-editor locally: pass splits its quoted sh -c string.
;; Remote emacsclient cannot reach this Emacs, so use it there.
(defun vp/eshell-export-editor ()
  "Set $EDITOR in this eshell for the local or remote directory."
  (if (file-remote-p default-directory)
      (with-editor-export-editor)
    (setenv "EDITOR" "emacsclient")))

;; Like zsh inc_append_history; the default writes on buffer kill.
(defun vp/eshell-save-history (&rest _)
  "Append new history entries to the history file."
  (eshell-write-history nil t))

;; Fish-style suggestions. Preview commands only, so TAB still pcompletes.
(defvar eshell-last-output-end)
(defvar eshell-history-ring)
(defun vp/eshell-history-capf ()
  "Complete the whole input line from eshell history, newest first."
  (when (and (memq this-command completion-preview-commands)
             (>= (point) eshell-last-output-end)
             (eolp))
    (list (marker-position eshell-last-output-end) (point)
          (completion-table-with-metadata
           (ring-elements eshell-history-ring)
           '((display-sort-function . identity)
             (cycle-sort-function . identity)))
          :exclusive 'no)))

(defun vp/eshell-completion-setup ()
  "Set up history suggestions and the history save in this eshell."
  (add-hook 'completion-at-point-functions #'vp/eshell-history-capf nil t)
  (add-hook 'eshell-input-filter-functions #'vp/eshell-save-history 90 t)
  (setq-local completion-preview-minimum-symbol-length 1)
  (completion-preview-mode 1))

;; esh-mode, not eshell: eshell-mode-map lives there.
(use-package esh-mode
  :ensure nil
  :functions (eshell-write-history ring-elements)
  :hook (((eshell-mode eshell-directory-change) . vp/eshell-export-editor)
         (eshell-mode . vp/eshell-wrap-lines)
         (eshell-mode . vp/eshell-completion-setup))
  :bind (:map eshell-mode-map
         ("C-r" . consult-history))
  :custom
  (eshell-history-size 10000)
  (eshell-hist-ignoredups 'erase)
  (eshell-history-append t)
  (eshell-scroll-to-bottom-on-input 'this)
  (eshell-cmpl-ignore-case t)
  (eshell-aliases-file (expand-file-name "etc/eshell-aliases" user-emacs-directory))
  (eshell-cp-interactive-query t)
  (eshell-mv-interactive-query t))

(use-package eshell-syntax-highlighting
  :hook (eshell-mode . eshell-syntax-highlighting-mode))


;;; Remote (TRAMP, built-in) -----
(use-package tramp
  :ensure nil
  :defer t
  :custom
  (remote-file-name-inhibit-auto-save-visited t)
  (remote-file-name-inhibit-cache 60)
  (remote-file-name-inhibit-locks t)
  :config
  ;; Plain `ssh host cmd', no login-shell handshake. Costs: no
  ;; interrupt-process, no multi-hop.
  (connection-local-set-profile-variables
   'vp/tramp-direct-async
   '((tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '(:application tramp :protocol "ssh") 'vp/tramp-direct-async)
  ;; Centrify sudo: /ssh:host|dzdo:host:/path.
  (add-to-list 'tramp-methods
               `("dzdo"
                 (tramp-login-program "dzdo")
                 (tramp-login-args (("-u" "%u") ("-s") ("-H") ("%l")))
                 ,@(nthcdr 3 (assoc "sudo" tramp-methods))))
  (add-to-list 'tramp-default-user-alist '("dzdo" nil "root"))
  ;; No VC probes over the connection.
  (setopt vc-ignore-dir-regexp
          (format "%s\\|%s" vc-ignore-dir-regexp tramp-file-name-regexp)))


;;; Which Key -----
(use-package which-key
  :ensure nil
  :custom
  (which-key-idle-delay 0.4)
  (which-key-sort-order 'which-key-description-order)   ; by action, not key
  (which-key-max-description-length 40)
  (which-key-add-column-padding 2)
  :config
  ;; Hide ghostel's C-c chords.
  (add-to-list 'which-key-replacement-alist '((nil . "\\`ghostel-") . t))
  ;; An empty stock prefix.
  (keymap-unset mode-specific-map "^" t)
  (which-key-mode))

(put 'narrow-to-region 'disabled nil)
(put 'set-goal-column 'disabled nil)

;; Show the diff of a later install or upgrade first. Last, so the
;; installs of a fresh setup, which run above, do not ask.
(setopt package-review-policy t)
;;; init.el ends here
