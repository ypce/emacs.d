# Audit

Emacs 31.1. NEWS means
`/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/etc/NEWS`
(`C-h n`), cited by line. Numbers come from `baseline.md`.

Result: the config is already modern and fast. It has no high-severity
finding. Most rows are small, and many checks end in "no change".

## Structure

| ID | Where | Sev | Finding | Proposed fix |
|---|---|---|---|---|
| S1 | `init.el:450, 462, 707` | low | `:load-path "lisp/"` in three blocks | One `add-to-list 'load-path` line |
| S2 | `init.el` | info | One 840-line file. The 22 sections are clear, and the three features with real logic are modules already | No change. A split of Org (190 lines) and Eshell (65 lines) into modules is possible; see Q1, option Y |
| S3 | `themes/dracula-pro-pro-theme.el:17` | low | The comment points at `mine/themes/...`, which is not in this repo | Correct the comment |
| S4 | `init.el:142, 323` | low | The font family is written twice | No change: a shared constant costs more than it saves |
| S5 | use-package blocks | low | Keyword order differs: `:bind` before `:custom` at `init.el:233, 774`; after it at `init.el:55, 299`. `:config (setopt ...)` at `init.el:339, 607` where `:custom` fits | One order for all blocks; `:custom` where the value needs no loaded package |

## Elisp quality

| ID | Where | Sev | Finding | Proposed fix |
|---|---|---|---|---|
| Q1 | `init.el`, 22 places (list in `baseline.md`) | medium | Byte-compile warnings: variables and functions of packages that load later. The code is correct; the compiler cannot see it | Option X: `:defines` / `:functions` in the block that owns each symbol, and a `use-package package` block for line 19. Option Y: move the Org and Eshell helpers to `lisp/vp-notes.el` and `lisp/vp-eshell.el`, which `require` what they use. Option Z: accept, because `init.el` is never compiled |
| Q2 | `init.el:378, 622, 684, 739, 768` | low | Five helper functions have no docstring | Add one line each |
| Q3 | `vp-sidebar.el:259, 266`, `vp-claude.el:97` | low | Arguments not named in the docstring | Name them |
| Q4 | `lisp/` and `init.el`, 27 places | low | Docstring first lines are not complete sentences. `apropos` and completion show only the first line | Optional: rewrite the first lines |
| Q5 | `early-init.el` | low | No `;;; Commentary:` and `;;; Code:` | Add the headers |
| Q6 | `vp-claude.el:110` | low | `cl-letf` with no `cl-lib` require. It works only because claude-code-ide loads cl-lib | `(eval-when-compile (require 'cl-lib))` |
| Q7 | `vp-claude.el:41, 78, 93, 110, 114, 202` | medium | Private API of claude-code-ide: `claude-code-ide--session`, `claude-code-ide--read-instance-name`. An upstream rename breaks resume and desktop restore with no error at load. The checkout is from 2026-09-14; upstream moved on 2026-11-20 | No code change. A smoke test asserts that these symbols exist; run it after each upgrade |
| Q8 | `vp-sidebar.el:526, 579-588, 618-620` | low | Global hooks, a variable watcher and a 0.2 s timer start at load, not in a minor mode. They cannot stop without a restart | No change. The cursor hue must run with the sidebar closed, and the cost is small (see F5) |

Checked, no finding: every file has `lexical-binding: t`; user options
use `setopt` or `:custom`; keys use `keymap-set`, `defvar-keymap` and
`:bind`; hooks call named functions; no `cl`, no `eval-after-load`, no
obsolete `when-let` (NEWS 3642).

## Package management

| ID | Where | Sev | Finding | Proposed fix |
|---|---|---|---|---|
| P1 | `elpa/ob-mermaid-20260323.559` | low | Orphan. No block in `init.el`, but its autoloads load at each start | `package-delete`. Needs approval |
| P2 | `init.el:59` | low | `custom-file` is a temp file, so `package-selected-packages` is lost at each restart. `package-autoremove` then offers to remove every package | No code change. Add a README note: do not run `package-autoremove` |
| P3 | `init.el:176`, `README.md` | low | `password-store` needs Homebrew `pass`; the README does not list it | Add it to the README |
| P4 | `elpa/claude-code-ide` | info | `:rev :newest` applies at install only. The checkout is 2 months behind upstream | Your decision: `M-x package-vc-upgrade`. See Q7 first |
| P5 | all archive packages | info | MELPA snapshots, not pinned. magit, with-editor and markdown-mode also have tagged releases on NonGNU ELPA; the minad and oantolin packages have them on GNU ELPA | No change proposed. Snapshots give fixes sooner; releases break less often |
| P6 | `init.el:791` | info | eshell-syntax-highlighting: last upstream commit 2024-12-22, 0 open issues. web-server (a claude-code-ide dependency): last commit 2023 | No action. Both work on 31.1 |

Checked, no finding: `init.el:410` magit `:defer 1` is necessary, because
`magit-autoloads.el` does not install the `find-file-hook` of
git-commit. The custom ensure function (`init.el:24`) is correct with
`package-quickstart`. use-package, eglot, which-key, editorconfig,
completion-preview, treesit and `:vc` are the built-in ones.

## Modern ecosystem

| Area | State | Verdict |
|---|---|---|
| Minibuffer | vertico, orderless, consult, marginalia, embark. All maintained, last pushes 2026-08 to 2026-12 | Keep. The built-in path (NEWS 175-300: eager `*Completions*`, new flex) had a trial and lost |
| In-buffer completion | `completion-preview-mode` (built in) and `consult-completion-in-region` | Keep |
| LSP | eglot, built in | Keep |
| Tree-sitter | `treesit-enabled-modes`, `treesit-auto-install-grammar` (NEWS 1056, 1064) | Current |
| Projects | project.el | Current |
| Folding | hideshow with `hs-cycle-filter`, `hs-show-indicators` (NEWS 1260, 1276) | Current |
| Markdown | markdown-mode | Keep. Emacs 31 has no built-in mode |
| Lisp modules | `lisp/` with autoload by `:commands` | Keep. `user-lisp/` (NEWS 61) costs 150 ms per start (`init.el:447`), and compiled code gains nothing measurable (see F5) |

New in 31 and not in use. Each one is an addition, so each one is your
decision:

| ID | Feature | Source | Effect | Cost |
|---|---|---|---|---|
| M1 | `trusted-content` for `lisp/` | NEWS.30 line 194 | Flymake shows byte-compile diagnostics in the `vp-*.el` files. Today they are off there: `trusted-content-p` is nil | 1 line |
| M2 | `package-review-policy` | NEWS 2899 | Shows a diff before a package upgrade installs. Useful with unpinned MELPA on a work machine | 1 line, 1 more step per upgrade |
| M3 | `vc-auto-revert-mode` | NEWS 2591 | Reverts VCS-tracked files only | Not proposed: `global-auto-revert-mode` also covers files that Claude changes outside a repository |
| M4 | `elisp-fontify-semantically`, `flymake-show-diagnostics-at-end-of-line 'fancy` | NEWS 2019, 3120 | Decoration | Not proposed |

## Startup and performance

| ID | Where | Sev | Finding | Proposed fix |
|---|---|---|---|---|
| F1 | whole config | info | Init 0.32 s, stock 0.20 s, 1 GC. No section costs more than 39 ms | None |
| F2 | `init.el` | info | Test: byte-compiled `init.el` and `early-init.el` save 0.034 s of init time; the time to the first idle moment does not change | Not proposed: a stale `.elc` is a worse problem than 34 ms |
| F3 | `early-init.el` | info | Test: `load-path-filter-function` (NEWS 3792) saves 0.02 s, inside the run-to-run spread | Not proposed |
| F4 | `init.el:322-330` | low | nerd-icons loads all its data at start for `nerd-icons-completion-mode`: 20 ms | Optional: load it at the first minibuffer use. Adds 3 lines for 20 ms; not recommended |
| F5 | `lisp/vp-sidebar.el` | info | The modules run as source, not compiled. Measured: a hue tick is 0.078 ms as source and 0.046 ms compiled; its redisplay is 0.2 ms. Less than 1.3 % of a core at worst | None |
| F6 | `/opt/homebrew/share/emacs/site-lisp/site-start.elc` | medium | Outside the repo. Emacs loads this stale file (2026-09-01) in place of the emacs-plus `site-start.el` (2026-11-09), and says so at each start | You run: `rm /opt/homebrew/share/emacs/site-lisp/site-start.elc` |

Checked, no finding: `early-init.el` holds the GC threshold, the
quickstart switch and the frame parameters, which is all that must be
there. The font change after frame creation costs 7 ms.

## Hygiene

| ID | Where | Sev | Finding | Proposed fix |
|---|---|---|---|---|
| H1 | `org-clock-save.el`, `.gitignore:19` | low | State file of org-clock persistence, which the config no longer turns on | Delete the file and the ignore line. Needs approval |
| H2 | `README.md` | low | No section on how to add a package or run the checks | Add both |

Checked, no finding: state files are in `.gitignore`; backups go to
`backup/`; lock files are off; `custom-file` is apart from `init.el`;
no secret is in the repo. The config is for macOS only
(`ns-click-through`, `ns-do-applescript`, `undecorated-round`), and
the README says so.
