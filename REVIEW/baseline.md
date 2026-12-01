# Baseline

Branch `refactor/modernize-2026-12-01`, from `f7bd6e2`. All runs use a
sandbox copy (`REVIEW/scripts/sandbox.sh`), not the live session.

## Environment

| Item | Value |
|---|---|
| Emacs | 31.1, emacs-plus@31 (Homebrew), NS GUI, native-comp, tree-sitter |
| OS | macOS (Darwin 25.6.0) |
| Package manager | package.el + built-in use-package, `package-quickstart` |
| Main uses (from the config) | Python, Go, Bash, Markdown, Org notes and agenda, Claude Code, eshell, TRAMP |

## Files and load order

| # | File | Lines | Role |
|---|---|---|---|
| 1 | `/opt/homebrew/share/emacs/site-lisp/site-start.el` | - | emacs-plus: PATH from `EMACS_PLUS_PATH`. Not in the repo |
| 2 | `early-init.el` | 22 | GC threshold, `package-quickstart`, frame parameters |
| 3 | `package-quickstart.elc` | generated | Activates the packages: autoloads and `load-path` |
| 4 | `init.el` | 840 | All settings, in 22 sections |
| 5 | `themes/dracula-pro-pro-theme.el` | 240 | Loaded by `init.el` at start |
| 6 | `lisp/vp-sidebar.el` | 859 | Buffer sidebar. Autoloaded: first `C-c e`, `s-l`/`s-u`/`s-w`, or desktop restore |
| 7 | `lisp/vp-pomodoro.el` | 119 | Sidebar footer segment. Loads after `vp-sidebar` |
| 8 | `lisp/vp-claude.el` | 245 | Claude session glue. Autoloaded: `C-c A`, ghostel hook, desktop restore, `emacsclient` hooks |

Other tracked files: `etc/claude-status.sh` (Claude Code status line),
`etc/eshell-aliases`, `assets/*.css` and `pandoc/mermaid-inline.lua`
(markdown preview), `fonts/fix-symbols.py`, `README.md`.

Totals: 14 tracked files, 6 Emacs Lisp files, 2325 Lisp lines.

```
site-start.el -> early-init.el -> package-quickstart -> init.el
init.el -> themes/dracula-pro-pro-theme.el      (at start)
init.el -> vp-sidebar  <- vp-pomodoro           (on demand)
init.el -> vp-claude -> claude-code-ide -> ghostel, websocket, web-server
vp-claude -> vp-sidebar  (working state, footer hook)
vp-claude <- etc/claude-status.sh, hooks in ~/.claude/settings.json
```

## Packages

28 package directories in `elpa/`. All archive packages are MELPA
snapshots, not pinned. Upstream state from the GitHub API on 2026-12-01;
no repository is archived.

| Package | Source | Installed | Last upstream push | Configured in | Used |
|---|---|---|---|---|---|
| vertico (+ vertico-directory) | MELPA | 20260913 | 2026-12-01 | `init.el:194` | yes |
| marginalia | MELPA | 20261010 | 2026-10-10 | `init.el:214` | yes |
| embark | MELPA | 20260610 | 2026-08-12 | `init.el:220` | yes |
| embark-consult | MELPA | 20260503 | 2026-08-12 | `init.el:230` | yes |
| consult | MELPA | 20261004 | 2026-10-04 | `init.el:233` | yes |
| orderless | MELPA | 20260519 | 2026-11-28 | `init.el:246` | yes |
| nerd-icons | MELPA | 20261011 | 2026-11-26 | `init.el:322` | yes |
| nerd-icons-dired | MELPA | 20260415 | 2026-04-15 | `init.el:325` | yes |
| nerd-icons-completion | MELPA | 20260921 | 2026-11-19 | `init.el:328` | yes |
| markdown-mode | MELPA | 20260827 | 2026-11-25 | `init.el:381` | yes |
| magit | MELPA | 20260822 | 2026-11-30 | `init.el:407` | yes |
| org-modern | MELPA | 20260722 | 2026-11-28 | `init.el:564` | yes |
| org-appear | MELPA | 20260716 | 2026-07-16 | `init.el:577` | yes |
| org-node | MELPA | 20260819 | 2026-08-19 | `init.el:601` | yes |
| org-mindmap | MELPA | 20260617 | 2026-06-17 | `init.el:627` | yes |
| ghostel | MELPA | 20261125 | 2026-12-01 | `init.el:660` | yes |
| claude-code-ide | `:vc` GitHub, `:rev :newest` | commit of 2026-09-14 | 2026-11-20 | `init.el:692` | yes |
| eshell-syntax-highlighting | MELPA | 20241222 | 2024-12-22 | `init.el:791` | yes |
| cond-let, llama, magit-section, with-editor | MELPA | - | - | dependencies of magit (`with-editor` also at `init.el:746`) | yes |
| org-mem, el-job, truename-cache | MELPA | - | - | dependencies of org-node | yes |
| websocket, web-server | MELPA | web-server 20210708 | web-server 2023-08-03 | dependencies of claude-code-ide | yes |
| ob-mermaid | MELPA | 20260323 | 2026-03-23 | none | **no, orphan** |

18 packages are declared, 9 are dependencies, 1 is an orphan.
`password-store` comes from Homebrew `pass` (site-lisp). `transient`
and `compat` are the built-in copies.

## Startup

`REVIEW/scripts/startup.sh`, GUI frame, warm file cache, the first run
dropped. Two series of 5 runs.

| Measure | Series 1 | Series 2 | `emacs -Q` (5 runs) |
|---|---|---|---|
| `emacs-init-time` | 0.327 s | 0.322 s | 0.204 s |
| Time to the first idle moment | 0.418 s | 0.413 s | 0.256 s |
| `gcs-done` | 1 | 1 | - |
| GC time | 0.009 s | 0.009 s | - |
| Features loaded | 229 | 229 | 121 |

The config adds about 0.12 s to a stock start. A cold start (cold file
cache) took 0.73 s once.

Where `init.el` spends its time (one profiled run; the timestamps come
from `message` calls at the section headers):

| Section | ms |
|---|---|
| Server (includes the first load of use-package) | 39 |
| Basic Emacs options | 27 |
| Dired (nerd-icons loads its data) | 20 |
| Completions | 14 |
| Packages | 13 |
| Theme + Font | 12 |
| Version Control (autorevert) | 8 |
| Desktop | 8 |
| Programming | 6 |
| All other sections | 18 |
| **Total** | **165** |

## Runtime

`REVIEW/scripts/runtime.sh`: the sidebar timers, 300 calls each, the
sidebar on screen with 3 rows.

| Function | As loaded (source) | Byte-compiled |
|---|---|---|
| Hue tick, 5 per second, always | 0.078 ms | 0.046 ms |
| Animation tick, 6.7 per second while a session works | 0.021 ms | 0.013 ms |
| Full redraw, per buffer change | 0.178 ms | 0.071 ms |
| Hue tick and its redisplay | 2.5 ms cold, 0.2 ms with images cached | 0.2 ms |

The timers cost less than 1.3 % of one core at worst.

## Byte-compile

`REVIEW/scripts/compile.sh`.

| File | Warnings |
|---|---|
| `early-init.el` | 0 |
| `init.el` | 22 |
| `lisp/vp-sidebar.el` | 0 |
| `lisp/vp-pomodoro.el` | 0 |
| `lisp/vp-claude.el` | 0 |
| `themes/dracula-pro-pro-theme.el` | 0 |

All 22 are symbols of packages that load later:

- Free variables (9): `package-archives` x2 (19), `org-directory` (472,
  483), `org-agenda-files` (480), `eshell-modules-list` x2 (736),
  `eshell-last-output-end` (758), `eshell-history-ring` (762).
- Functions (13): `server-running-p` (13), `recentf-add-file` (154),
  `eglot-managed-p` (374), `org-mem-entry-file` (486),
  `org-mem-entry-tags` (488), `org-mem-file-mtime` (592),
  `org-node-prepend-olp` (595), `org-node-sort-by-file-mtime` (612),
  `org-mindmap-mode` (625), `ghostel-alt-screen-p` (689),
  `pixel-scroll-precision` (690), `eshell-write-history` (752),
  `ring-elements` (762).

## Checkdoc

`REVIEW/scripts/checkdoc.sh`: 76 messages.

| Message | Count |
|---|---|
| Two spaces after a period | 38 |
| First line is not a complete sentence | 27 |
| No documentation string | 5 (`init.el:378, 622, 684, 739, 768`) |
| Argument not in the doc string | 3 (`vp-sidebar.el:259, 266`, `vp-claude.el:97`) |
| No `;;; Commentary:` / `;;; Code:` | 2 (`early-init.el`) |
| Open parenthesis in column 0 | 1 (`vp-pomodoro.el:22`) |

The config sets `sentence-end-double-space` to nil, so the 38 are a
style choice, not defects.

## Clean startup output

`*Warnings*`: none. `*Messages*`:

```
Source file '/opt/homebrew/share/emacs/site-lisp/site-start.el' newer than byte-compiled file; using older file
No desktop file.
Loading .../recentf...done
Cleaning up the recentf list...done (0 removed)
```

The first line is a real defect outside the repo: Emacs loads a stale
`site-start.elc` of 2026-09-01 in place of the emacs-plus
`site-start.el` of 2026-11-09.
