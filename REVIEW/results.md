# Results

Before is `f7bd6e2`; after is the head of
`refactor/modernize-2026-12-01`. Same scripts as `baseline.md`.

| Measure | Before | After |
|---|---|---|
| `emacs-init-time`, quiet machine, 2 series of 5 | 0.327 s, 0.322 s | 0.313 s, 0.319 s |
| Time to the first idle moment, quiet machine | 0.418 s, 0.413 s | 0.396 s, 0.411 s |
| `emacs-init-time`, machine under load, 9 interleaved runs each | 0.541 s | 0.546 s |
| `gcs-done` | 1 | 1 |
| Byte-compile warnings | 22 | 0 |
| Checkdoc messages | 76 | 29 |
| Checkdoc messages without the two-space rule | 38 | 0 |
| `*Warnings*` at start | none | none |
| New lines in `*Messages*` at start | - | none |
| Smoke test | did not exist | 139 checks, 0 failed |
| Package directories | 28 | 27 |
| Lisp files | 6 | 6 |
| Lisp lines | 2325 | 2366 |
| Tracked files | 14 | 26 |

Startup time did not change; the differences are inside the
run-to-run spread. This agrees with the audit, which found no
performance work worth a change. The quiet-machine "after" series ran
before the last code commit, which changed no load behaviour; the
interleaved series ran after it.

The added Lisp lines are docstrings, compiler declarations, and the
two new options. The 12 more tracked files are `REVIEW/`.

The 29 checkdoc messages that stay are all "two spaces after a
period". The config sets `sentence-end-double-space` to nil.

## Changes

| Commit subject | Finding |
|---|---|
| test: smoke test for modes, keys, and package symbols | Q7 |
| refactor: one load-path entry for lisp/ | S1 |
| refactor: one keyword order in use-package blocks | S5 |
| docs: docstrings and headers that checkdoc asks for | Q2, Q3, Q5, Q6, S3 |
| refactor: init.el byte-compiles with no warnings | Q1, option X |
| chore: drop the ignore rule of the removed org-clock state file | H1 |
| docs: docstring first lines are complete sentences | Q4 |
| feat: trust lisp/ so Flymake checks the vp modules | M1 |
| feat: review packages before an install or upgrade | M2 |
| fix: treesit options back in :config, no load message at start | S5, partly reverted |
| docs: README structure, packages, and checks | P2, P3, H2 |
| fix: org helpers before the org block | Q1 |
| fix: review policy applies after the installs of a fresh setup | M2 |

Outside git: `ob-mermaid` deleted from `elpa/` (P1), and
`org-clock-save.el` deleted (H1).

## Deviations from the plan

- S5: the treesit options stay in `:config (setopt ...)`. With
  `:custom`, Emacs printed "Loading treesit..." at each start. The
  dired `ls-lisp` options also stay in `:init`: `:custom` does not
  bind a variable before its library loads, and `ls-lisp` relies on
  that.
- Q1: two eshell variables have a plain `defvar`, because `:defines`
  takes effect only after its block, and the helper functions must
  come before the block that names them in `:hook`.

- Q1: the org helpers stay before the org block, with a `defvar` for
  `org-directory` and `org-agenda-files`. A fresh setup loads org
  during init, and its `:config` calls the helpers.
- M2: `package-review-policy` is set on the last line of `init.el`,
  so the installs of a fresh setup do not ask. A fresh-clone test in a
  sandbox installed all 27 packages with no prompt.
- F6: the stale `site-start.elc` is removed.
- P4: `claude-code-ide` is at upstream `3e742ae`; the smoke test passes.

## Open

- Merge the branch to `main`.

## Later, with Emacs 32

- `markdown-ts-mode` in core can replace the markdown-mode package if
  it covers the pandoc preview.
- Check the in-buffer completion rework against
  `consult-completion-in-region`.
