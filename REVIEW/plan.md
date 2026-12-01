# Plan

IDs refer to `audit.md`. Each batch is one or more atomic commits on
`refactor/modernize-2026-12-01`. Rollback for each commit is
`git revert <commit>`.

Verification for each batch, in the sandbox:

1. `REVIEW/scripts/startup.sh`: clean start, no new line in
   `*Messages*` or `*Warnings*`.
2. `REVIEW/scripts/compile.sh`: no new warning.
3. `REVIEW/scripts/smoke.sh` (written in batch 1): opens a Python, Go,
   Bash, Markdown and Org file, loads magit and the three `vp-*`
   modules, and asserts the key bindings of the Keys, Windows and
   sidebar sections and the claude-code-ide symbols of Q7.

No batch changes a key binding, the theme, a capture template, or the
set of declared packages.

## Batch 1: mechanical cleanups

Risk: low. Visible change: none.

| Step | Finding | Change |
|---|---|---|
| 1.1 | Q7 | Add `REVIEW/scripts/smoke.sh` |
| 1.2 | S1 | One `load-path` line for `lisp/` |
| 1.3 | S5 | One keyword order in all use-package blocks; `:custom` in place of `:config (setopt ...)` at `init.el:339, 607` |
| 1.4 | Q2, Q3, Q5 | Five docstrings, three argument names, `early-init.el` headers |
| 1.5 | Q6 | `cl-lib` require in `vp-claude.el` |
| 1.6 | S3 | Correct the theme comment |

## Batch 2: clean byte-compile of init.el (Q1)

Needs your choice.

| Option | Change | Result | Cost |
|---|---|---|---|
| X (recommended) | `:defines` / `:functions` in the block that owns each symbol; `use-package package` for `init.el:19` | 0 warnings | About 12 lines more. No behaviour change |
| Y | Move the Org helpers to `lisp/vp-notes.el` and the Eshell helpers to `lisp/vp-eshell.el` | 0 warnings; `init.el` goes down to about 620 lines | 2 more files. Medium risk: the load order of the Org and Eshell hooks changes |
| Z | No change | 22 warnings stay | None |

Verify: `compile.sh` prints nothing; the smoke test passes.

## Batch 3: package and state hygiene

Each step deletes something, so each step needs a yes.

| Step | Finding | Change | Risk |
|---|---|---|---|
| 3.1 | P1 | `package-delete` ob-mermaid in the live `elpa/` (the quickstart file refreshes) | Low. Restore: `M-x package-install` |
| 3.2 | H1 | Delete `org-clock-save.el` and its `.gitignore` line | None |
| 3.3 | F6 | You run `rm /opt/homebrew/share/emacs/site-lisp/site-start.elc` | Low. Emacs then loads the current emacs-plus file |

## Batch 4: optional additions

Each one changes visible behaviour. The default is to skip.

| Step | Finding | Change | Visible effect |
|---|---|---|---|
| 4.1 | M1 | `trusted-content` for `lisp/` | Flymake diagnostics appear in `vp-*.el` buffers |
| 4.2 | M2 | `package-review-policy` | A review step before each package upgrade |
| 4.3 | Q4 | Rewrite 27 docstring first lines | Better `apropos` and completion annotations. Touches most docstrings in `vp-sidebar.el` |

## Batch 5: documentation and results

Risk: none.

| Step | Finding | Change |
|---|---|---|
| 5.1 | P2, P3, H2 | README: `pass` prerequisite, how to add a package, how to run the checks, the `package-autoremove` note |
| 5.2 | - | `REVIEW/results.md`: before and after table |

## Not planned

- Performance work: F1 to F5 show nothing worth a change.
- Package migrations: every package is maintained and current practice.
- Package upgrades (P4, P5): your decision, outside this cycle.
