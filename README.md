# emacs.d

Built-in-first config for **Emacs 31**. Clone into `~/.emacs.d`; packages,
tree-sitter grammars, and the ghostel module install themselves on first
start.

## Prerequisites

### Emacs

```sh
mkdir -p ~/.config/emacs-plus
cat > ~/.config/emacs-plus/build.yml <<'EOF'
icon: liquid-glass
patches:
  - frame-transparency
EOF
brew install emacs-plus@31
```

The patch gives the transparent frame (`early-init.el`).

Run `Emacs.app`; no daemon. It starts a server, so `emacsclient` and
`$EDITOR` reach it. Quit and reopen to apply changes: the desktop
restores files, windows, and Claude sessions.

### Fonts

| Font | Use | Install |
|---|---|---|
| AeonikMono Nerd Font Mono (Light) | default / fixed-pitch / icons | in `fonts/` (untracked; commercial, do not distribute). Register once: open the `.otf` files in Font Book. To rebuild from Aeonik Mono: Nerd Fonts FontPatcher, `fontforge -script font-patcher --complete --mono AeonikMono-<Weight>.otf`, then `fontforge -script fonts/fix-symbols.py` (Iosevka NFM symbols) |
| Vollkorn | markdown preview serif | `brew install --cask font-vollkorn` |

### CLI tools

```sh
brew install ripgrep     # consult-ripgrep, xref, project search
brew install fd          # consult-fd (C-c f)
brew install pandoc      # markdown preview rendering
brew install git         # magit, package-vc, treesit grammar builds
brew install mermaid-cli # mmdc: markdown preview renders mermaid fences
brew install pass        # optional: M-x password-store-copy
```

Tree-sitter grammars build on first use and need git plus a C compiler
(Xcode Command Line Tools: `xcode-select --install`).

### Language servers (eglot, optional per language)

```sh
brew install gopls bash-language-server marksman
pipx install python-lsp-server   # pylsp
```

### Claude Code (optional)

The `claude` CLI must be on PATH for claude-code-ide (`C-c a`).
The ghostel terminal (`C-x p t`) downloads its module into `ghostel/` on first use.
In a Claude session, `C-g` opens the prompt in an Emacs buffer;
`C-x #` sends it back. For long pastes,
paste inside that buffer: Claude's `[Pasted text]` placeholder cannot
be expanded. `PgUp`/`PgDn` and `Ctrl+O` scroll the conversation.
Set `"preferredNotifChannel": "iterm2"` in `~/.claude.json` so Claude
Code emits OSC 9 notifications; these turn a session's name red
in the buffer sidebar (`C-c e`) when it needs input off screen.
The sidebar spinner and activity need async command hooks in
`~/.claude/settings.json` that call `vp/claude-hook` with `$PPID`:
`UserPromptSubmit` sends `start`; `Stop`, `StopFailure` and
`Notification` (matcher `idle_prompt`) send `stop`, as in

```sh
emacsclient --eval "(vp/claude-hook $PPID 'start)" >/dev/null 2>&1 || true
```

`PreToolUse` sends the tool and its target, using jq (`brew install jq`):

```sh
jq -r --arg pid "$PPID" '"(vp/claude-hook \($pid|tonumber) (quote tool) \(.tool_name|@json) \((.tool_input.file_path // .tool_input.command // .tool_input.pattern // .tool_input.url // .tool_input.query // "")|tostring|.[0:200]|@json) \((.tool_input.description // "")|tostring|.[0:200]|@json))"' | { read -r f; emacsclient --eval "$f"; } >/dev/null 2>&1 || true
```

Rename a session with `/rename` to shorten its sidebar title.

The sidebar footer shows the cost of the last used session (all its
runs, resumes too) and of all sessions today. The costs are Claude
Code's estimates at API list prices, not the bill. Set the status line
command in `~/.claude/settings.json`:

```json
"statusLine": {"type": "command", "command": "sh ~/.emacs.d/etc/claude-status.sh"}
```

The script needs jq and prints nothing, so Claude Code shows no status
line. It keeps the last status of each session in
`~/.cache/claude-status/`; the script header tells the fields.

## Structure

| File | Role |
|---|---|
| `early-init.el` | Settings that must apply before the first frame and before package activation |
| `init.el` | All other settings, one section per area |
| `lisp/vp-sidebar.el`, `lisp/vp-pomodoro.el` | Buffer sidebar and its footer timer |
| `lisp/vp-claude.el` | Claude Code sessions: resume, restore, cost |
| `themes/` | Vendored Dracula Pro |
| `etc/`, `assets/`, `pandoc/` | Eshell aliases, the Claude status script, markdown preview files |
| `REVIEW/` | Review reports and the check scripts |

## Packages

To add a package, add a `use-package` block to the section of
`init.el` that it belongs to. Keyword order: `:hook`, `:bind`, `:init`,
`:custom`, `:config`. The package installs at the next start. A
package that is not on an archive uses `:vc`, as `claude-code-ide` does.

- A later install or upgrade shows a review prompt first
  (`package-review-policy`). The installs of a fresh setup do not ask.
- To remove a package, delete its block, then `M-x package-delete`.
- Do not run `package-autoremove`: this config does not keep
  `package-selected-packages`, so it offers to remove every package.

## Checks

```sh
REVIEW/scripts/check.sh     # sandbox copy, byte-compile, smoke test
REVIEW/scripts/startup.sh   # startup time, 5 runs
REVIEW/scripts/checkdoc.sh
REVIEW/scripts/runtime.sh   # cost of the sidebar timers
```

The scripts work on a copy of the config in `$TMPDIR/emacs-sandbox`,
not on the running Emacs. `check.sh` must print no warning and
`0 failed`. Run it after a config change and after a package upgrade:
the smoke test also checks the claude-code-ide internals that
`lisp/vp-claude.el` uses. The smoke test, `startup.sh` and
`runtime.sh` open a frame for a few seconds.

## Notes

- Keys: all user commands are on `C-c <letter>` (the map is in the Keys
  section of `init.el`).
- Notes/agenda live in `~/Notes` (created automatically; `inbox.org` and
  `agenda.org` are the agenda anchors, other files opt in with
  `#+filetags: :agenda:`).
- Eshell (`C-x p e`): stock prompt (`[N]` after a failed command), live
  syntax colors, grey history suggestions as you type (TAB takes all,
  `M-f` one word), `C-r` fuzzy history, `cd =regexp` jumps to a recent
  dir (`cd =` lists them). History (10k) is written after each command.
  In a remote dir, a leading `/` means the remote root. Aliases (`ll`,
  `,` for `cd ..`, ...) live in `etc/eshell-aliases`.
- Sidebar (`C-c e`): vertical tabs, one row per buffer in the order it
  opened, `*scratch*` first. Click visits, middle-click kills;
  `s-l` / `s-u` step through the rows. `s-+` / `s--` / `s-0` scale
  all text. `M-x vp/sidebar-toggle-notes` hides `*scratch*`. Left
  bar: current row (cycles the theme accents; one color in
  `vp/sidebar-focus-colors` keeps it still; the cursor takes the same
  color unless `vp/sidebar-cursor-hue` is nil), orange = unsaved. Claude
  spinner = the session is working (dim robot = idle); a rainbow name
  and bar = waits for input. Footer: Claude cost, and a pomodoro
  (click the timer).
- Shells: `C-x p t` / `C-x p e` show the project's terminal or eshell;
  `C-u` starts one more.
- Scratchpad: `*scratch*` is persistent (`remember-notes`, file `notes`
  here); killing it only buries it.
- `C-c n a` opens the agenda dispatcher; `o` is the overview.
- PATH: emacs-plus stores the shell PATH at `brew install` time
  (`EMACS_PLUS_PATH`). After a PATH change, `brew reinstall emacs-plus@31`.
  Where no such PATH exists (nix, a Dock start), `init.el` adds the nix
  profile, Homebrew, and `~/.local/bin` (its PATH section).
