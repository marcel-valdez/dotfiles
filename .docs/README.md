# Dotfiles (`main_ubuntu`)

Personal dotfiles repository for Ubuntu/Xubuntu desktop environments, checked out directly in `$HOME` (`/home/marcel`) on branch `main_ubuntu` (`origin`: `git@github.com:marcel-valdez/dotfiles.git`).

Shared cross-machine configurations live on `main_ubuntu`, while machine-specific tuning lives in git-ignored or `--skip-worktree` `.local` files and system configs documented in [`.docs/`](.).

## `$HOME` Worktree & `.local` Overrides

- **Allowlist `.gitignore`:** [`.gitignore`](../.gitignore) starts with `*` so personal files in `$HOME` stay untracked. Any new tracked file or directory must be unignored explicitly there.
- **Per-machine `.local` overrides:** Shared configs load a companion `.local` file last (guarded so missing `.local` files are harmless). The repository tracks commented templates via `git add -f`, and each machine hides its local edits from commits using `--skip-worktree`:

  | Override File | Loaded By | Purpose |
  |---|---|---|
  | [`.config/kitty/local.conf`](../.config/kitty/local.conf) | `globinclude local.conf` in [`.config/kitty/kitty.conf`](../.config/kitty/kitty.conf) | Monitor-tuned font family, size, rendering, Powerline `symbol_map` |
  | [`.tmux.conf.local`](../.tmux.conf.local) | `source-file -q` at end of [`.tmux.conf`](../.tmux.conf) | Machine-local tmux overrides |
  | [`.emacs.local`](../.emacs.local) | `load` in [`.emacs`](../.emacs) | Hand-written local Emacs overrides (Emacs Custom writes to git-ignored `~/.emacs.d/emacs-local.el`) |
  | [`.bashrc.local`](../.bashrc.local) | `source` in [`.bashrc`](../.bashrc) | Local interactive bash setup |
  | [`.bash_profile.local`](../.bash_profile.local) | `.` in [`.bash_profile`](../.bash_profile) | Local login shell setup |
  | [`.bash_aliases.local`](../.bash_aliases.local) | `.` in [`.bash_aliases`](../.bash_aliases) | Local aliases |
  | [`.bash_functions.local`](../.bash_functions.local) | `.` in [`.bash_functions`](../.bash_functions) | Local shell functions |
  | [`.profile.local`](../.profile.local) | `.` in [`.profile`](../.profile) | Local POSIX shell environment |

- **Managing `--skip-worktree` on a clone:**
  ```bash
  # Hide local edits from git status/commits (once per clone for each .local file)
  git -C ~ update-index --skip-worktree .config/kitty/local.conf

  # Temporarily re-enable tracking when updating the upstream template
  git -C ~ update-index --no-skip-worktree .config/kitty/local.conf
  ```
- **System / DE configs outside `.gitignore`:** Desktop-environment channels (`~/.config/xfce4/xfconf/`), Fontconfig (`~/.config/fontconfig/fonts.conf`), X11 snippets (`/etc/X11/xorg.conf.d/`), and udev rules (`/usr/lib/udev/rules.d/`) are machine-local and intentionally excluded by `.gitignore`. Their tuned state for this workstation is recorded in [DISPLAY.md](DISPLAY.md).

## Repository Layout

| Path | Contents |
|---|---|
| `.bashrc`, `.bash_profile`, `.bash_aliases`, `.bash_functions`, `.profile`, `.inputrc`, `.blerc`, `.fzf.bash` | Bash shell config with `ble.sh`, `carapace`, `fzf`, and `batcat` integration |
| `.config/kitty/` | Kitty terminal config (`kitty.conf`, custom Powerline `tab_bar.py`, color themes, `local.conf` template) |
| `.tmux.conf`, `lib/tmux_notify/` | tmux configuration (`C-a` prefix, async status bar, tmux 3.8+ floating panes, mode hints, Python notification store/viewer) |
| `.emacs`, `.emacs.d/lisp/`, `.nanorc`, `.nano/` | Emacs 31 config (`lexical-binding`, `beframe`, `file-notify-resilient.el`, `at-office.el`, `themes/`) and nano syntax definitions |
| `.xprofile`, `.xinitrc`, `.xsessionrc`, `.xsession`, `.Xmodmap`, `.xbindkeysrc.scm`, `.config/rofi/`, `.quotes.conkyrc`, `.pomodororc` | X11 session startup hooks, Logitech trackball setup, `xsecurelock`/`xss-lock`, `rofi` window switcher, Conky, Pomodoro alerts |
| `.config/termit/rc.lua`, `.wezterm.lua` | Secondary/legacy terminal configs kept for compatibility |
| `.config/systemd/user/airgradient-monitor.service`, `.local/bin/pixel-buds-plugin.sh` | User systemd service and hardware helper script |
| `bin/`, `scripts/`, `lib/`, `res/` | Personal CLI utilities, notification/display/tmux/hook scripts, shared shell/Python libraries, and audio/ble.sh theme assets |
| `.docs/` | Repository documentation (`README.md`), hardware/system guides ([`DISPLAY.md`](DISPLAY.md)), and branch sync log ([`GOOGLE_OFFICE_MERGE.md`](GOOGLE_OFFICE_MERGE.md)) |
| `.artifacts/` | Per-feature design docs, specs, and implementation plans; see [`.artifacts/README.md`](../.artifacts/README.md) |

## Documentation Map

- **This machine's monitor & font readability setup:** [DISPLAY.md](DISPLAY.md)
- **Feature specs & design decisions:** [`.artifacts/README.md`](../.artifacts/README.md)
  - [`tmux-notify`](../.artifacts/tmux-notify/spec/capability-map.md) — floating-pane keybindings and notification system
  - [`tmux-mode-hints`](../.artifacts/tmux-mode-hints/README.md) — repeat-mode and key-table tmux status hints
- **Upstream branch sync tracking (`google_office` → `main_ubuntu`):** [`GOOGLE_OFFICE_MERGE.md`](GOOGLE_OFFICE_MERGE.md)

## Verification & Tests

- **Shell script & tmux tests:** `scripts/tests/test_*.sh`
- **Notification library tests:** `lib/tmux_notify/tests/test_*.py`
- **Live config checks (also documented in [`GOOGLE_OFFICE_MERGE.md`](GOOGLE_OFFICE_MERGE.md)):**
  ```bash
  kitty +runpy 'from kitty.config import load_config; load_config(".config/kitty/kitty.conf")'
  tmux -f ~/.tmux.conf new-session -d
  ```

## Branch Workflow (`google_office` → `main_ubuntu`)

Changes from `origin/google_office` are merged selectively in feature clusters rather than whole-branch merges, keeping macOS/Darwin-only and corporate-only code out of `main_ubuntu`. See [`GOOGLE_OFFICE_MERGE.md`](GOOGLE_OFFICE_MERGE.md) before starting a sync.
