# Intent: Tmux Floating Pane Keybindings & Notification System

Date: 2026-11-27
Status: Confirmed

## Statement of Intent

- **Outcome:** Add tmux 3.8+-guarded floating-pane move (`Prefix + g` + repeatable `C-`/`C-S-` arrows at 1/10 cells), left/top border resize (`Prefix + C-S-` arrows moving each border in the arrow's direction, alongside right/bottom `Prefix + C-` arrows), and `Prefix + n` notification focus/dismiss (unbinding unused `Prefix + n`/`p`); preserve the legacy Bash script at `~/scripts/tmux-simple-notification`; and replace `~/bin/tmux-notify` with a unified Textual live viewer + SQLite store + `fzf` history browser configured via TOML.
- **User:** Personal workflow across synced Linux dotfiles machines (tmux 3.8+ primary with non-modal floating panes, and tmux <3.8 using the exact same Textual viewer inside `display-popup` where action keys work and any other key dismisses).
- **Why now:** Tmux 3.8 introduced native floating panes that eliminate modal popups stealing keystrokes, and Textual replaces the fragile Bash/`bat`/`less` word-wrapping and layout code.
- **Success:**
  - Notifications open unfocused by default (configurable via TOML `steal_focus`), follow window/session switches while open, and stay visible above zoomed panes (`new-pane -d -A`).
  - Status bar displays an unread badge pushed zero-cost into a tmux option (`@notify_unread`) with zero performance impact on `tmux_status_daemon.sh`.
  - Viewer shows unread count, displays the latest notification on top, and auto-switches to newer arrivals unless currently in pager mode (switching to the latest once collapsed).
  - Rotation marks viewed notifications read and moves them behind remaining unread items (`unread` newest→oldest, then `read` newest→oldest).
  - Overflow is detected dynamically as the pane is resized, showing a pager prompt (`... press <key> to page ...`). Separate keys exist for **paging** (in-pane less-like scroll) and **expanding/shrinking the floating pane window**, plus a TOML setting controlling whether paging automatically expands the window.
  - Prominent single and partial/bulk archiving: archive current (advances to next), archive all, archive all read, archive this and older; plus automatic archiving of notifications ≥ 24 hours old (configurable).
  - Floating pane auto-closes only when the unarchived queue becomes empty or on explicit hide (`q`/`Esc`/`Prefix + n`).
  - Pressing `Enter` on a notification with `--select-pane` jumps to its originating pane.
  - Separate floating pane (or `display-popup` on <3.8) launches an `fzf` history browser over all notifications (archived and unarchived), newest first, timestamp-searchable, right-hand preview, with a keyboard shortcut to permanently delete archived notifications from disk.
  - Hard retention pruning removes entries (archived or not) older than 90 days or beyond 2000 entries (both configurable in TOML).
- **Constraint:**
  - All tmux 3.8+ bindings behind a tmux 3.8+ `%if` version guard in `~/.tmux.conf`.
  - Zero performance regression in `~/scripts/tmux_status_daemon.sh`.
  - Full CLI compatibility with existing `tmux-notify` callers (`jetski-notify`, hooks, `rickstaa/tmux-notify`).
  - Textual installed cleanly in a dedicated Python venv.
  - Legacy Bash `bat`/`less` script preserved intact at `~/scripts/tmux-simple-notification`.
- **Out of scope:**
  - Building a Textual UI for the all-notifications history browser (using `fzf` for V1; may iterate later).
  - Changing `Prefix + C-n`/`C-p` pane cycling.
  - Modifying desktop notification scripts (`notify-send` / `osc99_notify.sh`).
