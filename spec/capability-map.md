# Capability Map: Tmux Floating Panes & Notification System

Date: 2026-11-27
Status: Approved
Intent: [docs/intent/tmux-floating-panes-and-notifications.md](../docs/intent/tmux-floating-panes-and-notifications.md)

| Module id | Responsibility | Depends on | Spec |
|---|---|---|---|
| `tmux-floating-keybindings` | `~/.tmux.conf` tmux 3.8+ `%if` version guard, repeatable `Prefix + g` floating-pane movement (`C-`/`C-S-` arrows, 1/10 cells), repeatable `Prefix + C-`/`C-S-` right/bottom/left/top border resizing (fixing tmux 3.8's `#{floating_pane_flag}` typo with `#{pane_floating_flag}`), unbinding unused `Prefix + n`/`p`, `.gitignore` allowlist updates for `docs/` and `spec/`, and nested-tmux regression tests | — | [SPEC-tmux-floating-keybindings.md](SPEC-tmux-floating-keybindings.md) |
| `tmux-notification-system` | Preserve legacy Bash script at `~/scripts/tmux-simple-notification`, TOML configuration, SQLite notification store with 24h auto-archive and 90d/2000-entry hard retention, Textual live notification viewer (tmux 3.8+ unfocused floating pane with cross-window follow + `<3.8` `display-popup` mode), zero-cost `@notify_unread` status-bar badge and `Prefix + n` toggle wiring in `~/.tmux.conf`, `fzf` all-history browser, `~/bin/tmux-notify` CLI entrypoint, and unit + nested-tmux integration tests | `tmux-floating-keybindings` | [SPEC-tmux-notification-system.md](SPEC-tmux-notification-system.md) |

**Build order:** `tmux-floating-keybindings` → `tmux-notification-system`

## Module Boundary Contract

- `tmux-floating-keybindings` owns the tmux 3.8+ version guard in `~/.tmux.conf`, the floating-pane movement and border-resize bindings, and unbinding `Prefix + n` and `Prefix + p`.
- `tmux-notification-system` consumes the tmux 3.8+ `%if` guard block and the freed `Prefix + n` slot in `~/.tmux.conf` to wire `Prefix + n` (`tmux-notify --toggle`), window/session follow hooks, and the `@notify_unread` status-bar badge.
