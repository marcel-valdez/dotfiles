# Spec: Tmux Floating Pane Keybindings (`tmux-floating-keybindings`) — V1

Module id: `tmux-floating-keybindings`
Capability map: [capability-map.md](capability-map.md)
Intent: [docs/intent/tmux-floating-panes-and-notifications.md](../docs/intent/tmux-floating-panes-and-notifications.md)

## Objective

Add ergonomic, repeatable keyboard controls for moving and resizing tmux 3.8+ native floating panes in `~/.tmux.conf`, safely isolated behind a parse-time tmux 3.8+ version guard so older machines sharing this dotfiles repository load `~/.tmux.conf` cleanly without errors or unwanted overrides. Free the unused `Prefix + n` and `Prefix + p` bindings in preparation for the notification toggle shortcut while keeping `Prefix + C-n`/`C-p` pane cycling intact and `Prefix + b` unbound.

## Tech Stack

- **Target runtime:** tmux 3.8+ (guarded parse-time via `%if` + `#{m/r:...,#{version}}`; backwards-compatible parse on tmux ≥ 3.1)
- **Terminal emulators:** Kitty (`xterm-kitty`, `extkeys` enabled) and WezTerm (`wezterm*`)
- **Test harness:** Bash + Python 3 stdlib (`pty`, `subprocess`) isolated nested-tmux server (matching `~/scripts/tests/test_tmux_pane_index_switch.sh`)

## Commands

- **Reload tmux config manually:** `tmux source-file "${HOME}/.tmux.conf"`
- **Run regression tests:** `bash ~/scripts/tests/test_tmux_floating_keybindings.sh`
- **Run existing pane-switch regression tests (non-regression):** `bash ~/scripts/tests/test_tmux_pane_index_switch.sh`
- **Inspect bound keys in live session:** `tmux list-keys -T move; tmux list-keys -T prefix | grep -E 'C-(S-)?(Left|Right|Up|Down)| (n|p|b|g) '`

## Project Structure

```text
~/.tmux.conf                                      → Guarded tmux 3.8+ floating-pane move/resize bindings + unbind n/p
~/.gitignore                                      → Allowlist !docs/, !docs/**, !spec/, !spec/**
~/scripts/tests/test_tmux_floating_keybindings.sh → Isolated nested-tmux test suite for guard, move, resize, and unbinds
~/spec/capability-map.md                          → Approved module capability map
~/spec/SPEC-tmux-floating-keybindings.md          → This specification
```

## Detailed Requirements

### 1. Tmux 3.8+ Version Guard

- Wrap all tmux 3.8+ floating-pane bindings in a single `%if` block in `~/.tmux.conf` that evaluates synchronously at parse time with zero subprocesses:
  ```tmux
  %if "#{m/r:^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master),#{version}}"
  ```
- Must evaluate to **true** for: `3.8`, `3.8a`, `3.9`, `3.10`, `4.0`, `10.0`, `next-3.8`, `next-3.9`, `next-4.0`, `master`.
- Must evaluate to **false** for: `3.0`, `3.1`, `3.2a`, `3.6a`, `3.7`, `next-3.7`, `2.9a`.

### 2. Floating Pane Movement (`Prefix + g` / `-T move` key table)

- Reuse tmux 3.8's built-in `Prefix + g` (`switch-client -T move`) table so existing snap/corner/menu bindings (`0`, `1`–`4`, `Up/Down/Left/Right`, `M-*`, `,`, `.`) continue working unchanged.
- Add repeatable (`-r`) 10-cell (`C-Arrow`) and 1-cell (`C-S-Arrow`) directional movement bindings in `-T move`, guarded on `#{pane_floating_flag}` so they do not affect tiled panes:
  - `C-Left` → `if-shell -F "#{pane_floating_flag}" { move-pane -L 10 }`
  - `C-Right` → `if-shell -F "#{pane_floating_flag}" { move-pane -R 10 }`
  - `C-Up` → `if-shell -F "#{pane_floating_flag}" { move-pane -U 10 }`
  - `C-Down` → `if-shell -F "#{pane_floating_flag}" { move-pane -D 10 }`
  - `C-S-Left` → `if-shell -F "#{pane_floating_flag}" { move-pane -L 1 }`
  - `C-S-Right` → `if-shell -F "#{pane_floating_flag}" { move-pane -R 1 }`
  - `C-S-Up` → `if-shell -F "#{pane_floating_flag}" { move-pane -U 1 }`
  - `C-S-Down` → `if-shell -F "#{pane_floating_flag}" { move-pane -D 1 }`
- Because `-r` is set on each `-T move` arrow binding, repeated taps within `repeat-time` (1000ms) stay in `-T move` without re-pressing `Prefix + g`.

### 3. Floating Pane Border Resizing (`Prefix + C-Arrow` and `Prefix + C-S-Arrow`)

- **Right and bottom borders** (`Prefix + C-Left/Right/Up/Down`, repeatable `-r`):
  - Empirically verified tmux 3.8 default bug: built-in `C-Up`/`C-Left` check `#{?floating_pane_flag}` (which is always empty) instead of `#{pane_floating_flag}`. Override explicitly inside the 3.8+ guard:
    - `C-Right`: `resize-pane -R 1` (moves right border right on floating panes; resizes right on tiled panes)
    - `C-Left`: `if-shell -F "#{pane_floating_flag}" { resize-pane -R -1 } { resize-pane -L 1 }` (moves right border left on floating panes; standard tiled resize left on tiled panes)
    - `C-Down`: `resize-pane -D 1` (moves bottom border down on floating panes; resizes down on tiled panes)
    - `C-Up`: `if-shell -F "#{pane_floating_flag}" { resize-pane -D -1 } { resize-pane -U 1 }` (moves bottom border up on floating panes; standard tiled resize up on tiled panes)
- **Left and top borders** (`Prefix + C-S-Left/Right/Up/Down`, repeatable `-r`, direct border-movement direction):
  - Guarded on `#{pane_floating_flag}` so tiled panes are untouched:
    - `C-S-Left`: `if-shell -F "#{pane_floating_flag}" { resize-pane -L 1 }` (left border moves left → wider)
    - `C-S-Right`: `if-shell -F "#{pane_floating_flag}" { resize-pane -L -1 }` (left border moves right → narrower)
    - `C-S-Up`: `if-shell -F "#{pane_floating_flag}" { resize-pane -U 1 }` (top border moves up → taller)
    - `C-S-Down`: `if-shell -F "#{pane_floating_flag}" { resize-pane -U -1 }` (top border moves down → shorter)

### 4. Key Slot Cleanup (`Prefix + n`, `Prefix + p`, `Prefix + b`)

- Unbind default `Prefix + n` (`next-window`) and `Prefix + p` (`previous-window`) in `~/.tmux.conf` (outside the 3.8+ guard, since the user never uses them and navigates windows with `C-PPage`/`C-NPage`).
- Preserve `Prefix + C-n` (`select-pane -Z -t :.+`) and `Prefix + C-p` (`select-pane -Z -t :.-`) unchanged.
- Verify `Prefix + b` remains unbound (only `Prefix + C-b` and `Prefix + M-b` exist for clipboard copy).

## Code Style

Follow existing `~/.tmux.conf` conventions: section comments, explicit `bind-key`/`unbind-key`, brace-quoted `{ ... }` blocks for nested conditionals inside `if-shell -F`, and idempotent reloading via `M-r` / `M-R`.

```tmux
# Floating pane movement & border resizing (tmux 3.8+)
%if "#{m/r:^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master),#{version}}"
# Prefix + g enters tmux 3.8's built-in 'move' table.
bind-key -r -T move C-Left    if-shell -F "#{pane_floating_flag}" { move-pane -L 10 }
bind-key -r -T move C-S-Left  if-shell -F "#{pane_floating_flag}" { move-pane -L 1 }

# Floating pane right/bottom border resize (also fixes tmux 3.8's floating_pane_flag typo).
bind-key -r C-Left  if-shell -F "#{pane_floating_flag}" { resize-pane -R -1 } { resize-pane -L 1 }
# Floating pane left/top border resize (arrow direction = border movement direction).
bind-key -r C-S-Left  if-shell -F "#{pane_floating_flag}" { resize-pane -L 1 }
%endif
```

## Testing Strategy

- **Test file:** `~/scripts/tests/test_tmux_floating_keybindings.sh` (executable Bash script matching `test_tmux_pane_index_switch.sh` conventions: isolated `mktemp` `HOME`, private tmux socket `-S`, real PTY client via Python `pty`, `trap cleanup_suite EXIT`).
- **Test cases:**
  1. Version guard regex truth table evaluated via tmux `display-message -p` across `<3.8` (`3.2a`, `3.7`, `next-3.7`), `>=3.8` (`3.8`, `3.8a`, `3.10`, `4.0`, `next-3.9`, `master`).
  2. Config loads cleanly with zero errors on isolated server (`tmux -S ... -f ~/.tmux.conf`).
  3. All 8 `-T move` bindings (`C-` and `C-S-` arrows) and all 8 `-T prefix` resize bindings (`C-` and `C-S-` arrows) exist with `-r` repeat flag; built-in `-T move` bindings (`1`–`4`, `0`, `Up/Down/Left/Right`) remain intact.
  4. Functional move tests on a floating pane: `C-Left`/`C-Right`/`C-Up`/`C-Down` shift `pane_left`/`pane_top` by ±10 while keeping `pane_width`/`pane_height` constant; `C-S-Left`/`C-S-Right`/`C-S-Up`/`C-S-Down` shift by ±1.
  5. Functional resize tests on a floating pane:
     - `C-Right` / `C-Left` grow/shrink width while `pane_left` stays constant.
     - `C-Down` / `C-Up` grow/shrink height while `pane_top` stays constant.
     - `C-S-Left` / `C-S-Right` move `pane_left` left/right and grow/shrink `pane_width` while right edge (`pane_left + pane_width`) stays constant.
     - `C-S-Up` / `C-S-Down` move `pane_top` up/down and grow/shrink `pane_height` while bottom edge (`pane_top + pane_height`) stays constant.
  6. Functional tiled-pane safety tests: `Prefix + C-Left/Right/Up/Down` still resize tiled splits normally; `Prefix + C-S-Arrow` and `-T move C-Arrow` do not error or corrupt tiled panes.
  7. Key slot checks: `Prefix + n`, `Prefix + p`, and `Prefix + b` are unbound; `Prefix + C-n` and `Prefix + C-p` remain bound to pane cycling.

## Boundaries

- **Always:** Run `bash ~/scripts/tests/test_tmux_floating_keybindings.sh` and `bash ~/scripts/tests/test_tmux_pane_index_switch.sh` before committing; verify idempotent `~/.tmux.conf` reload (`source-file`).
- **Ask first:** Changing any existing user keybinding outside `Prefix + n`, `Prefix + p`, and the floating-pane move/resize keys; modifying `terminal-features` or `extended-keys` settings.
- **Never:** Edit `~/.tmux.conf.local`; hardcode hostnames or machine paths; break `~/.tmux.conf` parsing on tmux < 3.8; leave stray background tmux test servers running.

## Success Criteria

- `~/.tmux.conf` reloads cleanly with zero errors on tmux 3.8 (and version-guard regex evaluates `0` for all `< 3.8` versions and `1` for all `>= 3.8` versions).
- Pressing `Prefix + g` followed by `C-Arrow` moves an active floating pane 10 cells per press (repeatable), and `C-S-Arrow` moves it 1 cell per press (repeatable).
- Pressing `Prefix + C-Arrow` resizes right/bottom borders of an active floating pane (repeatable) and still resizes tiled panes normally.
- Pressing `Prefix + C-S-Arrow` resizes left/top borders of an active floating pane in the arrow's direction (repeatable) without breaking tiled panes.
- `Prefix + n`, `Prefix + p`, and `Prefix + b` are unbound; `Prefix + C-n` and `Prefix + C-p` remain intact.
- `bash ~/scripts/tests/test_tmux_floating_keybindings.sh` and `bash ~/scripts/tests/test_tmux_pane_index_switch.sh` pass with 0 failures.

## Out of Scope (Deferred)

- Binding `Prefix + n` to `tmux-notify --toggle` (owned by `tmux-notification-system`).
- 10-cell resize step bindings (e.g., `Prefix + M-C-Arrow`) — deferred to V2 if 1-cell repeatable resize ever feels slow.
- Custom mouse-drag border bindings for floating panes (tmux 3.8 defaults already cover mouse drag/resize).

## Open Questions

None — all keybindings, resize border directions, and version-guard semantics are verified against tmux 3.8.
