# Tmux Repeat-Mode & Key-Table Guiding Hints (`tmux-mode-hints`)

Contextual status-line shortcut hints for repeatable (`bind-key -r`) and key-table (`switch-client -T`) tmux modes, styled to match the customized `ble.sh` editing-error (`vbell`) palette.

## Configuration Summary (`.tmux.conf`)

- **Prefix:** `C-a` (`repeat-time 1000` ms)
- **Reload:** `M-R` (no prefix) or `Prefix + M-r`
- **Message styling:** `message-style` uses `fg=#EEDD82,bg=#1C1C1C,bold` to match the customized `ble.sh` visual-bell error colors in `res/dracula_blesh_color_scheme.sh` (`vbell` / `vbell_erase`), with mode-hint badge pills in the inverted `vbell_flash` palette (`bg=#EEDD82,fg=#1C1C1C,bold`).
- **Version compatibility:** Parses cleanly on tmux `>= 3.1`; tmux `3.2+` features (`display-message -d`, `refresh-client` viewport panning) and tmux `3.8+` features (native floating panes, `-T move` key table) are guarded at parse time via `%if` regexes against `#{version}`.

## How It Works

Two server command aliases drive the hints in `.tmux.conf`:

- `hint-repeat` (`command-alias[100]`) → `display-message -d 1000` on tmux `3.2+` (matching `repeat-time 1000`; falls back to `display-message` on `< 3.2`)
- `hint-table` (`command-alias[101]`) → `display-message -d 0` on tmux `3.2+` (stays visible until the next keypress in an untimed key table; falls back to `display-message` on `< 3.2`)

| Mode | Trigger | Repeatable / Active Keys | Hint Behavior |
| --- | --- | --- | --- |
| **Pane resize** | `Prefix + C-Arrows` (and `C-S-Arrows` on tmux `3.8+` floating panes) | `C-Arrows` (resize / right+bottom border), `C-S-Arrows` (floating left+top border) | Resets on each repeat; disappears after `repeat-time` (1000 ms) or immediately on any non-repeat key. Adapts dynamically via `#{pane_floating_flag}`. |
| **Floating pane move** *(built-in `3.8+`)* | `Prefix + g` (`-T move`) | `1`–`4`/`Arrows` (snap), `M-1`–`4`/`M-Arrows` (half), `0` (fill), `,`/`.` (menus), `C-Arrows` (10-cell nudge), `C-S-Arrows` (1-cell nudge) | Stays visible (`-d 0`) while waiting in `-T move`; one-shot keys execute and dismiss it; `C-`/`C-S-Arrows` transition to the 1000 ms repeat nudge hint. |
| **Cycle panes** | `Prefix + C-n` / `C-p` | `C-n` (next), `C-p` (prev, keeps zoom) | Timed repeat hint (1000 ms). |
| **Swap panes** | `Prefix + M-Up` / `M-Down` | `M-Up` (swap up), `M-Down` (swap down) | Timed repeat hint (1000 ms). |
| **Swap windows** | `Prefix + M-Left` / `M-Right` | `M-Left` (move left), `M-Right` (move right) | Timed repeat hint (1000 ms) that redraws status-left and the window list on every press, with the keys where status-right normally is, so each swap shows as it happens. |
| **Pan viewport** *(built-in `3.2+`)* | `Prefix + S-Arrows` / `Del` (`DC`) | `S-Arrows` (pan 10 cells), `Del` (reset centering) | Timed repeat hint (1000 ms). |

## Important `display-message` Caveats

- **Never pass `-N` to `display-message` on repeat or key-table hints.** `-N` makes tmux ignore/swallow *all* keystrokes until the delay expires, which completely breaks `-r` repeat chaining and early exit. Without `-N`, pressing a repeat key executes it and resets the timer seamlessly, and pressing any non-repeat key dismisses the message immediately while passing the key through normally.
- **Keep `hint-repeat` delay in sync with `repeat-time`.** `display-message -d` requires a literal integer (it rejects format strings like `#{repeat-time}` with `delay invalid`), so updating `repeat-time` in `.tmux.conf` also requires updating the `-d` value in `command-alias[100]`.
- **Use `-d 0` (`hint-table`) only on untimed key-table entries** (such as `Prefix + g` → `switch-client -T move`), never on `-r` repeat bindings (since `-d 0` never times out on its own).
- **Escape literal commas inside `#{?...}` format conditionals as `#,`** (for example `#,/.` in `@hint_move`) so tmux does not treat the comma as the delimiter between the true and false branches.
- **Avoid error keywords in hint text.** `display-message` output is recorded in `tmux show-messages`, and regression tests scan `show-messages` for words like `error`, `invalid`, `unknown`, and `can't`.
- **Trigger timing:** For `prefix`-table `-r` bindings, the hint appears after the first action key (e.g. `C-a` then `C-Right`), not on bare `C-a`, because tmux does not yet know which repeat group you intend to enter. Dedicated key tables (`Prefix + g`) show their hint immediately upon entry.
- **Status daemon compatibility:** `scripts/tmux_status_daemon.sh` updates `status-right` every second via `tmux set -g status-right ...`; tmux keeps an active `display-message` visible across those updates until its timer expires or a key dismisses it.
- **A message freezes the status bar.** tmux does not redraw the status bar while a message is up: before 3.8 the message replaces it, and 3.8 draws the message over a frozen copy of it. A hint for an action that only shows in the status bar must draw that part itself. Otherwise, the change stays hidden until the hint expires. Window swaps are the only such case: `@hint_win_swap` expands `@hint_status_lw`, which is `status-format[0]` with its status-right section cut off at load time by a `#{s/...}` substitution. `fill=` repaints the rest of the line in status-style's background.

## Regression Tests

```bash
bash ~/scripts/tests/test_tmux_mode_hints.sh
bash ~/scripts/tests/test_tmux_floating_keybindings.sh
bash ~/scripts/tests/test_tmux_pane_index_switch.sh
bash ~/scripts/tests/test_tmux_osc52.sh
```

## google_office: tmux < 3.8 fallback

The gMac now runs Homebrew's tmux 3.8 (`/opt/homebrew/bin/tmux`); before that it ran 3.7b. The `< 3.8` support stays in case it ever has to go back:

- tmux 3.7b can already create floating panes with `new-pane`, but the config skips every 3.8+ binding: there is no `Prefix + g` move table and no `C-S-Arrow` border resize. The `< 3.8` branch therefore sets `@hint_resize` to the plain `C-←/→/↑/↓: resize pane` text, so the hint on a floating pane never lists keys that are not bound. (3.7b's `resize-pane -L`/`-R` do not change a floating pane's width.)
- On tmux < 3.8, `test_tmux_mode_hints.sh` runs `< 3.8` checks in place of the 3.8+ scenarios. To run them, set `TMUX_BIN` to a tmux 3.7b binary.
