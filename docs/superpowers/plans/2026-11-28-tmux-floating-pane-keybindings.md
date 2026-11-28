# Tmux Floating Pane Keybindings Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add tmux 3.8+-guarded floating-pane movement (`Prefix + g` + `C-`/`C-S-` arrows at 1/10 cells) and border resizing (`Prefix + C-`/`C-S-` arrows for right/bottom and left/top edges), unbind unused `Prefix + n`/`p`, and track `docs/` and `spec/` in `.gitignore`.

**Architecture:** All tmux 3.8+ floating-pane keybindings live inside a single parse-time `%if` version-guard block in `~/.tmux.conf` using `#{m/r:...,#{version}}` (zero subprocesses). Repeatable (`-r`) 1-cell and 10-cell move commands extend tmux 3.8's built-in `-T move` table (`Prefix + g`), and repeatable border resize commands override right/bottom (`#{pane_floating_flag}`, fixing tmux 3.8's built-in `#{floating_pane_flag}` typo) and add left/top border resizing via `Prefix + C-S-Arrow`. Verification runs against an isolated nested tmux 3.8 server with a real PTY client.

**Tech Stack:** tmux 3.8+ config (`~/.tmux.conf`), Bash + Python 3 stdlib (`pty`, `subprocess`) test harness.

**Spec:** [spec/SPEC-tmux-floating-keybindings.md](../../../spec/SPEC-tmux-floating-keybindings.md)

## Global Constraints

- Version guard expression: `%if "#{m/r:^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master),#{version}}"` (zero subprocesses at parse time).
- All floating-pane commands guard on `#{pane_floating_flag}` (NOT `#{floating_pane_flag}`).
- `Prefix + n`, `Prefix + p`, and `Prefix + b` must be unbound; `Prefix + C-n` (`select-pane -Z -t :.+`) and `Prefix + C-p` (`select-pane -Z -t :.-`) must remain unchanged.
- Never edit `~/.tmux.conf.local`, hardcode machine hostnames, or modify `terminal-features`/`extended-keys`.
- Both `bash ~/scripts/tests/test_tmux_floating_keybindings.sh` and `bash ~/scripts/tests/test_tmux_pane_index_switch.sh` must pass with 0 failures before committing.

## Review Focus

1. **Multi-digit & suffixed tmux version strings (`3.10`, `3.8a`, `10.0`, `next-3.9`, `master` vs `3.7`, `3.2a`, `next-3.7`):** Regex guard must not fall for lexicographical string comparison traps (`"3.10" < "3.8"`) — pinned in Task 1.
2. **Clamping when moving a floating pane past window boundaries:** Pressing `C-Left` or `C-S-Left` near column `0` (or `C-S-Right` near `window_width`) must clamp cleanly without errors or altering pane width/height — pinned in Task 1.
3. **Repeatable (`-r`) chaining without re-pressing `Prefix` or `g`:** Consecutive `C-Right` taps after a single `Prefix + g` (and consecutive `C-S-Left` taps after a single `Prefix`) within `repeat-time` must move/resize cumulatively — pinned in Task 1 and Task 2.
4. **Minimum-size shrink clamping on floating panes:** Repeatedly shrinking with `C-S-Right` (`resize-pane -L -1`) or `C-Left` (`resize-pane -R -1`) near minimum pane width must clamp gracefully without closing the pane or shifting the opposite border — pinned in Task 2.
5. **Idempotent config reload (`source-file ~/.tmux.conf` multiple times):** Reloading `~/.tmux.conf` twice must produce zero errors, leave `Prefix + n`/`p`/`b` unbound, and keep all `-T move` and `-T prefix` bindings exact — pinned in Task 2.

---

## File Structure

- Modify: `/home/marcel/.gitignore` (lines 41-55) — allowlist `docs/`, `docs/**`, `spec/`, `spec/**` so intent, specs, and plans are tracked in git.
- Modify: `/home/marcel/.tmux.conf` (lines 208-237) — unbind `n` and `p`, add the tmux 3.8+ `%if` guard block with `-T move` floating-pane move bindings and `-T prefix` floating-pane resize bindings.
- Create: `/home/marcel/scripts/tests/test_tmux_floating_keybindings.sh` — isolated nested-tmux regression suite mirroring `~/scripts/tests/test_tmux_pane_index_switch.sh`.

---

### Task 1: Version Guard, Key-Slot Cleanup, `.gitignore` Tracking, & Floating-Pane Move Bindings

**Files:**
- Modify: `/home/marcel/.gitignore:41-55`
- Modify: `/home/marcel/.tmux.conf:208-237`
- Create: `/home/marcel/scripts/tests/test_tmux_floating_keybindings.sh`

**Interfaces:**
- Consumes: tmux 3.8 built-in `Prefix + g` (`switch-client -T move`) table and `~/.tmux.conf` prefix `C-a` (`repeat-time 1000`).
- Produces:
  - `~/.tmux.conf` tmux 3.8+ `%if` guard block (`# Floating pane movement & border resizing (tmux 3.8+)`) reused by Task 2 and `tmux-notification-system`.
  - Unbound `Prefix + n` / `Prefix + p` slots (with `Prefix + b` verified unbound and `Prefix + C-n`/`C-p` intact).
  - Isolated nested-tmux test runner `/home/marcel/scripts/tests/test_tmux_floating_keybindings.sh`.

- [ ] **Step 1: Write the failing test suite for version guard, unbinds, and `-T move` floating-pane movement**

Create `/home/marcel/scripts/tests/test_tmux_floating_keybindings.sh` (`chmod +x`), modeled on `/home/marcel/scripts/tests/test_tmux_pane_index_switch.sh` (throwaway `HOME`, private socket `-S`, Python `pty` client sized `120x40`, `trap cleanup_suite EXIT`, `PASS_COUNT`/`FAIL_COUNT`). Include these test functions and assertions:

```bash
test_version_guard_regex() {
  # Evaluate the exact guard regex via tmux display-message -p on isolated server.
  # Must return 1 for: 3.8, 3.8a, 3.9, 3.10, 4.0, 10.0, next-3.8, next-3.9, next-4.0, master
  # Must return 0 for: 2.9a, 3.0, 3.1, 3.2a, 3.6a, 3.7, next-3.7
}

test_key_slots_and_move_bindings() {
  # list-keys -T prefix:
  #   n is NOT bound to next-window (unbound in module 1; later bound to tmux-notify --toggle in module 2)
  #   p and b have NO binding; C-n and C-p still bind select-pane -Z -t :.+ / :.-
  # list-keys -T move:
  #   -r bindings exist for C-Left, C-Right, C-Up, C-Down (move-pane -L/-R/-U/-D 1)
  #   -r bindings exist for C-S-Left, C-S-Right, C-S-Up, C-S-Down (move-pane -L/-R/-U/-D 10)
  #   built-in -T move bindings (0, 1, 2, 3, 4, Up, Down, Left, Right) remain intact
}

test_floating_pane_move_1_and_10_cells_repeatable_and_clamped() {
  # Create floating pane via: new-pane -X 40 -Y 15 -x 30 -y 10 (focused)
  # Record initial (left, top, w, h).
  # Send Prefix + g then C-Right, then (within repeat-time, NO second Prefix+g) C-Right again:
  #   assert left == init_left + 2, top == init_top, w == init_w, h == init_h
  # Send Prefix + g then C-Left, C-Up, C-Down:
  #   assert each shifts by 1 cell in its direction, w/h unchanged.
  # Send Prefix + g then C-S-Right, C-S-Down, C-S-Left, C-S-Up:
  #   assert each shifts by 10 cells in its direction, w/h unchanged.
  # Move pane near left edge (move-pane -X 2 -Y 2), send Prefix + g then C-S-Left:
  #   assert pane_left == 1 (border at column 0), pane_width == init_w, pane_height == init_h (clamped cleanly).
  # Switch focus to tiled pane, send Prefix + g then C-Right:
  #   assert tiled pane stays tiled (pane_floating_flag == 0) and no tmux error occurs.
}
```

Use CSI-u / xterm arrow key sequences for the PTY client (`C-Left` = `\x1b[1;5D`, `C-Right` = `\x1b[1;5C`, `C-Up` = `\x1b[1;5A`, `C-Down` = `\x1b[1;5B`; `C-S-Left` = `\x1b[1;6D`, `C-S-Right` = `\x1b[1;6C`, `C-S-Up` = `\x1b[1;6A`, `C-S-Down` = `\x1b[1;6B`; Prefix `C-a` = `\x01`).

- [ ] **Step 2: Run the test suite to verify it fails**

Run: `bash ~/scripts/tests/test_tmux_floating_keybindings.sh`
Expected: FAIL — `Prefix + n`/`p` still bound, `-T move` `C-Arrow` and `C-S-Arrow` bindings missing, floating pane does not move.

- [ ] **Step 3: Update `.gitignore` and add unbinds + tmux 3.8+ guard + `-T move` bindings to `~/.tmux.conf`**

1. In `/home/marcel/.gitignore` (after line 43 `!res/*`), add allowlist entries for docs and specs:
   ```gitignore
   !docs/
   !docs/**
   !spec/
   !spec/**
   ```
2. In `/home/marcel/.tmux.conf` under `## Window navigation` (around line 211), unbind unused defaults:
   ```tmux
   unbind-key n
   unbind-key p
   ```
3. In `/home/marcel/.tmux.conf` after `# Pane manipulation` (around line 229), add the tmux 3.8+ `%if` guard block containing the 8 repeatable `-T move` bindings (`C-Left/Right/Up/Down` by `1`, `C-S-Left/Right/Up/Down` by `10`), each guarded with `if-shell -F "#{pane_floating_flag}" { move-pane -<DIR> <N> }`:
   - Exact guard line: `%if "#{m/r:^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master),#{version}}"`
   - Close with `%endif`.

- [ ] **Step 4: Run test suites to verify Task 1 passes**

Run: `bash ~/scripts/tests/test_tmux_floating_keybindings.sh && bash ~/scripts/tests/test_tmux_pane_index_switch.sh`
Expected: PASS — 0 failures in both suites.

- [ ] **Step 5: Commit Task 1**

```bash
git add .gitignore .tmux.conf scripts/tests/test_tmux_floating_keybindings.sh docs/ spec/
git commit -m "feat(tmux): add tmux 3.8+ guard, floating-pane move bindings, and unbind n/p"
```

---

### Task 2: Floating-Pane Border Resizing (`Prefix + C-Arrow` & `Prefix + C-S-Arrow`) & Idempotent Reload Verification

**Files:**
- Modify: `/home/marcel/.tmux.conf` (inside the tmux 3.8+ `%if` block added in Task 1)
- Modify: `/home/marcel/scripts/tests/test_tmux_floating_keybindings.sh`

**Interfaces:**
- Consumes: tmux 3.8+ `%if` guard block in `~/.tmux.conf` and isolated PTY driver in `test_tmux_floating_keybindings.sh` from Task 1.
- Produces:
  - Repeatable `-T prefix` resize bindings for right/bottom (`C-Left/Right/Up/Down`) and left/top (`C-S-Left/Right/Up/Down`) borders inside `~/.tmux.conf`'s tmux 3.8+ `%if` block.

- [ ] **Step 1: Add failing border-resize, clamping, tiled-pane, and reload tests to `test_tmux_floating_keybindings.sh`**

Append these test functions and invoke them from main in `/home/marcel/scripts/tests/test_tmux_floating_keybindings.sh`:

```bash
test_resize_bindings_installed() {
  # list-keys -T prefix:
  #   -r C-Left  contains #{pane_floating_flag} and resize-pane -R -1 and resize-pane -L 1 (NOT floating_pane_flag)
  #   -r C-Right contains resize-pane -R 1
  #   -r C-Up    contains #{pane_floating_flag} and resize-pane -D -1 and resize-pane -U 1 (NOT floating_pane_flag)
  #   -r C-Down  contains resize-pane -D 1
  #   -r C-S-Left  contains #{pane_floating_flag} and resize-pane -L 1
  #   -r C-S-Right contains #{pane_floating_flag} and resize-pane -L -1
  #   -r C-S-Up    contains #{pane_floating_flag} and resize-pane -U 1
  #   -r C-S-Down  contains #{pane_floating_flag} and resize-pane -U -1
}

test_floating_pane_right_bottom_and_left_top_resize() {
  # Floating pane at -X 40 -Y 15 -x 30 -y 10 (inner left=41, top=16, w=28, h=8):
  # 1. Right/bottom via Prefix + C-Right (x2 repeatable): left unchanged, w == init_w + 2.
  # 2. Prefix + C-Left (x2): left unchanged, w == init_w. (Regression check for tmux 3.8 floating_pane_flag bug!)
  # 3. Prefix + C-Down (x2): top unchanged, h == init_h + 2.
  # 4. Prefix + C-Up (x2): top unchanged, h == init_h.
  # 5. Left/top via Prefix + C-S-Left (x2 repeatable): left == init_left - 2, w == init_w + 2, (left + w) constant.
  # 6. Prefix + C-S-Right (x2): left == init_left, w == init_w, (left + w) constant.
  # 7. Prefix + C-S-Up (x2): top == init_top - 2, h == init_h + 2, (top + h) constant.
  # 8. Prefix + C-S-Down (x2): top == init_top, h == init_h, (top + h) constant.
}

test_resize_min_clamp_tiled_safety_and_idempotent_reload() {
  # 1. Min-size shrink clamp: create small floating pane (-x 6 -y 4), send Prefix + C-S-Right 10x:
  #    assert pane still exists, right edge (pane_left + pane_width) unchanged, width >= 1.
  # 2. Tiled pane safety: split window horizontally into 2 tiled panes, focus left tiled pane:
  #    - Send Prefix + C-Right: left tiled pane width increases by 1.
  #    - Send Prefix + C-Left: left tiled pane width returns to original.
  #    - Send Prefix + C-S-Left / C-S-Up: width/height unchanged, pane stays tiled.
  # 3. Idempotent reload: run `source-file ~/.tmux.conf` twice:
  #    assert exit code 0, zero stderr, n not bound to next-window, p/b still unbound, C-S-Left and -T move C-Left still present.
}
```

- [ ] **Step 2: Run test suite to verify new tests fail**

Run: `bash ~/scripts/tests/test_tmux_floating_keybindings.sh`
Expected: FAIL — `C-Left`/`C-Up` still have tmux 3.8's buggy `#{?floating_pane_flag}` default and `C-S-Left/Right/Up/Down` are unbound.

- [ ] **Step 3: Add right/bottom and left/top border resize bindings inside the tmux 3.8+ `%if` block in `~/.tmux.conf`**

Inside the `%if` block created in Task 1 in `/home/marcel/.tmux.conf`, add the 8 repeatable (`-r`) `-T prefix` resize bindings:
- Right & bottom borders:
  - `bind-key -r C-Right resize-pane -R 1`
  - `bind-key -r C-Left  if-shell -F "#{pane_floating_flag}" { resize-pane -R -1 } { resize-pane -L 1 }`
  - `bind-key -r C-Down  resize-pane -D 1`
  - `bind-key -r C-Up    if-shell -F "#{pane_floating_flag}" { resize-pane -D -1 } { resize-pane -U 1 }`
- Left & top borders (floating panes only, arrow direction = border movement direction):
  - `bind-key -r C-S-Left  if-shell -F "#{pane_floating_flag}" { resize-pane -L 1 }`
  - `bind-key -r C-S-Right if-shell -F "#{pane_floating_flag}" { resize-pane -L -1 }`
  - `bind-key -r C-S-Up    if-shell -F "#{pane_floating_flag}" { resize-pane -U 1 }`
  - `bind-key -r C-S-Down  if-shell -F "#{pane_floating_flag}" { resize-pane -U -1 }`

- [ ] **Step 4: Run all tmux config regression suites to verify pass**

Run: `bash ~/scripts/tests/test_tmux_floating_keybindings.sh && bash ~/scripts/tests/test_tmux_pane_index_switch.sh`
Expected: PASS — 0 failures in both suites.

- [ ] **Step 5: Commit Task 2**

```bash
git add .tmux.conf scripts/tests/test_tmux_floating_keybindings.sh
git commit -m "feat(tmux): add floating-pane left/top and fixed right/bottom border resize bindings"
```
