# Spec: Tmux Notification System (`tmux-notification-system`) — V1

Module id: `tmux-notification-system`
Capability map: [capability-map.md](capability-map.md)
Depends on: [`tmux-floating-keybindings`](SPEC-tmux-floating-keybindings.md)
Intent: [docs/intent/tmux-floating-panes-and-notifications.md](../docs/intent/tmux-floating-panes-and-notifications.md)

## Objective

Replace the blocking, modal Bash/`bat`/`less` popup script at `~/bin/tmux-notify` with a unified, persistent notification system built around a SQLite store, a TOML configuration file, a Textual live notification viewer, and an `fzf` all-history browser, while preserving the legacy Bash script at `~/scripts/tmux-simple-notification`. On tmux 3.8+, notifications pop up in a single non-modal, unfocused floating pane (configurable) that follows window/session switches, stays above zoomed panes, dynamically adapts overflow/paging to pane resizing, and pushes an unread badge into the status bar at zero runtime cost to `tmux_status_daemon.sh`. On tmux < 3.8, the exact same Textual viewer runs inside `display-popup` in popup mode where action keys operate normally and any other key dismisses immediately.

## Tech Stack

- **Language & runtime:** Python 3.11+ (current host: Python 3.14.4), stdlib `sqlite3`, `tomllib`, `asyncio`, `signal`, `subprocess`
- **Live viewer TUI:** `textual` (installed in dedicated venv `~/.local/share/tmux-notify/venv/`) + `rich` (Textual dependency) for ANSI/Markdown rendering and width-aware wrapping
- **History browser:** `fzf` (current host: `0.74.3`) invoking `tmux-notify --preview <id>` and `tmux-notify --delete-archived`
- **Tmux integration:** tmux 3.8+ (`new-pane -d -A`, `resize-pane`, `move-pane`, `%if` guard, hooks) with tmux < 3.8 fallback (`display-popup`)
- **Testing:** `pytest` (installed in the dedicated venv alongside `textual`) for Python unit & Textual headless `Pilot` UI tests + Bash nested-tmux integration test suite

## Commands

- **Bootstrap / update dedicated venv:** `bash ~/scripts/setup_tmux_notify_venv.sh`
- **Send a notification (backwards-compatible CLI):** `~/bin/tmux-notify [--select-pane %ID] [--session NAME] [--] [title] <message...>`
- **Toggle / focus / dismiss viewer:** `~/bin/tmux-notify --toggle`
- **Open all-history `fzf` browser:** `~/bin/tmux-notify --history`
- **Run Python unit + Textual Pilot tests:** `~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests -v`
- **Run nested-tmux integration tests:** `bash ~/scripts/tests/test_tmux_notify_v2.sh`
- **Run preserved legacy simple-notification tests:** `bash ~/scripts/tests/test_tmux_simple_notification.sh`

## Project Structure

```text
~/bin/tmux-notify                                 → Executable launcher delegating to ~/lib/tmux_notify CLI via dedicated venv
~/scripts/tmux-simple-notification                → Legacy Bash/bat/less popup script moved intact from ~/bin/tmux-notify
~/scripts/setup_tmux_notify_venv.sh               → Idempotent venv bootstrap script (~/.local/share/tmux-notify/venv)
~/scripts/tmux_status_daemon.sh                   → Embed zero-cost #{?#{>:#{@notify_unread},0},...} format in NEW_STATUS
~/.tmux.conf                                      → Prefix + n binding, 3.8+ follow hooks, status-right-length bump, @tnotify-custom-cmd update
~/.gitignore                                      → Allowlist !lib/tmux_notify/, !lib/tmux_notify/**, !scripts/tmux-simple-notification
~/lib/tmux_notify/
  __init__.py                                     → Package metadata
  config.py                                       → TOML loader, defaults, validation, XDG path resolution
  store.py                                        → SQLite WAL store, sorting, read/archive/delete, 24h auto-archive, 90d/2000 prune
  sanitize.py                                     → Terminal control-sequence sanitization (preserves valid SGR ANSI & UTF-8)
  tmux_ctl.py                                     → Tmux version detection, floating-pane/popup orchestration, follow, resize, @notify_unread sync, viewer PID signaling
  viewer.py                                       → Textual live notification viewer app (floating-pane mode & <3.8 popup mode)
  history.py                                      → fzf all-history launcher, list formatter, Rich preview renderer, archived deletion
  cli.py                                          → CLI argument parser (notification ingest + --toggle/--history/--viewer/--follow/--preview/--delete-archived/--list-history)
  tests/
    test_config.py                                → TOML defaults, partial overrides, invalid-value clamping
    test_store.py                                 → Sorting, read rotation, single/bulk archive, 24h auto-archive, 90d & 2000-entry hard prune
    test_viewer.py                                → Textual Pilot tests: live arrival, pager freeze/unfreeze, dynamic overflow on resize, rotation, bulk archive, popup-mode any-key dismiss
    test_history.py                               → History formatting, timestamp filtering fields, preview rendering, delete-archived
~/scripts/tests/test_tmux_notify_v2.sh            → Nested-tmux E2E tests (3.8+ floating pane unfocused/follow/zoom/resize/toggle, status badge, <3.8 popup mode)
~/scripts/tests/test_tmux_simple_notification.sh  → Existing legacy test suite retargeted to ~/scripts/tmux-simple-notification

Runtime / User State (NOT in git):
~/.config/tmux-notify/config.toml                 → User TOML configuration (optional; defaults apply if absent)
~/.local/share/tmux-notify/venv/                  → Dedicated Python virtualenv (textual, pytest)
~/.local/share/tmux-notify/notifications.db       → SQLite database (WAL mode)
$XDG_RUNTIME_DIR/tmux-notify/                     → Viewer PID registry + transient UI state JSON (0700)
```

## Detailed Requirements

### 1. Legacy Script Preservation

- Move `~/bin/tmux-notify` intact to `~/scripts/tmux-simple-notification` (`chmod +x`).
- Rename/retarget `~/scripts/tests/test_tmux_notify.sh` → `~/scripts/tests/test_tmux_simple_notification.sh` with default `TMUX_NOTIFY="${HOME}/scripts/tmux-simple-notification"` so all existing legacy tests remain runnable and green.

### 2. TOML Configuration (`~/.config/tmux-notify/config.toml`)

Missing file or omitted keys fall back cleanly to defaults below; invalid values log a warning to stderr and fall back to defaults without crashing.

```toml
[behavior]
steal_focus = false                 # false: open unfocused (new-pane -d -A); true: focus immediately
follow_window = true                # true: move/reopen active viewer across window/session switches (3.8+)
auto_expand_window_on_page = false  # true: always expand floating pane window when entering pager mode
auto_expand_below_width = 120       # auto-expand on page when client_width < N (0 disables threshold)
show_status_badge = true            # true: sync unread count to tmux @notify_unread

[geometry]
position = "top-right"              # top-right | top-left | bottom-right | bottom-left | centre
compact_width = 56                  # columns (clamped to client width)
compact_height = 10                 # rows (clamped to client height)
expanded_width = "80%"              # columns or percentage of window width
expanded_height = "80%"             # rows or percentage of window height
history_width = "90%"               # columns or percentage for fzf history pane
history_height = "85%"              # rows or percentage for fzf history pane

[retention]
auto_archive_hours = 24             # auto-archive unarchived items older than N hours (0 disables)
max_age_days = 90                   # hard-delete entries (archived or not) older than N days
max_entries = 2000                  # hard-delete oldest entries beyond N total rows (archived or not)

[keys]
# Viewer keys (Emacs-style; each accepts a single key string or list of Textual key names)
next = ["ctrl+n", "tab"]                           # next notification
prev = ["ctrl+p", "shift+tab"]                     # previous notification
page = ["ctrl+v", "p"]                             # toggle in-pane pager mode
expand_window = ["alt+z"]                          # toggle compact <-> expanded floating pane (3.8+ only)
archive = ["e"]                                    # archive current notification
archive_read = ["ctrl+e"]                          # archive all read notifications
archive_older = ["E", "ctrl+shift+e", "ctrl+E"]    # archive current and all older active notifications
archive_all = ["alt+E", "alt+shift+e"]             # archive all active notifications and close
history = ["ctrl+s"]                               # open fzf all-history browser in new floating pane
help = ["?"]                                       # toggle keyboard shortcuts & actions help overlay
hide = ["ctrl+g", "q", "escape"]                   # collapse overlay/pager, or hide viewer without archiving
# fzf history browser delete keys
history_delete_selected = "ctrl-delete"            # permanently delete selected notification(s) (archived or not)
history_delete_archived = "shift-delete"           # permanently delete all archived notifications
```

### 3. SQLite Store, Sorting, Auto-Archive & Retention (`store.py`)

- **Database:** `~/.local/share/tmux-notify/notifications.db` (overridable via `TMUX_NOTIFY_DB` env var for tests), opened with `PRAGMA journal_mode=WAL; PRAGMA busy_timeout=5000;`.
- **Schema (`notifications`):**
  - `id INTEGER PRIMARY KEY AUTOINCREMENT`
  - `created_at REAL NOT NULL` (UTC Unix timestamp with microsecond precision)
  - `title TEXT NOT NULL`
  - `message TEXT NOT NULL`
  - `source_pane TEXT` (nullable tmux pane ID, e.g. `%12`)
  - `source_session TEXT` (nullable tmux session name)
  - `is_read INTEGER NOT NULL DEFAULT 0` (`0` = unread, `1` = read)
  - `is_archived INTEGER NOT NULL DEFAULT 0` (`0` = active, `1` = archived)
  - `read_at REAL`
  - `archived_at REAL`
- **Index:** `idx_notifications_active ON notifications(is_archived, is_read, created_at DESC, id DESC)` and `idx_notifications_created ON notifications(created_at DESC, id DESC)`.
- **Active queue sort order (`is_archived = 0`):** `ORDER BY is_read ASC, created_at DESC, id DESC` — unread notifications first (newest → oldest), then read notifications (newest → oldest).
- **All-history sort order (archived + unarchived):** `ORDER BY created_at DESC, id DESC` — newest first, oldest last.
- **Auto-archive sweep (`apply_retention(now)`):**
  1. If `auto_archive_hours > 0`: `UPDATE notifications SET is_archived = 1, archived_at = ? WHERE is_archived = 0 AND created_at <= ?` (`now - auto_archive_hours * 3600`).
  2. Hard age prune: `DELETE FROM notifications WHERE created_at < ?` (`now - max_age_days * 86400`), regardless of `is_archived`.
  3. Hard count prune: if `COUNT(*) > max_entries`, delete all rows outside the newest `max_entries` rows (`ORDER BY created_at DESC, id DESC LIMIT max_entries`), regardless of `is_archived`.
- Retention runs automatically on every `insert()`, viewer startup/refresh, and history load.

### 4. Textual Live Notification Viewer (`viewer.py`)

- **Visual layout (top to bottom):**
  1. **Header bar (1 row):** Unread badge (`● N unread`, highlighted when `N > 0`, muted `0 unread` when `0`), queue position (`idx/total`), notification title (truncated cleanly with ellipsis if wider than header), local timestamp (`HH:MM` if today, `MM-DD HH:MM` if older), and `[↵ pane]` indicator when `source_pane` is set.
  2. **Body viewport (flexible height):** Renders sanitized message via Rich (supports both valid ANSI SGR escapes and Markdown rendering, dynamically word-wrapped to exact current inner pane width on every Textual `Resize` event).
  3. **Dynamic overflow indicator (1 row, shown ONLY when not in pager mode and rendered body lines exceed viewport height):** e.g. `... press [C-v / p] to page ...` (updates live whenever the user resizes the floating pane via tmux `Prefix + C-Arrow`/`C-S-Arrow` or mouse!).
  4. **Action footer (1 row, prominent, adapts to width):** Displays the main actions directly on the viewer — e.g. `[e]arch [C-e]read [E]older [M-S-e]all [C-n/p]nav [C-v/p]page [M-z]size [C-s]hist [?]help` (when paging: `PAGER  C-n/p C-v/M-v M-</>  [C-g/q/Esc/p] collapse  [M-z]size  [?]help`).
- **Help overlay (`?`):**
  - Pressing `?` toggles a scrollable in-viewer help view listing every configured keyboard shortcut (reflecting any overrides in `config.toml`) and its action description (navigation, paging/window sizing, single & bulk archiving, history browser, pane jump, hide).
  - While the help overlay is open, `?`, `C-g`, `q`, or `Esc` closes the help overlay and returns to the notification (without closing the viewer). In `--popup-mode`, `?` is treated as an action key (does not dismiss the popup) and exiting help returns to the notification.
- **Live update & pager-lock semantics:**
  - Viewer registers its PID under `$XDG_RUNTIME_DIR/tmux-notify/viewers/<pid>` and installs an asyncio `SIGUSR1` handler (plus lightweight fallback check on focus/key events).
  - When a new notification arrives (`SIGUSR1`):
    - If **not in pager mode**: reload active queue and automatically switch view to index `0` (newest unread notification).
    - If **in pager mode**: stay pinned on the currently displayed notification ID and scroll offset (only updating header unread count & queue total). Mark `pending_jump_to_latest = True`.
    - When exiting pager mode (`C-g`, `q`, `Esc`, or `p` while paging): collapse pager mode, restore compact pane geometry if pager entry auto-expanded it, and if `pending_jump_to_latest` is True (a newer notification arrived while paging), immediately switch to index `0` (latest notification).
- **Rotation & read semantics (`C-n`/`Tab` forward, `C-p`/`Shift-Tab` backward):**
  - Moving forward (`C-n`/`Tab`) from notification `X`:
    1. If `X` is unread, mark `X` as read in SQLite (`is_read = 1, read_at = now`) and sync `@notify_unread`.
    2. Reload active queue sorted by `(is_read ASC, created_at DESC, id DESC)`.
    3. If `X` was unread: select the new index `0` if there are still unread items (the next newest unread item), or if unread just dropped to `0`, select the next read item after `X` (wrapping around) so the user never sees `X` immediately repeat unless `X` is the only active item.
    4. If `X` was already read: advance to `(current_pos + 1) % len(queue)`.
  - Moving backward (`C-p`/`Shift-Tab`) moves to `(current_pos - 1) % len(queue)` (and marks `X` read if it was unread, syncing `@notify_unread`).
- **Single & Bulk Archiving (grouped on `e`):**
  - `e` (Archive current): Capture the next target ID in queue order (the item immediately following current — i.e., the notification sent before it — or previous if current was last), mark current `is_archived = 1`, sync `@notify_unread`. If active queue becomes empty, auto-close viewer (`@notify_open 0`); otherwise display the captured next notification.
  - `C-e` (Archive all read): Mark all active items with `is_read = 1` as archived, sync `@notify_unread`. If active queue becomes empty, auto-close viewer; otherwise stay on current if still active or jump to index `0`.
  - `C-S-e` / `E` (Archive this and older): Mark all active items with `created_at < current.created_at OR (created_at == current.created_at AND id <= current.id)` as archived, sync `@notify_unread`. If active queue becomes empty, auto-close; otherwise jump to index `0`.
  - `M-S-e` (`alt+E` / `alt+shift+e`, Archive all): Mark all active items as archived, sync `@notify_unread`, immediately auto-close viewer.
- **Window-Grow (`M-z` only) vs Pager (`C-v` / `p`):**
  - `C-v` or `p` enters pager mode (in-pane Emacs-style vertical scroll: `C-n`/`Down` line down, `C-p`/`Up` line up, `C-v`/`Space`/`PgDn` page down, `M-v`/`Backspace`/`PgUp` page up, `M-<`/`Home` top, `M->`/`End` bottom; `C-g`/`q`/`Esc`/`p` exits pager mode).
  - `M-z` ONLY (`alt+z`) toggles floating-pane window size between compact geometry (saving current compact geometry before growing) and `expanded_width` × `expanded_height` centered via `tmux resize-pane` + `tmux move-pane -P centre` (tmux 3.8+ floating pane only).
  - Auto-expand on page: when running in a tmux 3.8+ floating pane, entering pager mode automatically grows the window (if not already grown) whenever `auto_expand_window_on_page = true` **OR** (`auto_expand_below_width > 0` and current `client_width < auto_expand_below_width`), and exiting pager mode restores the saved compact geometry (if pager entry was what grew it).
- **Jump to originating pane (`Enter`):**
  - If current notification has non-empty `source_pane`: verify target pane exists via `tmux list-panes -a -F '#{pane_id}'`. If found, mark current read, sync `@notify_unread`, switch client / select target pane (`tmux switch-client -t <pane>` + `tmux select-pane -t <pane>`). If missing, display brief non-destructive status toast (`Pane <id> no longer exists`).
- **Auto-close & explicit hide:**
  - Auto-closes ONLY when active (unarchived) queue length hits `0` (NOT when unread hits `0` while read unarchived items remain).
  - Explicit hide (`C-g`, `q`, or `Esc` outside pager/help mode, or `Prefix + n` while viewer pane is focused) exits the viewer and clears `@notify_open` without archiving any notifications.
- **Tmux < 3.8 Popup Mode (`--popup-mode`):**
  - Launched inside `tmux display-popup` when server version < 3.8.
  - All configured action keys (`C-n`/`Tab`, `C-p`/`S-Tab`, `C-v`/`p`, `e`, `C-e`, `E`/`C-S-e`, `M-S-e`, `C-s`, `?`, `Enter`, plus Emacs pager navigation keys while paging) work identically (`M-z` is ignored/hidden since `display-popup` cannot dynamically resize).
  - Outside pager/help mode, pressing **any other key** immediately dismisses/closes the popup! (Mouse wheel/click events are NOT treated as dismiss keys.)

### 5. `fzf` All-History Browser (`history.py`)

- Triggered via `C-s` ONLY inside the viewer OR `~/bin/tmux-notify --history` (and opened automatically by `Prefix + n` when no unarchived notifications exist).
- Opens in a **separate** tmux 3.8+ floating pane (`new-pane -A -x <history_width> -y <history_height> -T "Notification History"`) centered via `move-pane -P centre`, or `display-popup` on tmux < 3.8.
- **List source (`tmux-notify --list-history`):**
  - Runs `apply_retention()` first so expired entries are gone.
  - Outputs one tab-delimited line per notification ordered `created_at DESC, id DESC`:
    `<id>\t<YYYY-MM-DD HH:MM:SS>\t<status_badge>\t<title> — <collapsed_single_line_message>`
  - `fzf` runs with `--multi --with-nth=2.. --delimiter='\t' --ansi --no-sort` so users can fuzzy-filter by **timestamp**, status, title, or message body, while keeping exact newest-first ordering when query is empty.
- **Preview pane (`--preview`):**
  - Right-hand preview (`--preview-window=right:55%:wrap`) calls `tmux-notify --preview {1} "$FZF_PREVIEW_COLUMNS"`, rendering full header metadata (timestamp, status, title, originating pane) + width-wrapped Rich/ANSI/Markdown body.
- **Shortcuts inside `fzf`:**
  - `C-n` / `C-p`: move selection down / up (Emacs navigation; standard `fzf` arrows also work).
  - `Tab`: multi-select entries.
  - `Ctrl-Delete` (`[keys].history_delete_selected`, default `ctrl-delete`): Permanently delete the currently highlighted (or `Tab` multi-selected) notification(s) from SQLite regardless of archived state (`tmux-notify --delete-ids {+1}`), sync `@notify_unread`, signal open viewers (`SIGUSR1`), and `reload(tmux-notify --list-history)`.
  - `Shift-Delete` (`[keys].history_delete_archived`, default `shift-delete`): Permanently delete all **archived** notifications from SQLite (`tmux-notify --delete-archived`) and `reload(tmux-notify --list-history)`.
  - `Enter`: If selected item has a live `source_pane`, jump to it; otherwise close history pane cleanly.
  - `C-g` / `Esc` / `Ctrl-C`: Close history pane.

### 6. Tmux Wiring, Cross-Window Follow, & Zero-Cost Status Bar (`tmux_ctl.py`, `.tmux.conf`, `tmux_status_daemon.sh`)

- **CLI interface (`~/bin/tmux-notify`):**
  - Preserves existing notification call contract (non-blocking — exits `0` immediately after persisting & signaling/spawning):
    - `tmux-notify [--select-pane PANE] [--session SESSION] [--] <title> <message...>`
    - `tmux-notify [--select-pane PANE] [--session SESSION] [--] <message>` (title defaults to `NOTIFICATION`)
  - Control flags (using `--` flags so arbitrary notification titles like `"history"` never collide):
    - `--toggle`, `--history`, `--viewer [--popup-mode]`, `--follow`, `--list-history`, `--preview ID [COLS]`, `--delete-ids ID [ID ...]`, `--delete-archived`, `--sync-badge`, `--setup`.
- **Single viewer floating pane management (tmux 3.8+):**
  - Tagged with pane option `@notify_viewer 1`, tracked via tmux global options `@notify_open` (`1`/`0`) and `@notify_viewer_pane` (`%ID`).
  - Spawned with `new-pane -A` (plus `-d` when `steal_focus = false`) so it stays visible above zoomed panes without unzooming the active window, positioned per `[geometry].position` and sized to `compact_width` × `compact_height`.
  - If a viewer pane already exists on the active window, ingest simply commits to SQLite, updates `@notify_unread`, and sends `SIGUSR1` (zero pane respawn!).
- **Cross-window / cross-session follow (tmux 3.8+, `follow_window = true`):**
  - Wired inside `~/.tmux.conf`'s tmux 3.8+ `%if` guard:
    ```tmux
    set-hook -g after-select-window    'if-shell -F "#{@notify_open}" "run-shell -b \"${HOME}/bin/tmux-notify --follow\"" ""'
    set-hook -g client-session-changed 'if-shell -F "#{@notify_open}" "run-shell -b \"${HOME}/bin/tmux-notify --follow\"" ""'
    ```
  - When `@notify_open` is `0`/empty, tmux evaluates `#{@notify_open}` in memory and spawns **zero subprocesses**.
  - When `@notify_open == 1`, `--follow` checks whether the active client's current window already holds a live `@notify_viewer` pane; if not, it persists transient viewer UI state (`selected_id`, `paging`, `window_expanded`, current pane size), opens a new `-d -A` floating pane in the newly active window restoring that state, and kills the previous window's viewer pane (preserving any zoomed pane on the destination window).
- **`Prefix + n` toggle (`~/.tmux.conf`):**
  - `bind-key n run-shell -b "${HOME}/bin/tmux-notify --toggle"`
  - Behavior:
    - On tmux 3.8+: if `@notify_viewer` pane is live on current window and focused → hide/close it; if live and unfocused → focus it (`select-pane`); if live on another window → follow + focus it; if not open and active unarchived items exist → open focused; if not open and active queue is empty → open `--history` browser.
    - On tmux < 3.8: if active unarchived items exist → open viewer in `display-popup --popup-mode`; else → open `--history` in `display-popup`.
- **Zero-cost status bar unread badge:**
  - `tmux_ctl.py` runs `tmux set-option -g @notify_unread <count>` on every state mutation (insert, read, archive, prune).
  - `~/scripts/tmux_status_daemon.sh` embeds a static tmux format string in `NEW_STATUS` (zero subprocesses, zero file I/O per tick):
    `#{?#{>:#{@notify_unread},0},#[fg=black,bg=yellow,bold] 🔔 #{@notify_unread} #[default],}`
  - Bump `status-right-length` in `~/.tmux.conf` from `100` to `130`.
- **Caller update in `~/.tmux.conf`:**
  - Update `@tnotify-custom-cmd` (line 23) to pass `--select-pane "%${PANE_ID}"` and remove the trailing `; tmux switch-client -t %${PANE_ID}` so `rickstaa/tmux-notify` does not steal focus when `tmux-notify` returns non-blocking.
- **Venv-missing graceful fallback:**
  - If `~/.local/share/tmux-notify/venv/bin/python` does not exist yet on a newly synced machine, `~/bin/tmux-notify` falls back to `~/scripts/tmux-simple-notification` with a stderr hint pointing to `~/scripts/setup_tmux_notify_venv.sh` so notifications never break silently.

## Code Style

- Python 3.11+ with type annotations (`from __future__ import annotations`), `dataclasses`, stdlib `sqlite3`/`tomllib`/`pathlib`, PEP 8 formatting, short focused modules (one responsibility per file).
- Example store interface snippet:

```python
from __future__ import annotations
from dataclasses import dataclass

@dataclass(frozen=True, slots=True)
class Notification:
    id: int
    created_at: float
    title: str
    message: str
    source_pane: str | None
    source_session: str | None
    is_read: bool
    is_archived: bool
```

- Bash scripts follow existing repo style (`set -uo pipefail`, `readonly` constants, quoted variable expansions, `trap cleanup EXIT`).

## Testing Strategy

1. **Python unit tests (`pytest` in dedicated venv):**
   - `test_config.py`: missing file defaults, partial TOML overrides, invalid types/bounds fallback, XDG path resolution.
   - `test_store.py`: insert & sanitize, unread-newest-then-read-newest sort order, mark-read rotation ordering, single archive, archive-all-read, archive-this-and-older (including identical-timestamp tie-breaking by `id`), archive-all, 24h configurable auto-archive, 90-day hard age deletion (archived & unarchived), 2000-entry hard cap deletion (archived & unarchived), `delete_ids` (deletes specified IDs whether archived or not), and `delete_archived` (only deletes archived rows, leaving unarchived untouched).
   - `test_viewer.py` (Textual headless `app.run_test()` / `Pilot`):
     - Displays newest notification on top + unread count.
     - Live arrival (`reload_from_store()`) auto-switches to newer notification when not paging.
     - Entering pager mode (`ctrl+v` / `p`) freezes view on current notification when a newer notification arrives, and exiting pager mode (`ctrl+g`/`q`/`escape`/`p`) immediately switches to the latest notification.
     - Dynamic overflow prompt appears when body > viewport height, disappears when terminal resizes larger (`pilot.resize_terminal(...)`), and reappears when resized smaller.
     - Rotation (`ctrl+n`/`tab`, `ctrl+p`/`shift+tab`) marks unread item read and moves it behind remaining unread items without looping on the same item; unread count decrements.
     - Bulk archiving (`ctrl+e`, `E`/`ctrl+shift+e`, `alt+E`/`alt+shift+e`) and single archive (`e` advancing to next item); auto-close triggers ONLY when unarchived queue hits 0 (NOT when unread hits 0 with read items remaining).
     - `auto_expand_window_on_page = true` OR `client_width < auto_expand_below_width` triggers window-resize hook on page enter and restores on collapse; `alt+z` (and NOT plain `z`) toggles window resize independently.
     - `ctrl+s` (and NOT `h`) invokes history launcher.
     - `--popup-mode`: action keys (including `?` help toggle) work normally; any unbound character key (including `z` and `h`) dismisses immediately; mouse events do not dismiss.
     - Help overlay (`?`): displays all active keybindings from config and closes cleanly on `?`/`ctrl+g`/`q`/`escape` without closing the viewer.
   - `test_history.py`: newest-first order, tab-delimited format with timestamp visible for `fzf`, Rich preview output at narrow/wide widths, `delete_ids` removes selected rows (archived or not) and updates badge, `delete_archived` only removes archived rows.
2. **Nested-tmux integration tests (`~/scripts/tests/test_tmux_notify_v2.sh`):**
   - Real isolated tmux 3.8 server + PTY client + throwaway `HOME`/`TMUX_NOTIFY_DB`/`XDG_RUNTIME_DIR`:
     - Sending a notification creates a single unfocused floating pane (`pane_floating_flag == 1`, `pane_active == 0`), sets `@notify_unread 1`, and leaves the user's active pane focused (even when zoomed!).
     - Sending a second notification does NOT spawn a second floating pane (pane count stays unchanged; `@notify_unread` updates to `2`).
     - Switching windows triggers follow hook so the floating pane appears on the new window without unzooming a zoomed window.
     - `Prefix + n` focuses the unfocused floating pane; pressing `Prefix + n` again hides it (`@notify_open 0`) while keeping `@notify_unread` in status bar.
     - Archiving all closes the floating pane and sets `@notify_unread 0`.
     - `Enter` on a notification with `--select-pane` switches focus to the originating pane.
     - `tmux-notify --history` opens a separate floating pane.
3. **Legacy non-regression test (`~/scripts/tests/test_tmux_simple_notification.sh`):**
   - Existing suite passes 100% against `~/scripts/tmux-simple-notification`.

## Boundaries

- **Always:** Run `pytest`, `test_tmux_notify_v2.sh`, `test_tmux_simple_notification.sh`, and `test_tmux_floating_keybindings.sh` before committing; sanitize untrusted ANSI/OSC/DSR control sequences before storing/rendering; use SQLite WAL + parameterized queries; keep `tmux_status_daemon.sh` free of subprocesses/file I/O for the unread badge.
- **Ask first:** Adding third-party Python dependencies beyond `textual` (+ its dependencies) and `pytest`; changing the SQLite schema after V1 ships; modifying callers other than `~/.tmux.conf`'s `@tnotify-custom-cmd`.
- **Never:** Commit `~/.local/share/tmux-notify/venv/`, `~/.local/share/tmux-notify/notifications.db`, or personal notification logs to git; break CLI compatibility for `jetski-notify`, `monitor-tmux-pane.sh`, `gemini-notify.sh`, `agent_notify.sh`, or `whatsapp-notification.sh`; add blocking calls to `tmux_status_daemon.sh` or unguarded subprocess forks to window-switch hooks.

## Success Criteria

- `~/scripts/tmux-simple-notification` exists, is executable, and passes `bash ~/scripts/tests/test_tmux_simple_notification.sh`.
- Running `~/bin/tmux-notify "Build" "All tests passed"` on tmux 3.8 returns non-blocking in <200ms, stores the notification in SQLite, sets `@notify_unread 1`, and opens a single unfocused floating pane above even a zoomed pane (respecting `steal_focus` in TOML).
- New arrivals update the open viewer automatically unless in pager mode (switching to latest on collapse).
- Overflow prompt (`... press [C-v / p] to page ...`) appears and disappears dynamically as the floating pane is resized.
- `C-v` / `p` toggles Emacs-style in-pane paging, `M-z` (only) toggles compact/expanded floating-pane window size, and `auto_expand_window_on_page` / `auto_expand_below_width = 120` control automatic window expansion when paging.
- Rotation (`C-n`/`Tab`, `C-p`/`S-Tab`) marks items read and orders active queue `unread (newest→oldest)` then `read (newest→oldest)`.
- Single (`e`), all-read (`C-e`), this-and-older (`C-S-e` / `E`), and all (`M-S-e`) archive actions work; auto-archive archives ≥24h items (configurable); viewer auto-closes only when unarchived queue is empty or explicitly hidden (`C-g`/`q`/`Esc`).
- Prominent main actions are always displayed on the viewer footer, and `?` toggles a scrollable help overlay listing all active shortcuts and descriptions (closing back to the notification on `?`/`C-g`/`q`/`Esc`, including in `--popup-mode`).
- `Enter` jumps to the originating `--select-pane` target when present.
- `C-s` (only) opens a separate `fzf` all-history floating pane (newest first, timestamp-searchable, right preview, `Ctrl-Delete` deletes selected notification(s) whether archived or not, `Shift-Delete` deletes all archived items from disk); retention hard-deletes >90d and >2000 entries (configurable, archived or not).
- On tmux < 3.8, the same Textual viewer launches in `display-popup --popup-mode` where action keys work and any other key dismisses.
- Status bar shows the unread badge when `@notify_unread > 0` with zero added subprocesses in `tmux_status_daemon.sh`, and window-switch hooks fork zero subprocesses when `@notify_open == 0`.
- All Python `pytest` suites and nested-tmux integration tests pass with 0 failures.

## Out of Scope (Deferred)

- Replacing the `fzf` history browser with a Textual history app (deferred to V2 if we iterate later).
- Notification deduplication, snoozing, or priority/tag channels — deferred to V2.
- Desktop notification (`notify-send` / `osc99_notify.sh`) unification — out of scope.

## Open Questions

None — all keybindings, deletion semantics, width-threshold auto-expand behavior, and architecture details are confirmed.
