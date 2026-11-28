# Tmux Notification System Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Preserve the legacy Bash popup script at `~/scripts/tmux-simple-notification` and replace `~/bin/tmux-notify` with a unified TOML-configured SQLite + Textual live notification viewer + `fzf` all-history browser supporting tmux 3.8+ unfocused floating panes, `<3.8` `display-popup` mode, cross-window follow, and a zero-cost status-bar unread badge.

**Architecture:** A modular Python 3.11+ package under `~/lib/tmux_notify/` runs inside a dedicated virtualenv (`~/.local/share/tmux-notify/venv/`), sharing a WAL-mode SQLite database (`~/.local/share/tmux-notify/notifications.db`) across short-lived CLI ingests, the live Textual viewer (woken instantly via `SIGUSR1`, zero background daemon), and the `fzf` history browser. On tmux 3.8+, notifications open in a single unfocused floating pane (`new-pane -d -A`) above zoomed panes and follow window switches via zero-fork-when-closed hooks; on tmux `<3.8`, the exact same Textual viewer launches in `display-popup --popup-mode` where action keys work and any unbound key dismisses immediately.

**Tech Stack:** Python 3.14 (stdlib `sqlite3`, `tomllib`, `asyncio`, `signal`), `textual` + `rich`, `pytest` (in dedicated venv), `fzf 0.74.3`, tmux 3.8+ / `<3.8`, Bash.

**Spec:** [spec/SPEC-tmux-notification-system.md](../../../spec/SPEC-tmux-notification-system.md) (depends on [spec/SPEC-tmux-floating-keybindings.md](../../../spec/SPEC-tmux-floating-keybindings.md))

## Global Constraints

- Legacy Bash script preserved intact at `~/scripts/tmux-simple-notification` with its test suite green at `~/scripts/tests/test_tmux_simple_notification.sh`.
- Dedicated virtualenv at `~/.local/share/tmux-notify/venv/` (`textual`, `pytest`), SQLite DB at `~/.local/share/tmux-notify/notifications.db` (WAL mode, parameterized queries, overridable via `TMUX_NOTIFY_DB`), config at `~/.config/tmux-notify/config.toml` (overridable via `TMUX_NOTIFY_CONFIG`).
- Never commit `~/.local/share/tmux-notify/venv/`, `~/.local/share/tmux-notify/notifications.db`, or `__pycache__/`.
- Exact default Emacs viewer keys (all overridable in `config.toml`): `C-n`/`Tab` next, `C-p`/`S-Tab` prev, `C-v`/`p` page, `M-z` ONLY window grow/shrink, `e` archive current, `C-e` archive all read, `C-S-e`/`E` archive this & older, `M-S-e` archive all, `C-s` ONLY history browser, `Enter` jump to originating pane, `?` help overlay, `C-g`/`q`/`Esc` collapse/hide.
- Exact `fzf` history delete keys: `ctrl-delete` deletes selected notification(s) whether archived or not; `shift-delete` deletes all archived notifications.
- Defaults: `steal_focus = false`, `follow_window = true`, `auto_expand_window_on_page = false`, `auto_expand_below_width = 120`, `auto_archive_hours = 24`, `max_age_days = 90`, `max_entries = 2000`.
- Full backwards CLI compatibility for `jetski-notify`, `monitor-tmux-pane.sh`, `gemini-notify.sh`, `agent_notify.sh`, `whatsapp-notification.sh`, and `rickstaa/tmux-notify` (`--select-pane`, `--session`, `--`, `[title] <message...>`).
- Zero added subprocesses or file I/O in `~/scripts/tmux_status_daemon.sh`, and zero subprocess forks on window/session switch when `@notify_open == 0`.
- If the venv is missing on a fresh machine, `~/bin/tmux-notify` falls back to `~/scripts/tmux-simple-notification` with a stderr setup hint.

## Review Focus

1. **Untrusted/hostile notification payloads (OSC sequences, DSR `\x1b[6n`, BEL/BS/NUL, CRLF/tabs, leading-dash titles like `"--history"`, empty body, 50KB message):** Sanitizer strips dangerous control sequences while keeping valid SGR colors; `--` prevents flag collision; 50KB body stores, renders, and computes overflow cleanly without crashing or stalling — pinned in Task 2, Task 5, and Task 7.
2. **Malformed/partial `config.toml` & concurrent SQLite write storms:** Broken TOML syntax or negative/out-of-range retention values warn to stderr and fall back to defaults without dropping notifications; 20 concurrent inserts under SQLite WAL complete cleanly with zero `database is locked` errors and enforce `max_entries` — pinned in Task 2 and Task 3.
3. **External deletion while the viewer is open:** Deleting the currently viewed notification from the `fzf` history pane (`Ctrl-Delete`) and signaling `SIGUSR1` must transition the open viewer cleanly to the next active item (or auto-close if active queue is now empty) without `IndexError`/`KeyError` — pinned in Task 5 and Task 6.
4. **Dead originating pane (`--select-pane %999`) & no attached tmux client:** Pressing `Enter` when `source_pane` no longer exists shows non-destructive status feedback without closing or crashing; invoking `tmux-notify` with no tmux server/client persists to SQLite and exits `0` without hanging — pinned in Task 4, Task 5, and Task 7.
5. **Zoomed destination window on follow & zero-fork invariant when closed:** Following an open notification pane onto a zoomed window floats above the zoomed pane (`new-pane -d -A`) without unzooming it; switching windows while `@notify_open == 0` never executes `tmux-notify --follow` — pinned in Task 7.

---

## File Structure

- Move: `/home/marcel/bin/tmux-notify` → `/home/marcel/scripts/tmux-simple-notification` — preserved legacy Bash/`bat`/`less` popup script.
- Move/Modify: `/home/marcel/scripts/tests/test_tmux_notify.sh` → `/home/marcel/scripts/tests/test_tmux_simple_notification.sh` — retargeted legacy regression suite.
- Create: `/home/marcel/scripts/setup_tmux_notify_venv.sh` — idempotent venv installer for `~/.local/share/tmux-notify/venv` (`textual`, `pytest`).
- Modify: `/home/marcel/.gitignore` — allowlist `lib/tmux_notify/` (`*.py`, `tests/*.py`) and `scripts/tmux-simple-notification`; ignore `__pycache__/`.
- Create: `/home/marcel/lib/tmux_notify/__init__.py` — package version/exports.
- Create: `/home/marcel/lib/tmux_notify/config.py` — TOML config dataclasses, defaults, validation, XDG path resolution.
- Create: `/home/marcel/lib/tmux_notify/sanitize.py` — ANSI-SGR-preserving control-sequence sanitizer.
- Create: `/home/marcel/lib/tmux_notify/store.py` — SQLite WAL repository, sort queries, single/bulk archive, `delete_ids`, `delete_archived`, auto-archive & hard retention.
- Create: `/home/marcel/lib/tmux_notify/tmux_ctl.py` — tmux version parser, floating-pane/popup launcher, follow helper, pane resizer, `@notify_unread`/`@notify_open` sync, PID-validated `SIGUSR1` signaling.
- Create: `/home/marcel/lib/tmux_notify/viewer.py` — Textual live viewer app (floating-pane & `<3.8` `--popup-mode`, dynamic resize-aware overflow, Emacs pager, `?` help overlay, single/bulk archive, pane jump).
- Create: `/home/marcel/lib/tmux_notify/history.py` — `fzf` all-history list formatter, Rich preview renderer, and `fzf` runner (`ctrl-delete` / `shift-delete`).
- Create: `/home/marcel/lib/tmux_notify/cli.py` — CLI parser and dispatcher for ingest + control flags.
- Create: `/home/marcel/bin/tmux-notify` — thin Bash launcher invoking venv Python (`python -m tmux_notify.cli`) with fallback to `~/scripts/tmux-simple-notification`.
- Modify: `/home/marcel/.tmux.conf` — `Prefix + n` toggle, tmux 3.8+ follow hooks, `status-right-length 130`, `@tnotify-custom-cmd` non-blocking `--select-pane` fix.
- Modify: `/home/marcel/scripts/tmux_status_daemon.sh:201-203` — embed zero-cost `#{?#{>:#{@notify_unread},0},...}` badge in `NEW_STATUS`.
- Create: `/home/marcel/lib/tmux_notify/tests/test_{config,sanitize,store,tmux_ctl,viewer,history}.py` — Python unit & Textual `Pilot` suites.
- Create: `/home/marcel/scripts/tests/test_tmux_notify_v2.sh` — nested-tmux E2E integration suite.

---

### Task 1: Preserve Legacy Script, Update `.gitignore`, & Bootstrap Dedicated Venv

**Files:**
- Move: `/home/marcel/bin/tmux-notify` → `/home/marcel/scripts/tmux-simple-notification`
- Move/Modify: `/home/marcel/scripts/tests/test_tmux_notify.sh` → `/home/marcel/scripts/tests/test_tmux_simple_notification.sh`
- Modify: `/home/marcel/.gitignore:41-55`
- Create: `/home/marcel/scripts/setup_tmux_notify_venv.sh`
- Create: `/home/marcel/lib/tmux_notify/__init__.py`

**Interfaces:**
- Consumes: Task 1 of `tmux-floating-pane-keybindings` (`.gitignore` baseline).
- Produces:
  - Executable legacy script `/home/marcel/scripts/tmux-simple-notification`.
  - Working virtualenv `/home/marcel/.local/share/tmux-notify/venv/bin/{python,pytest}` with `textual`, `rich`, `pytest`, and `pytest-asyncio` (or `anyio` / Textual's async test runner) installed.
  - Importable package root `/home/marcel/lib/tmux_notify/__init__.py` (PYTHONPATH=`~/lib`).

- [ ] **Step 1: Verify legacy script move target doesn't exist yet and check baseline legacy tests**

Run: `test ! -e ~/scripts/tmux-simple-notification && echo "READY"`
Expected: `READY`

- [ ] **Step 2: Move legacy script & test suite, update `.gitignore`, and create `setup_tmux_notify_venv.sh` + package `__init__.py`**

1. `git mv ~/bin/tmux-notify ~/scripts/tmux-simple-notification` and `git mv ~/scripts/tests/test_tmux_notify.sh ~/scripts/tests/test_tmux_simple_notification.sh`.
2. In `/home/marcel/scripts/tests/test_tmux_simple_notification.sh` line 20, change default `TMUX_NOTIFY="${TMUX_NOTIFY:-${HOME}/bin/tmux-notify}"` to `TMUX_NOTIFY="${TMUX_NOTIFY:-${HOME}/scripts/tmux-simple-notification}"`.
3. In `/home/marcel/.gitignore` (around line 41 `!lib/`), add:
   ```gitignore
   !lib/tmux_notify/
   !lib/tmux_notify/*.py
   !lib/tmux_notify/tests/
   !lib/tmux_notify/tests/*.py
   **/__pycache__/
   ```
4. Create `/home/marcel/scripts/setup_tmux_notify_venv.sh` (`chmod +x`, `set -euo pipefail`): creates `${TMUX_NOTIFY_VENV:-${HOME}/.local/share/tmux-notify/venv}` via `python3 -m venv` if absent, upgrades `pip` quietly, installs `textual` and `pytest` + `pytest-asyncio`, and prints the installed versions.
5. Create `/home/marcel/lib/tmux_notify/__init__.py` exporting `__version__ = "1.0.0"`.

- [ ] **Step 3: Bootstrap the venv and verify legacy suite + imports pass**

Run: `bash ~/scripts/setup_tmux_notify_venv.sh && ~/.local/share/tmux-notify/venv/bin/python -c "import textual, rich, pytest; print(textual.__version__)" && bash ~/scripts/tests/test_tmux_simple_notification.sh`
Expected: PASS — Textual version printed; legacy test suite reports `0 failed`.

- [ ] **Step 4: Commit Task 1**

```bash
git add .gitignore bin/tmux-notify scripts/tmux-simple-notification scripts/setup_tmux_notify_venv.sh scripts/tests/test_tmux_notify.sh scripts/tests/test_tmux_simple_notification.sh lib/tmux_notify/__init__.py
git commit -m "chore(tmux-notify): preserve legacy script and bootstrap Textual venv"
```

---

### Task 2: TOML Configuration Loader (`config.py`) & Control-Sequence Sanitizer (`sanitize.py`)

**Files:**
- Create: `/home/marcel/lib/tmux_notify/config.py`
- Create: `/home/marcel/lib/tmux_notify/sanitize.py`
- Test: `/home/marcel/lib/tmux_notify/tests/test_config.py`
- Test: `/home/marcel/lib/tmux_notify/tests/test_sanitize.py`

**Interfaces:**
- Consumes: Python stdlib `tomllib`, `dataclasses`, `pathlib`, `re`, `os`.
- Produces:
  - `BehaviorConfig(steal_focus: bool, follow_window: bool, auto_expand_window_on_page: bool, auto_expand_below_width: int, show_status_badge: bool)`
  - `GeometryConfig(position: str, compact_width: int, compact_height: int, expanded_width: str | int, expanded_height: str | int, history_width: str | int, history_height: str | int)`
  - `RetentionConfig(auto_archive_hours: float, max_age_days: float, max_entries: int)`
  - `KeysConfig(next: tuple[str, ...], prev: tuple[str, ...], page: tuple[str, ...], expand_window: tuple[str, ...], archive: tuple[str, ...], archive_read: tuple[str, ...], archive_older: tuple[str, ...], archive_all: tuple[str, ...], history: tuple[str, ...], help: tuple[str, ...], hide: tuple[str, ...], history_delete_selected: str, history_delete_archived: str)`
  - `NotifyConfig(behavior: BehaviorConfig, geometry: GeometryConfig, retention: RetentionConfig, keys: KeysConfig, db_path: Path, runtime_dir: Path, config_path: Path)`
  - `load_config(path: Path | None = None, env: Mapping[str, str] | None = None) -> NotifyConfig`
  - `resolve_dimension(value: str | int, total: int, minimum: int = 1) -> int`
  - `sanitize_text(raw: str) -> str`
  - `sanitize_title(raw: str) -> str`

- [ ] **Step 1: Write failing tests in `test_config.py` and `test_sanitize.py`**

In `/home/marcel/lib/tmux_notify/tests/test_config.py`:
```python
def test_missing_config_returns_spec_defaults(tmp_path):
    cfg = load_config(path=tmp_path / "missing.toml", env={"HOME": str(tmp_path)})
    assert cfg.behavior.steal_focus is False
    assert cfg.behavior.follow_window is True
    assert cfg.behavior.auto_expand_window_on_page is False
    assert cfg.behavior.auto_expand_below_width == 120
    assert cfg.geometry.position == "top-right"
    assert (cfg.geometry.compact_width, cfg.geometry.compact_height) == (56, 10)
    assert (cfg.retention.auto_archive_hours, cfg.retention.max_age_days, cfg.retention.max_entries) == (24, 90, 2000)
    assert cfg.keys.next == ("ctrl+n", "tab")
    assert cfg.keys.prev == ("ctrl+p", "shift+tab")
    assert cfg.keys.page == ("ctrl+v", "p")
    assert cfg.keys.expand_window == ("alt+z",)
    assert cfg.keys.archive == ("e",)
    assert cfg.keys.archive_read == ("ctrl+e",)
    assert cfg.keys.archive_older == ("E", "ctrl+shift+e", "ctrl+E")
    assert cfg.keys.archive_all == ("alt+E", "alt+shift+e")
    assert cfg.keys.history == ("ctrl+s",)
    assert cfg.keys.help == ("?",)
    assert cfg.keys.hide == ("ctrl+g", "q", "escape")
    assert cfg.keys.history_delete_selected == "ctrl-delete"
    assert cfg.keys.history_delete_archived == "shift-delete"

def test_partial_override_and_single_string_key_normalization(tmp_path):
    p = tmp_path / "config.toml"
    p.write_text('[behavior]\nsteal_focus = true\nauto_expand_below_width = 0\n[keys]\narchive = "x"\n')
    cfg = load_config(path=p, env={"HOME": str(tmp_path)})
    assert cfg.behavior.steal_focus is True
    assert cfg.behavior.auto_expand_below_width == 0
    assert cfg.keys.archive == ("x",)
    assert cfg.keys.history == ("ctrl+s",)

def test_malformed_toml_and_invalid_values_warn_and_fallback(tmp_path, capsys):
    bad = tmp_path / "bad.toml"
    bad.write_text("[behavior\nnot valid toml")
    cfg = load_config(path=bad, env={"HOME": str(tmp_path)})
    assert cfg.behavior.steal_focus is False
    assert "config" in capsys.readouterr().err.lower()

    weird = tmp_path / "weird.toml"
    weird.write_text('[geometry]\nposition = "mars"\ncompact_width = -5\n[retention]\nmax_entries = -10\nmax_age_days = 0\n')
    cfg2 = load_config(path=weird, env={"HOME": str(tmp_path)})
    assert cfg2.geometry.position == "top-right"
    assert cfg2.geometry.compact_width == 56
    assert cfg2.retention.max_entries == 2000
    assert cfg2.retention.max_age_days == 90

def test_resolve_dimension_percent_and_clamping():
    assert resolve_dimension("80%", 200) == 160
    assert resolve_dimension(56, 40) == 40
    assert resolve_dimension("10%", 5, minimum=3) == 3
```

In `/home/marcel/lib/tmux_notify/tests/test_sanitize.py`:
```python
def test_preserves_valid_sgr_and_utf8():
    raw = "\x1b[31;1mError\x1b[0m: café 🚀"
    assert sanitize_text(raw) == raw

def test_strips_osc_dsr_clear_screen_and_control_chars():
    raw = "A\x1b[6nB\x1b[2JC\x1b]0;evil\x07D\x1b]52;c;abc\x1b\\E\x00\x07\x08\r\n\tF"
    assert sanitize_text(raw) == "ABCDE\n    F"

def test_sanitize_title_collapses_newlines():
    assert sanitize_title("Line1\r\nLine2\x1b[6n") == "Line1 Line2"
```

- [ ] **Step 2: Run pytest to verify tests fail**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_config.py ~/lib/tmux_notify/tests/test_sanitize.py -v`
Expected: FAIL with `ModuleNotFoundError`.

- [ ] **Step 3: Implement `config.py` and `sanitize.py`**

- Implement frozen dataclasses and `load_config` / `resolve_dimension` in `/home/marcel/lib/tmux_notify/config.py`:
  - Resolves `config_path` via `path` arg → `TMUX_NOTIFY_CONFIG` → `$XDG_CONFIG_HOME/tmux-notify/config.toml` → `~/.config/tmux-notify/config.toml`.
  - Resolves `db_path` via `TMUX_NOTIFY_DB` → `$XDG_DATA_HOME/tmux-notify/notifications.db` → `~/.local/share/tmux-notify/notifications.db`.
  - Resolves `runtime_dir` via `TMUX_NOTIFY_RUNTIME_DIR` → `$XDG_RUNTIME_DIR/tmux-notify` → `/tmp/runtime-<uid>/tmux-notify`.
  - Validates `position in {"top-right", "top-left", "bottom-right", "bottom-left", "centre"}`, positive ints (`compact_width`, `compact_height`, `max_entries`), `auto_archive_hours >= 0`, `max_age_days > 0`, `auto_expand_below_width >= 0`; emits stderr warning and falls back per-field on invalid values or broken TOML.
- Implement `sanitize_text` and `sanitize_title` in `/home/marcel/lib/tmux_notify/sanitize.py` (regex pass matching OSC `\x1b\][^\x07\x1b]*(?:\x07|\x1b\\|\n|$)`, SGR `\x1b\[[0-9;:]*m` preserved, other CSI `\x1b\[[0-9;:?<=>!"#$%&'()*+,-./]*[@-~]` stripped, VT two-char escapes stripped, C0/DEL except `\n`/`\x1b` stripped, `\r\n`/`\r` → `\n`, `\t` → 4 spaces).

- [ ] **Step 4: Run pytest to verify pass**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_config.py ~/lib/tmux_notify/tests/test_sanitize.py -v`
Expected: PASS — all tests green.

- [ ] **Step 5: Commit Task 2**

```bash
git add lib/tmux_notify/config.py lib/tmux_notify/sanitize.py lib/tmux_notify/tests/test_config.py lib/tmux_notify/tests/test_sanitize.py
git commit -m "feat(tmux-notify): add TOML config loader and control-sequence sanitizer"
```

---

### Task 3: SQLite WAL Notification Store, Sorting, Auto-Archive, & Hard Retention (`store.py`)

**Files:**
- Create: `/home/marcel/lib/tmux_notify/store.py`
- Test: `/home/marcel/lib/tmux_notify/tests/test_store.py`

**Interfaces:**
- Consumes: `RetentionConfig` from `config.py`; `sanitize_text`, `sanitize_title` from `sanitize.py`.
- Produces:
  - `Notification(id: int, created_at: float, title: str, message: str, source_pane: str | None, source_session: str | None, is_read: bool, is_archived: bool, read_at: float | None, archived_at: float | None)`
  - `NotificationStore(db_path: Path, retention: RetentionConfig)`:
    - `insert(title: str, message: str, source_pane: str | None = None, source_session: str | None = None, now: float | None = None) -> Notification`
    - `apply_retention(now: float | None = None) -> tuple[int, int]`
    - `list_active(now: float | None = None) -> list[Notification]`
    - `list_all(now: float | None = None) -> list[Notification]`
    - `get(notif_id: int) -> Notification | None`
    - `unread_count(now: float | None = None) -> int`
    - `mark_read(notif_id: int, now: float | None = None) -> bool`
    - `archive(notif_id: int, now: float | None = None) -> bool`
    - `archive_all_read(now: float | None = None) -> int`
    - `archive_this_and_older(notif_id: int, now: float | None = None) -> int`
    - `archive_all(now: float | None = None) -> int`
    - `delete_ids(ids: Sequence[int]) -> int`
    - `delete_archived() -> int`

- [ ] **Step 1: Write failing tests in `test_store.py`**

In `/home/marcel/lib/tmux_notify/tests/test_store.py`:
```python
def test_active_sort_order_unread_newest_then_read_newest(tmp_path):
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    n1 = store.insert("T1", "m1", now=1000.0)
    n2 = store.insert("T2", "m2", now=1010.0)
    n3 = store.insert("T3", "m3", now=1020.0)
    store.mark_read(n3.id, now=1025.0)
    store.mark_read(n1.id, now=1026.0)
    assert [n.id for n in store.list_active(now=1030.0)] == [n2.id, n3.id, n1.id]
    assert store.unread_count(now=1030.0) == 1

def test_single_and_bulk_archiving(tmp_path):
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    n1 = store.insert("T1", "m1", now=1000.0)
    n2 = store.insert("T2", "m2", now=1000.0)  # identical timestamp tie-break by id
    n3 = store.insert("T3", "m3", now=1010.0)
    n4 = store.insert("T4", "m4", now=1020.0)
    store.mark_read(n4.id, now=1021.0)
    assert store.archive_all_read(now=1022.0) == 1
    assert [n.id for n in store.list_active(now=1022.0)] == [n3.id, n2.id, n1.id]
    # archive_this_and_older on n2 archives n2 and n1 (<= created_at, id <= n2.id), leaves n3
    assert store.archive_this_and_older(n2.id, now=1023.0) == 2
    assert [n.id for n in store.list_active(now=1023.0)] == [n3.id]
    assert store.archive_all(now=1024.0) == 1
    assert store.list_active(now=1024.0) == []

def test_auto_archive_24h_and_hard_retention_90d_and_max_entries(tmp_path):
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(auto_archive_hours=24, max_age_days=90, max_entries=5))
    base = 10_000_000.0
    expired = store.insert("old91d", "x", now=base - 91 * 86400)
    aged_25h = store.insert("old25h", "x", now=base - 25 * 3600)
    fresh = [store.insert(f"f{i}", "x", now=base - 10 + i) for i in range(6)]
    archived_cnt, pruned_cnt = store.apply_retention(now=base)
    all_ids = [n.id for n in store.list_all(now=base)]
    assert expired.id not in all_ids
    assert aged_25h.id not in all_ids  # also evicted by max_entries=5 cap
    assert len(all_ids) == 5
    assert all_ids == [n.id for n in reversed(fresh[1:])]

    # Verify auto-archive alone without hitting max_entries:
    store2 = NotificationStore(tmp_path / "n2.db", RetentionConfig(auto_archive_hours=24, max_age_days=90, max_entries=100))
    old = store2.insert("25h", "x", now=base - 25 * 3600)
    cur = store2.insert("1h", "x", now=base - 3600)
    store2.apply_retention(now=base)
    assert [n.id for n in store2.list_active(now=base)] == [cur.id]
    assert store2.get(old.id).is_archived is True

def test_delete_ids_any_state_and_delete_archived_only(tmp_path):
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    u = store.insert("unread", "m", now=1000.0)
    a1 = store.insert("arch1", "m", now=1001.0)
    a2 = store.insert("arch2", "m", now=1002.0)
    store.archive(a1.id, now=1003.0)
    store.archive(a2.id, now=1003.0)
    assert store.delete_ids([u.id, a1.id]) == 2  # deletes both unarchived and archived
    assert [n.id for n in store.list_all(now=1004.0)] == [a2.id]
    u2 = store.insert("keep_unread", "m", now=1005.0)
    assert store.delete_archived() == 1
    assert [n.id for n in store.list_all(now=1006.0)] == [u2.id]

def test_concurrent_wal_write_storm_respects_max_entries(tmp_path):
    # Spawn 20 ThreadPoolExecutor workers each calling insert() simultaneously on max_entries=15.
    # Assert zero sqlite3.OperationalError and len(list_all()) == 15.
```

- [ ] **Step 2: Run pytest to verify tests fail**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_store.py -v`
Expected: FAIL with `ModuleNotFoundError`.

- [ ] **Step 3: Implement `store.py`**

Implement `Notification` and `NotificationStore` in `/home/marcel/lib/tmux_notify/store.py`:
- Create parent directory with `0700` on init; open connections with `PRAGMA journal_mode=WAL; PRAGMA busy_timeout=5000;` and `timeout=5.0`.
- Create schema + indexes `idx_notifications_active` and `idx_notifications_created`.
- `insert()` sanitizes title (`sanitize_title`, defaulting empty title to `"NOTIFICATION"`) and message (`sanitize_text`), inserts inside a `BEGIN IMMEDIATE` transaction, runs `apply_retention(now)`, and returns the stored `Notification`.
- `archive_this_and_older(notif_id)` looks up `(created_at, id)` of `notif_id` and updates `WHERE is_archived = 0 AND (created_at < ? OR (created_at = ? AND id <= ?))`.
- `apply_retention(now)` runs auto-archive (`auto_archive_hours > 0`), age delete (`created_at < now - max_age_days * 86400`), and count cap delete (`id NOT IN (SELECT id FROM notifications ORDER BY created_at DESC, id DESC LIMIT ?)`).

- [ ] **Step 4: Run pytest to verify pass**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_store.py -v`
Expected: PASS — all store tests green.

- [ ] **Step 5: Commit Task 3**

```bash
git add lib/tmux_notify/store.py lib/tmux_notify/tests/test_store.py
git commit -m "feat(tmux-notify): add SQLite WAL store with sorting, bulk archive, and retention"
```

---

### Task 4: Tmux Controller, Version Detection, Viewer Signaling, & Follow Orchestration (`tmux_ctl.py`)

**Files:**
- Create: `/home/marcel/lib/tmux_notify/tmux_ctl.py`
- Test: `/home/marcel/lib/tmux_notify/tests/test_tmux_ctl.py`

**Interfaces:**
- Consumes: `NotifyConfig`, `resolve_dimension` from `config.py`.
- Produces:
  - `is_floating_supported(version_str: str) -> bool` (exact parity with `.tmux.conf` 3.8+ regex)
  - `ViewerUIState(selected_id: int | None = None, paging: bool = False, window_expanded: bool = False, saved_geometry: tuple[int, int, int, int] | None = None)`
  - `TmuxController(cfg: NotifyConfig, tmux_bin: str = "tmux", runner: Callable | None = None)`:
    - `is_server_running() -> bool`
    - `server_version() -> str`
    - `supports_floating() -> bool`
    - `sync_unread_badge(count: int) -> None`
    - `set_viewer_open(is_open: bool, pane_id: str | None = None) -> None`
    - `register_viewer_pid(pid: int | None = None) -> Path` / `unregister_viewer_pid(pid: int | None = None) -> None`
    - `signal_live_viewers() -> int`
    - `save_ui_state(state: ViewerUIState) -> None` / `load_ui_state() -> ViewerUIState | None` / `clear_ui_state() -> None`
    - `get_client_size(session: str | None = None) -> tuple[int, int]`
    - `find_viewer_pane(window_only: bool = False) -> tuple[str, str, bool] | None` (`(pane_id, window_id, is_active)`)
    - `open_or_signal_viewer(self_bin: str, force_focus: bool = False, session: str | None = None) -> None`
    - `toggle_viewer(self_bin: str, has_active: bool) -> None`
    - `follow_active_window(self_bin: str) -> bool`
    - `resize_viewer_pane(pane_id: str, expanded: bool, saved_geometry: tuple[int, int, int, int] | None = None) -> tuple[int, int, int, int] | None`
    - `jump_to_pane(pane_id: str) -> bool`
    - `open_history_pane(self_bin: str) -> None`

- [ ] **Step 1: Write failing tests in `test_tmux_ctl.py`**

In `/home/marcel/lib/tmux_notify/tests/test_tmux_ctl.py`:
```python
def test_is_floating_supported_matches_tmux_guard_truth_table():
    for v in ("3.8", "3.8a", "3.9", "3.10", "4.0", "10.0", "next-3.8", "next-3.9", "master"):
        assert is_floating_supported(v) is True
    for v in ("2.9a", "3.0", "3.2a", "3.6a", "3.7", "next-3.7", ""):
        assert is_floating_supported(v) is False

def test_open_or_signal_viewer_38_spawns_unfocused_above_zoom_and_reuses_existing(tmp_path):
    # Fake runner recording tmux calls, returning version "3.8", client 160x45, no existing viewer pane:
    # open_or_signal_viewer() calls new-pane with -d, -A, -P, -F #{pane_id}, tags @notify_viewer 1,
    # calls move-pane -P top-right, sets @notify_open 1 and @notify_viewer_pane %9.
    # Second call when find_viewer_pane returns ("%9", "@1", False) on active window:
    # does NOT call new-pane; signals registered viewer PIDs instead.

def test_open_or_signal_viewer_pre38_uses_display_popup_popup_mode(tmp_path):
    # Fake runner returning version "3.6a": invokes display-popup with --viewer --popup-mode.

def test_no_tmux_server_or_dead_pane_handled_gracefully(tmp_path):
    # Fake runner returning rc=1 ("no server running"):
    # open_or_signal_viewer() returns cleanly without raising; jump_to_pane("%999") returns False.

def test_signal_live_viewers_ignores_stale_and_non_viewer_pids(tmp_path):
    # Write dead PID 999999 and non-viewer PID 1 into runtime_dir/viewers/:
    # signal_live_viewers() returns 0, removes stale file, never signals PID 1.

def test_toggle_and_follow_decisions(tmp_path):
    # toggle_viewer:
    #   - viewer live on active window & focused -> kills pane, sets @notify_open 0
    #   - viewer live on active window & unfocused -> select-pane -t <pane_id>
    #   - viewer not open & has_active=False -> calls open_history_pane()
    # follow_active_window:
    #   - when @notify_open != "1" -> returns False with zero new-pane calls
    #   - when viewer is on "@1" and active window is "@2" -> spawns new-pane -d -A on "@2" and kills old pane
```

- [ ] **Step 2: Run pytest to verify tests fail**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_tmux_ctl.py -v`
Expected: FAIL with `ModuleNotFoundError`.

- [ ] **Step 3: Implement `tmux_ctl.py`**

Implement `is_floating_supported`, `ViewerUIState`, and `TmuxController` in `/home/marcel/lib/tmux_notify/tmux_ctl.py`:
- All tmux subprocess invocations use a short timeout (`3.0s`) and never raise when tmux is absent/unattached.
- `register_viewer_pid` writes `<runtime_dir>/viewers/<pid>` (dir mode `0700`); `signal_live_viewers` validates `/proc/<pid>/cmdline` contains `tmux_notify` before `os.kill(pid, signal.SIGUSR1)` and unlinks dead/mismatched PID files.
- `open_or_signal_viewer` on 3.8+ computes compact size clamped to client dimensions, runs `new-pane -A [-d] -x <w> -y <h> -P -F '#{pane_id}' <cmd>`, moves via `move-pane -t <pane_id> -P <cfg.geometry.position>`, sets `set-option -p -t <pane_id> @notify_viewer 1`, `set-option -g @notify_open 1`, `set-option -g @notify_viewer_pane <pane_id>`.
- `resize_viewer_pane`: when expanding, reads current `(pane_left, pane_top, pane_width, pane_height)` via `display-message -t <pane_id> -p`, resizes to `expanded_width`/`expanded_height` (`resize-pane -t <pane_id> -x ... -y ...`), centers with `move-pane -t <pane_id> -P centre`, and returns the saved geometry; when collapsing, restores saved `(x, y, w, h)` (or compact size + `move-pane -P <position>`).

- [ ] **Step 4: Run pytest to verify pass**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_tmux_ctl.py -v`
Expected: PASS — all `tmux_ctl` tests green.

- [ ] **Step 5: Commit Task 4**

```bash
git add lib/tmux_notify/tmux_ctl.py lib/tmux_notify/tests/test_tmux_ctl.py
git commit -m "feat(tmux-notify): add tmux 3.8+ floating pane, popup fallback, follow, and signaling controller"
```

---

### Task 5: Textual Live Notification Viewer (`viewer.py`)

**Files:**
- Create: `/home/marcel/lib/tmux_notify/viewer.py`
- Test: `/home/marcel/lib/tmux_notify/tests/test_viewer.py`

**Interfaces:**
- Consumes: `NotifyConfig` (`config.py`), `Notification`, `NotificationStore` (`store.py`), `TmuxController`, `ViewerUIState` (`tmux_ctl.py`).
- Produces:
  - `compute_next_after_rotate(queue: list[Notification], current_id: int, was_unread: bool, direction: int) -> int | None`
  - `compute_next_after_archive(queue: list[Notification], current_id: int) -> int | None`
  - `NotificationViewerApp(store: NotificationStore, config: NotifyConfig, tmux_ctl: TmuxController, self_bin: str, popup_mode: bool = False, pane_id: str | None = None, client_width: int | None = None)`

- [ ] **Step 1: Write failing Textual Pilot tests in `test_viewer.py`**

In `/home/marcel/lib/tmux_notify/tests/test_viewer.py` (using `pytest` + `async with app.run_test(size=(56, 10)) as pilot:` and a stub `TmuxController` recording `sync_unread_badge`, `resize_viewer_pane`, `jump_to_pane`, `open_history_pane`, `set_viewer_open`):

```python
async def test_live_arrival_auto_switches_unless_paging_then_switches_on_collapse(tmp_path):
    # Insert N1 (long 25-line body), launch viewer at (56, 10): shows N1 and overflow prompt "... press [C-v / p] to page ...".
    # Insert N2, call app.reload_from_store(): viewer automatically switches to N2.
    # Press "p" (enter pager on N2), insert N3, call app.reload_from_store():
    #   viewer stays pinned on N2, header unread badge updates.
    # Press "ctrl+g" (exit pager): viewer immediately switches to N3!

async def test_dynamic_overflow_prompt_updates_on_resize(tmp_path):
    # Insert 12-line notification. At size=(56, 10) overflow prompt is visible.
    # Call await pilot.resize_terminal(80, 25): overflow prompt disappears.
    # Call await pilot.resize_terminal(56, 8): overflow prompt reappears.
    # Also verify a 50KB body renders and toggles overflow without error.

async def test_emacs_rotation_and_read_ordering(tmp_path):
    # Insert U1 (t=100), U2 (t=200), U3 (t=300): initially shows U3, unread=3.
    # Press "ctrl+n": U3 marked read, badge=2, viewer displays U2.
    # Press "tab": U2 marked read, badge=1, viewer displays U1.
    # Press "ctrl+n": U1 marked read, badge=0, viewer stays OPEN (unarchived queue != empty) and advances without repeating U1.
    # Press "ctrl+p" / "shift+tab": navigates backward cleanly.

async def test_grouped_e_archiving_and_auto_close_rules(tmp_path):
    # Insert N1..N5 (t=1..5). Mark N5 read via ctrl+n (now viewing N4).
    # Press "e" (archive current N4): N4 archived, viewer advances to N3 (the one sent before it).
    # Press "ctrl+e" (archive all read): N5 archived, viewer stays open on N3 (unread items remain).
    # Press "E" (archive this & older: N3, N2, N1): active queue now empty -> app exits cleanly and sets @notify_open 0!
    # Separate run: insert 2 unread items, press "alt+E" (M-S-e archive all) -> both archived, app exits cleanly.

async def test_auto_expand_window_on_page_and_below_width_and_alt_z_only(tmp_path):
    # 1. client_width=100 < auto_expand_below_width=120 (with auto_expand_window_on_page=False):
    #    press "ctrl+v" -> stub.resize_viewer_pane(expanded=True) called; press "escape" -> expanded=False called.
    # 2. client_width=200 >= 120: press "ctrl+v" -> resize NOT called.
    # 3. Press plain "z": resize NOT called! Press "alt+z": resize(expanded=True) called; "alt+z" again: expanded=False.

async def test_history_ctrl_s_only_help_overlay_and_pane_jump_dead_pane(tmp_path):
    # Press plain "h": open_history_pane NOT called! Press "ctrl+s": open_history_pane called once.
    # Press "?": help overlay visible listing active keys ("ctrl+n", "ctrl+v", "alt+z", "ctrl+e", "ctrl+s", etc.).
    # Press "q" while help open: closes help overlay, viewer stays open.
    # Press "enter" when source_pane="%999" (stub jump_to_pane returns False): shows inline error notice, viewer stays open.
    # Press "enter" when source_pane="%4" (stub returns True): marks read and jumps.

async def test_external_delete_of_current_notification_handled_safely(tmp_path):
    # Insert N1, N2. Viewer shows N2. Externally call store.delete_ids([N2.id]), then app.reload_from_store():
    # viewer switches cleanly to N1 without raising. Externally delete N1, reload: viewer exits cleanly.

async def test_popup_mode_action_keys_work_and_unbound_key_dismisses(tmp_path):
    # Launch with popup_mode=True:
    # - Press "?" -> opens help (does NOT dismiss); press "escape" -> closes help (does NOT dismiss).
    # - Press "ctrl+n" -> rotates (does NOT dismiss).
    # - Press "z" or "h" or "x" (unbound keys) -> immediately dismisses (app exits without archiving!).
```

- [ ] **Step 2: Run pytest to verify tests fail**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_viewer.py -v`
Expected: FAIL with `ModuleNotFoundError`.

- [ ] **Step 3: Implement `viewer.py`**

Implement `compute_next_after_rotate`, `compute_next_after_archive`, and `NotificationViewerApp` in `/home/marcel/lib/tmux_notify/viewer.py`:
- Layout: 1-row Header (`Static`), flexible scrollable Body (`VerticalScroll` + `Static` rendering Rich `Text.from_ansi` when `\x1b[` is present else Rich `Markdown`), conditional 1-row Overflow cue (`... press [C-v / p] to page ...`, computed dynamically via `console.render_lines(renderable, options.update_width(body_width))` on mount, notification switch, and `on_resize`), 1-row prominent Action footer (`[e]arch [C-e]read [E]older [M-S-e]all [C-n/p]nav [C-v/p]page [M-z]size [C-s]hist [?]help`), plus a toggleable `HelpOverlay` widget showing all active shortcuts from `config.keys`.
- Lifecycle: registers PID + `loop.add_signal_handler(signal.SIGUSR1, ...)` on mount; loads optional `ViewerUIState` on startup and saves `ViewerUIState` on every selection/pager/window-size transition (so `--follow` always reads current state with zero IPC); on exit, unregisters PID and clears `@notify_open 0` ONLY if `@notify_viewer_pane == self.pane_id` (preventing a `--follow` handoff from clearing the newly opened pane's `@notify_open 1` state).
- Handle key dispatch centrally in `on_key(event: events.Key)` so config-overridden keys, multi-representation chords (`E`/`ctrl+shift+e`/`ctrl+E`, `alt+E`/`alt+shift+e`, `alt+less_than_sign`/`alt+<`, `alt+greater_than_sign`/`alt+>`), pager mode (`C-n`/`C-p`/`Down`/`Up`/`C-v`/`Space`/`PgDn`/`M-v`/`Backspace`/`PgUp`/`M-<`/`Home`/`M->`/`End`), help overlay, and `--popup-mode` any-other-key dismiss all follow one unambiguous priority order (`help_open` → `paging` → card actions → `popup_mode` dismiss).

- [ ] **Step 4: Run pytest to verify pass**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_viewer.py -v`
Expected: PASS — all Pilot viewer tests green.

- [ ] **Step 5: Commit Task 5**

```bash
git add lib/tmux_notify/viewer.py lib/tmux_notify/tests/test_viewer.py
git commit -m "feat(tmux-notify): add Textual live notification viewer with Emacs keys and popup mode"
```

---

### Task 6: `fzf` All-History Browser & Rich Preview Renderer (`history.py`)

**Files:**
- Create: `/home/marcel/lib/tmux_notify/history.py`
- Test: `/home/marcel/lib/tmux_notify/tests/test_history.py`

**Interfaces:**
- Consumes: `NotifyConfig` (`config.py`), `Notification`, `NotificationStore` (`store.py`), `TmuxController` (`tmux_ctl.py`).
- Produces:
  - `format_history_line(n: Notification) -> str`
  - `render_preview(n: Notification, width: int = 80) -> str`
  - `build_fzf_command(cfg: NotifyConfig, self_bin: str) -> list[str]`
  - `run_history_browser(store: NotificationStore, cfg: NotifyConfig, tmux_ctl: TmuxController, self_bin: str) -> int`

- [ ] **Step 1: Write failing tests in `test_history.py`**

In `/home/marcel/lib/tmux_notify/tests/test_history.py`:
```python
def test_format_history_line_has_id_timestamp_status_and_single_line_body():
    n = Notification(7, 1700000000.0, "Build", "Line 1\nLine 2\tmore", "%3", "main", False, False, None, None)
    line = format_history_line(n)
    parts = line.split("\t")
    assert parts[0] == "7"
    assert re.match(r"^\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}$", parts[1])
    assert "\n" not in line
    assert "Build" in parts[3] and "Line 1 Line 2" in parts[3]

def test_render_preview_respects_width_and_includes_metadata():
    n = Notification(7, 1700000000.0, "Deploy", "word " * 40, "%3", "main", True, True, 1700000010.0, 1700000020.0)
    out = render_preview(n, width=40)
    assert "Deploy" in out and "ARCHIVED" in out and "%3" in out
    # Strip ANSI and verify body lines wrap within width <= 40.

def test_build_fzf_command_wires_emacs_nav_multi_and_delete_keys(tmp_path):
    cfg = load_config(path=tmp_path / "none.toml", env={"HOME": str(tmp_path)})
    cmd = build_fzf_command(cfg, "/home/marcel/bin/tmux-notify")
    joined = " ".join(cmd)
    assert "--multi" in cmd and "--no-sort" in cmd and "--with-nth=2.." in cmd
    assert "ctrl-delete:execute-silent(" in joined and "--delete-ids {+1}" in joined
    assert "shift-delete:execute-silent(" in joined and "--delete-archived" in joined
    assert "ctrl-n:down" in joined and "ctrl-p:up" in joined and "ctrl-g:abort" in joined
    assert "--preview=" in joined and "--preview {1}" in joined
```

- [ ] **Step 2: Run pytest to verify tests fail**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_history.py -v`
Expected: FAIL with `ModuleNotFoundError`.

- [ ] **Step 3: Implement `history.py`**

Implement `format_history_line`, `render_preview`, `build_fzf_command`, and `run_history_browser` in `/home/marcel/lib/tmux_notify/history.py`:
- Status badges with ANSI colors: `● UNREAD` (yellow/bold), `○ READ  ` (cyan), `▪ ARCH  ` (dim).
- `render_preview` uses `rich.console.Console(force_terminal=True, width=max(20, width), record=False)` writing to `io.StringIO` so ANSI color & Markdown wrapping fit `$FZF_PREVIEW_COLUMNS` accurately.
- `build_fzf_command` locates `fzf` (`~/bin/fzf` or PATH), binds `ctrl-n:down`, `ctrl-p:up`, `ctrl-g:abort`, `<history_delete_selected>:execute-silent(<self_bin> --delete-ids {+1})+reload(<self_bin> --list-history)`, `<history_delete_archived>:execute-silent(<self_bin> --delete-archived)+reload(<self_bin> --list-history)`, and displays a clear header listing `C-n/p:nav  Tab:select  C-Del:delete selected  S-Del:delete archived  Enter:pane  C-g/Esc:close`.
- `run_history_browser` feeds `store.list_all()` lines to `fzf`; if user hits `Enter` on an entry with `source_pane`, calls `tmux_ctl.jump_to_pane(source_pane)`.

- [ ] **Step 4: Run pytest to verify pass**

Run: `PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests/test_history.py -v`
Expected: PASS — all history tests green.

- [ ] **Step 5: Commit Task 6**

```bash
git add lib/tmux_notify/history.py lib/tmux_notify/tests/test_history.py
git commit -m "feat(tmux-notify): add fzf all-history browser and Rich preview renderer"
```

---

### Task 7: CLI Entrypoint (`cli.py`, `~/bin/tmux-notify`), `.tmux.conf` & Status Daemon Wiring, & Nested-Tmux E2E Suite

**Files:**
- Create: `/home/marcel/lib/tmux_notify/cli.py`
- Create: `/home/marcel/bin/tmux-notify`
- Modify: `/home/marcel/.tmux.conf:20-25,115-120,210-240`
- Modify: `/home/marcel/scripts/tmux_status_daemon.sh:200-206`
- Create: `/home/marcel/scripts/tests/test_tmux_notify_v2.sh`

**Interfaces:**
- Consumes: `load_config` (`config.py`), `NotificationStore` (`store.py`), `TmuxController` (`tmux_ctl.py`), `NotificationViewerApp` (`viewer.py`), `format_history_line`, `render_preview`, `run_history_browser` (`history.py`), and Task 1–2 of `tmux-floating-pane-keybindings` (tmux 3.8+ `%if` guard and freed `Prefix + n` slot).
- Produces:
  - Executable `/home/marcel/bin/tmux-notify` supporting full legacy ingest CLI (`[--select-pane PANE] [--session SESSION] [--] [title] <message...>`) plus control flags (`--toggle`, `--history`, `--viewer [--popup-mode]`, `--follow`, `--list-history`, `--preview ID [COLS]`, `--delete-ids ID...`, `--delete-archived`, `--sync-badge`, `--setup`).
  - Zero-cost `@notify_unread` status badge in `~/scripts/tmux_status_daemon.sh`.
  - Nested-tmux E2E test suite `/home/marcel/scripts/tests/test_tmux_notify_v2.sh`.

- [ ] **Step 1: Write failing E2E nested-tmux integration test suite `test_tmux_notify_v2.sh`**

Create `/home/marcel/scripts/tests/test_tmux_notify_v2.sh` (`chmod +x`, isolated `mktemp` `HOME`, private socket `-S`, isolated `TMUX_NOTIFY_DB`, `TMUX_NOTIFY_CONFIG`, `TMUX_NOTIFY_RUNTIME_DIR`, real PTY client `120x40`, `trap cleanup_suite EXIT`):

```bash
test_unfocused_floating_pane_above_zoom_and_single_pane_reuse() {
  # Split window into 2 tiled panes and zoom pane 1 (window_zoomed_flag == 1).
  # Run `~/bin/tmux-notify --select-pane "%0" -- "--history" "Body text"`:
  #   - exits 0 in <1s (non-blocking)
  #   - floating pane created with @notify_viewer == 1, pane_floating_flag == 1, pane_active == 0
  #   - tiled pane remains active AND window_zoomed_flag remains 1
  #   - @notify_unread == 1, @notify_open == 1
  # Run second `~/bin/tmux-notify "Second" "Arrived"`:
  #   - still only ONE @notify_viewer pane in window; @notify_unread == 2
}

test_window_follow_preserves_zoom_and_zero_fork_when_closed() {
  # Create window 2, split & zoom window 2. Switch to window 2 while @notify_open == 1:
  #   - after-select-window hook moves/reopens @notify_viewer pane on window 2 unfocused above zoom
  #   - window 2 remains zoomed (window_zoomed_flag == 1) and old window 1 has 0 @notify_viewer panes.
  # Hide viewer via Prefix + n (focus) then Prefix + n (hide): @notify_open == 0, 0 @notify_viewer panes.
  # Verify hook format in `tmux show-hooks -g after-select-window` wraps run-shell inside `if-shell -F "#{@notify_open}"`
  # and switching back to window 1 leaves 0 @notify_viewer panes and does NOT spawn a viewer.
}

test_prefix_n_toggle_and_enter_select_pane_and_history_pane() {
  # With unread notifications hidden, press Prefix + n: opens viewer focused (pane_active == 1).
  # Press Enter on notification with --select-pane: focus jumps to originating pane.
  # Run `~/bin/tmux-notify --history`: opens separate floating pane ("Notification History").
  # Archive all via CLI/viewer -> @notify_unread == 0, @notify_open == 0, 0 @notify_viewer panes.
  # Press Prefix + n when active queue empty: opens history pane instead of empty viewer.
}

test_status_daemon_badge_format_and_missing_venv_fallback() {
  # Verify ~/scripts/tmux_status_daemon.sh NEW_STATUS embeds `#{?#{>:#{@notify_unread},0},` (static tmux format, zero subprocesses).
  # Verify TMUX_NOTIFY_VENV=/nonexistent ~/bin/tmux-notify --print-layout --client-size 120x40 "Fallback" "Works"
  # delegates to ~/scripts/tmux-simple-notification with setup hint on stderr and exit 0.
}

test_no_tmux_server_ingest_persists_cleanly_and_popup_mode() {
  # 1. Run ~/bin/tmux-notify with TMUX unset and TMUX_TMPDIR pointing to empty dir:
  #    exits 0 and row is persisted in TMUX_NOTIFY_DB.
  # 2. Launch `~/bin/tmux-notify --viewer --popup-mode` in a tmux pane on isolated server:
  #    send unbound key `x` -> viewer exits cleanly without archiving the notification in SQLite.
}
```

- [ ] **Step 2: Run E2E test suite to verify it fails**

Run: `bash ~/scripts/tests/test_tmux_notify_v2.sh`
Expected: FAIL — `~/bin/tmux-notify` does not exist yet.

- [ ] **Step 3: Implement `cli.py`, `~/bin/tmux-notify`, `.tmux.conf` wiring, and `tmux_status_daemon.sh` badge**

1. Create `/home/marcel/lib/tmux_notify/cli.py` with `main(argv: list[str] | None = None) -> int`:
   - Parse control flags first (`--toggle`, `--history`, `--viewer`, `--popup-mode`, `--follow`, `--list-history`, `--preview`, `--delete-ids`, `--delete-archived`, `--sync-badge`, `--setup`) stopping at `--` so `tmux-notify -- "--history" "msg"` ingests a notification titled `"--history"`.
   - On ingest: `store.insert(title, message, source_pane, source_session)` → `tmux_ctl.sync_unread_badge(store.unread_count())` → `tmux_ctl.open_or_signal_viewer(self_bin, session=session)` → exit `0`.
   - On `--delete-ids` / `--delete-archived`: delete rows, call `sync_unread_badge(store.unread_count())`, call `signal_live_viewers()`.
2. Create `/home/marcel/bin/tmux-notify` (`chmod +x`):
   - Resolves `VENV_PY="${TMUX_NOTIFY_VENV:-${HOME}/.local/share/tmux-notify/venv}/bin/python"`.
   - If `[[ "${1:-}" == "--setup" ]]`: `exec bash "${HOME}/scripts/setup_tmux_notify_venv.sh"`.
   - If `[[ ! -x "${VENV_PY}" ]]`: print hint to stderr and `exec "${HOME}/scripts/tmux-simple-notification" "$@"`.
   - Otherwise `PYTHONPATH="${HOME}/lib${PYTHONPATH:+:${PYTHONPATH}}" exec "${VENV_PY}" -m tmux_notify.cli "$@"`.
3. Update `/home/marcel/.tmux.conf`:
   - Line 23 (`@tnotify-custom-cmd`): pass `--select-pane "%${PANE_ID}"` to `"${HOME}/bin/tmux-notify"` and remove trailing `; tmux switch-client -t %${PANE_ID}`.
   - Line 118: bump `set -g status-right-length 130`.
   - Near freed `Prefix + n` slot: `bind-key n run-shell -b "${HOME}/bin/tmux-notify --toggle"`.
   - Inside tmux 3.8+ `%if` guard block:
     ```tmux
     set-hook -g after-select-window    'if-shell -F "#{@notify_open}" "run-shell -b \"${HOME}/bin/tmux-notify --follow\"" ""'
     set-hook -g client-session-changed 'if-shell -F "#{@notify_open}" "run-shell -b \"${HOME}/bin/tmux-notify --follow\"" ""'
     ```
4. Update `/home/marcel/scripts/tmux_status_daemon.sh` line 202: prepend the literal single-quoted tmux conditional badge segment `#{?#{>:#{@notify_unread},0},#[fg=black,bg=yellow,bold] 🔔 #{@notify_unread} #[default],}` to `NEW_STATUS` (escaping `$` / avoiding bash expansion — zero extra forks or file reads!).

- [ ] **Step 4: Run ALL test suites across both modules to verify everything passes**

Run:
```bash
PYTHONPATH=~/lib ~/.local/share/tmux-notify/venv/bin/pytest ~/lib/tmux_notify/tests -v \
  && bash ~/scripts/tests/test_tmux_notify_v2.sh \
  && bash ~/scripts/tests/test_tmux_simple_notification.sh \
  && bash ~/scripts/tests/test_tmux_floating_keybindings.sh \
  && bash ~/scripts/tests/test_tmux_pane_index_switch.sh
```
Expected: PASS — every Python `pytest` test and all 4 Bash nested-tmux suites report 0 failures.

- [ ] **Step 5: Commit Task 7**

```bash
git add bin/tmux-notify lib/tmux_notify/cli.py .tmux.conf scripts/tmux_status_daemon.sh scripts/tests/test_tmux_notify_v2.sh
git commit -m "feat(tmux-notify): wire CLI entrypoint, tmux hooks, zero-cost status badge, and E2E tests"
```
