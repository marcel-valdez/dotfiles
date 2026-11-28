"""Tests for CLI argument parsing, control modes, ingest, and env isolation."""

from __future__ import annotations

import os
from pathlib import Path
import subprocess
import time
from unittest.mock import MagicMock

import pytest

from tmux_notify.cli import main
from tmux_notify.config import load_config
from tmux_notify.store import NotificationStore


def _setup_isolated_env(monkeypatch: pytest.MonkeyPatch, tmp_path: Path) -> Path:
    db_path = tmp_path / "notifications.db"
    cfg_path = tmp_path / "config.toml"
    rt_dir = tmp_path / "runtime"
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("TMUX_NOTIFY_DB", str(db_path))
    monkeypatch.setenv("TMUX_NOTIFY_CONFIG", str(cfg_path))
    monkeypatch.setenv("TMUX_NOTIFY_RUNTIME_DIR", str(rt_dir))
    monkeypatch.setenv("TMUX_NOTIFY_SELF_BIN", "/worktree/bin/tmux-notify")
    return db_path


def test_ingest_positional_variants_and_double_dash_escape(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    ctl = MagicMock()
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    # 1. Leading-dash control flag name after `--` must ingest as title, not trigger --history.
    rc = main(["--select-pane", "%4", "--session", "dev", "--", "--history", "Body", "text"])
    assert rc == 0

    # 2. Single positional arg defaults title to NOTIFICATION.
    assert main(["Single body"]) == 0

    # 3. Zero positional args ingest empty body with NOTIFICATION title.
    assert main([]) == 0

    # 4. Control flag after first positional arg is treated as message text, not a flag.
    assert main(["Build", "--toggle"]) == 0

    # 5. Unrecognized leading-dash title without `--` still stops option parsing cleanly.
    assert main(["-bullet", "body line"]) == 0

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    rows = store.list_all()
    assert len(rows) == 5

    by_title = {row.title: row for row in rows}
    assert by_title["--history"].message == "Body text"
    assert by_title["--history"].source_pane == "%4"
    assert by_title["--history"].source_session == "dev"
    assert by_title["Build"].message == "--toggle"
    assert by_title["-bullet"].message == "body line"
    assert {r.message for r in rows if r.title == "NOTIFICATION"} == {"Single body", ""}

    assert ctl.sync_unread_badge.call_count == 5
    ctl.sync_unread_badge.assert_called_with(5)
    ctl.open_or_signal_viewer.assert_any_call("/worktree/bin/tmux-notify", session="dev")
    ctl.open_or_signal_viewer.assert_any_call("/worktree/bin/tmux-notify", session=None)


def test_ingest_uses_default_self_bin_when_env_unset(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    _setup_isolated_env(monkeypatch, tmp_path)
    monkeypatch.delenv("TMUX_NOTIFY_SELF_BIN", raising=False)
    ctl = MagicMock()
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    assert main(["Hello", "World"]) == 0
    called_bin = ctl.open_or_signal_viewer.call_args.args[0]
    assert called_bin.endswith("/bin/tmux-notify")


def test_list_history_and_preview_rendering(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    now = time.time()
    n1 = store.insert("First", "Line one", source_pane="%1", source_session="work", now=now - 100.0)
    n2 = store.insert("Second", "word " * 30, source_pane="%2", source_session="main", now=now - 50.0)
    store.archive(n1.id, now=now - 10.0)

    assert main(["--list-history"]) == 0
    list_out = capsys.readouterr().out.splitlines()
    assert len(list_out) == 2
    assert list_out[0].startswith(f"{n2.id}\t")
    assert list_out[1].startswith(f"{n1.id}\t")
    assert "Second" in list_out[0]
    assert "ARCH" in list_out[1]

    # Explicit COLS argument wraps preview cleanly
    assert main(["--preview", str(n2.id), "40"]) == 0
    prev_out = capsys.readouterr().out
    assert "Second" in prev_out and "%2" in prev_out

    # Falls back to FZF_PREVIEW_COLUMNS when COLS omitted
    monkeypatch.setenv("FZF_PREVIEW_COLUMNS", "45")
    assert main(["--preview", str(n1.id)]) == 0
    prev_env = capsys.readouterr().out
    assert "First" in prev_env and "ARCHIVED" in prev_env

    # Missing ID returns exit code 1
    assert main(["--preview", "999999"]) == 1
    assert "not found" in capsys.readouterr().err.lower()


def test_delete_ids_delete_archived_and_sync_badge(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    now = time.time()
    n1 = store.insert("A", "one", now=now - 400.0)
    n2 = store.insert("B", "two", now=now - 300.0)
    n3 = store.insert("C", "three", now=now - 200.0)
    n4 = store.insert("D", "four", now=now - 100.0)
    store.archive(n1.id, now=now - 90.0)
    store.mark_read(n4.id, now=now - 80.0)

    ctl = MagicMock()
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    # Delete multi-selected IDs (including spaces inside a single token like fzf {+1} edge cases)
    assert main(["--delete-ids", str(n2.id), str(n3.id)]) == 0
    remaining = {n.id for n in store.list_all()}
    assert remaining == {n1.id, n4.id}
    ctl.sync_unread_badge.assert_called_with(0)
    ctl.signal_live_viewers.assert_called_once()

    # Empty --delete-ids is a safe no-op
    ctl.reset_mock()
    assert main(["--delete-ids", ""]) == 0
    ctl.sync_unread_badge.assert_called_once_with(0)
    ctl.signal_live_viewers.assert_called_once()

    # Delete archived removes only archived entries
    n5 = store.insert("E", "five", now=now - 50.0)
    ctl.reset_mock()
    assert main(["--delete-archived"]) == 0
    remaining_after_arch = {n.id for n in store.list_all()}
    assert remaining_after_arch == {n4.id, n5.id}
    ctl.sync_unread_badge.assert_called_once_with(1)
    ctl.signal_live_viewers.assert_called_once()

    # --sync-badge updates unread count cleanly
    ctl.reset_mock()
    assert main(["--sync-badge"]) == 0
    ctl.sync_unread_badge.assert_called_once_with(1)


def test_toggle_follow_history_and_viewer_dispatch(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)

    ctl = MagicMock()
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    # --toggle with empty queue passes has_active=False
    assert main(["--toggle"]) == 0
    ctl.sync_unread_badge.assert_called_with(0)
    ctl.toggle_viewer.assert_called_once_with("/worktree/bin/tmux-notify", has_active=False)

    # --toggle with active entry passes has_active=True
    store.insert("Live", "Body", now=time.time())
    ctl.reset_mock()
    assert main(["--toggle"]) == 0
    ctl.sync_unread_badge.assert_called_with(1)
    ctl.toggle_viewer.assert_called_once_with("/worktree/bin/tmux-notify", has_active=True)

    # --follow delegates to follow_active_window
    ctl.reset_mock()
    assert main(["--follow"]) == 0
    ctl.follow_active_window.assert_called_once_with("/worktree/bin/tmux-notify")

    # --history with live tmux server opens separate floating pane (no recursion)
    ctl.reset_mock()
    ctl.is_server_running.return_value = True
    hist_calls: list[tuple] = []
    monkeypatch.setattr(
        "tmux_notify.history.run_history_browser",
        lambda st, cf, tc, sb: hist_calls.append((st, cf, tc, sb)) or 0,
    )
    assert main(["--history"]) == 0
    ctl.open_history_pane.assert_called_once_with("/worktree/bin/tmux-notify")
    assert hist_calls == []

    # --history --inline inside spawned floating pane runs fzf browser directly
    ctl.reset_mock()
    assert main(["--history", "--inline"]) == 0
    ctl.open_history_pane.assert_not_called()
    assert len(hist_calls) == 1
    assert hist_calls[0][3] == "/worktree/bin/tmux-notify"

    # --history without tmux server falls back to running browser inline
    ctl.reset_mock()
    hist_calls.clear()
    ctl.is_server_running.return_value = False
    assert main(["--history"]) == 0
    ctl.open_history_pane.assert_not_called()
    assert len(hist_calls) == 1

    # --viewer forwards TMUX_PANE and --popup-mode correctly
    viewer_init_args: list[dict] = []

    class FakeViewer:
        def __init__(self, st, cf, tc, sb, *, popup_mode=False, pane_id=None):
            viewer_init_args.append(
                {
                    "self_bin": sb,
                    "popup_mode": popup_mode,
                    "pane_id": pane_id,
                }
            )

        def run(self):
            viewer_init_args.append({"ran": True})

    monkeypatch.setattr("tmux_notify.viewer.NotificationViewerApp", FakeViewer)
    monkeypatch.setenv("TMUX_PANE", "%17")
    assert main(["--viewer"]) == 0
    assert viewer_init_args == [
        {"self_bin": "/worktree/bin/tmux-notify", "popup_mode": False, "pane_id": "%17"},
        {"ran": True},
    ]

    viewer_init_args.clear()
    assert main(["--viewer", "--popup-mode"]) == 0
    assert viewer_init_args == [
        {"self_bin": "/worktree/bin/tmux-notify", "popup_mode": True, "pane_id": None},
        {"ran": True},
    ]


def test_cli_validation_errors_and_setup_mode(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    _setup_isolated_env(monkeypatch, tmp_path)

    for bad_argv in (
        ["--select-pane"],
        ["--session"],
        ["--preview"],
        ["--preview", "abc"],
        ["--preview", "1", "notint"],
        ["--delete-ids", "1", "bad"],
        ["--popup-mode"],
        ["--inline"],
        ["--toggle", "--history"],
    ):
        rc = main(bad_argv)
        assert rc == 2, f"expected exit 2 for {bad_argv}, got {rc}"
        assert capsys.readouterr().err

    ran_cmds: list[list[str]] = []
    monkeypatch.setattr(
        "tmux_notify.cli.subprocess.run",
        lambda cmd, **kw: ran_cmds.append(cmd) or subprocess.CompletedProcess(cmd, 0),
    )
    assert main(["--setup"]) == 0
    assert len(ran_cmds) == 1
    assert ran_cmds[0][0] == "bash"
    assert ran_cmds[0][1].endswith("scripts/setup_tmux_notify_venv.sh")
