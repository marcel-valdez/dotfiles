"""Tests for CLI argument parsing, control modes, ingest, and env isolation."""

from __future__ import annotations

import json
import os
from pathlib import Path
import subprocess
import time
from unittest.mock import MagicMock

import pytest

from tmux_notify.cli import main
from tmux_notify.config import load_config
from tmux_notify.store import NotificationStore
from tmux_notify.tmux_ctl import PaneOrigin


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

    # --follow with --window / --session forwards explicit hook targets
    ctl.reset_mock()
    assert main(["--follow", "--window", "@7"]) == 0
    ctl.follow_active_window.assert_called_once_with(
        "/worktree/bin/tmux-notify", target_window="@7", session=None
    )

    ctl.reset_mock()
    assert main(["--follow", "--session", "tmp-shell"]) == 0
    ctl.follow_active_window.assert_called_once_with(
        "/worktree/bin/tmux-notify", target_window=None, session="tmp-shell"
    )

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
        ["--window"],
        ["--window", "@1"],
        ["--toggle", "--window", "@1"],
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


def test_cli_stage1_auto_archive_skips_badge_and_viewer_while_keeping_history(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[[rules]]\n"
        'name = "gtd-inbox-pulse"\n'
        'prefix = "gtd-inbox"\n'
        'action = "archive"\n'
        "\n"
        "[[rules]]\n"
        'name = "gtd-session-window"\n'
        'session = "gtd"\n'
        'window = "inbox"\n'
        'action = "archive"\n',
        encoding="utf-8",
    )

    ctl = MagicMock()
    ctl.get_pane_origin.return_value = PaneOrigin(
        session="gtd", window_id="@3", window_name="inbox", pane_id="%11"
    )
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    # 1. Prefix rule archives silently: no badge sync, no viewer open/signal.
    assert main(["gtd-inbox", "Processed 4 items"]) == 0
    ctl.sync_unread_badge.assert_not_called()
    ctl.sync_urgent_badge.assert_not_called()
    ctl.open_or_signal_viewer.assert_not_called()

    # 2. Session+window rule resolved via --select-pane archives silently too.
    assert main(["--select-pane", "%11", "--", "Background sync", "Completed"]) == 0
    ctl.sync_unread_badge.assert_not_called()
    ctl.sync_urgent_badge.assert_not_called()
    ctl.open_or_signal_viewer.assert_not_called()

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    assert store.list_active() == []
    assert store.badge_counts() == (0, 0)
    all_rows = store.list_all()
    assert len(all_rows) == 2
    assert all(row.is_archived for row in all_rows)
    assert {row.title for row in all_rows} == {"gtd-inbox", "Background sync"}


def test_cli_stage1_urgent_rule_and_explicit_tag_sync_urgent_badge(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[[rules]]\n"
        'name = "needs-input"\n'
        'regex = "approval required|needs your input"\n'
        'tag = "urgent"\n',
        encoding="utf-8",
    )

    ctl = MagicMock()
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    assert main(["Agent Blocked", "Approval required before running deploy"]) == 0
    ctl.sync_unread_badge.assert_called_with(1)
    ctl.sync_urgent_badge.assert_called_with(1)
    ctl.open_or_signal_viewer.assert_called_once_with(
        "/worktree/bin/tmux-notify", session=None
    )

    # Normal notification increments unread to 2 while keeping urgent at 1.
    ctl.reset_mock()
    assert main(["Build", "Done"]) == 0
    ctl.sync_unread_badge.assert_called_with(2)
    ctl.sync_urgent_badge.assert_called_with(1)

    # Explicit --tag urgent increments urgent to 2.
    ctl.reset_mock()
    assert main(["--tag", "urgent", "--tag=ops", "--", "Manual", "Check me"]) == 0
    ctl.sync_unread_badge.assert_called_with(3)
    ctl.sync_urgent_badge.assert_called_with(2)

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    by_title = {row.title: row for row in store.list_active()}
    assert by_title["Agent Blocked"].tags == ("urgent",)
    assert by_title["Build"].tags == ()
    assert by_title["Manual"].tags == ("urgent", "ops")


def test_cli_stage2_classifier_integration_and_tag_validation_errors(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    fake_cli = tmp_path / "fake_flash_lite.sh"
    fake_cli.write_text(
        "#!/bin/sh\n"
        'case "$*" in\n'
        '  *"BLOCKED_APPROVAL"*) printf \'{"structured_output":{"classification":"NOTIFY_URGENT"}}\\n\' ;;\n'
        '  *"LOW_SIGNAL_PULSE"*) printf \'{"structured_output":{"classification":"SILENT_ARCHIVE"}}\\n\' ;;\n'
        '  *) printf \'{"structured_output":{"classification":"NOTIFY_NORMAL"}}\\n\' ;;\n'
        "esac\n",
        encoding="utf-8",
    )
    os.chmod(fake_cli, 0o700)

    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        f'cli_bin = "{fake_cli}"\n'
        'model = "test-flash"\n'
        "timeout_secs = 3.0\n",
        encoding="utf-8",
    )

    ctl = MagicMock()
    ctl.get_pane_origin.return_value = None
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    assert main(["LowSignal", "LOW_SIGNAL_PULSE"]) == 0
    ctl.sync_unread_badge.assert_not_called()
    ctl.open_or_signal_viewer.assert_not_called()

    assert main(["ApprovalGate", "BLOCKED_APPROVAL"]) == 0
    ctl.sync_unread_badge.assert_called_with(1)
    ctl.sync_urgent_badge.assert_called_with(1)
    ctl.open_or_signal_viewer.assert_called_once()

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    active = store.list_active()
    assert len(active) == 1
    assert active[0].title == "ApprovalGate"
    assert active[0].is_urgent is True

    # Invalid --tag combinations return exit code 2.
    for bad_argv in (
        ["--tag"],
        ["--tag", "  "],
        ["--tag="],
        ["--tag", ",,"],
        ["--toggle", "--tag", "urgent"],
    ):
        rc = main(bad_argv)
        assert rc == 2, f"expected exit 2 for {bad_argv}, got {rc}"
        assert capsys.readouterr().err


def test_cli_pane_rule_resolves_pane_from_session_and_explicit_urgent_skips_stage2(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    boom_cli = tmp_path / "boom_cli.sh"
    boom_cli.write_text(
        '#!/bin/sh\nprintf \'{"structured_output":{"classification":"SILENT_ARCHIVE"}}\\n\'\n',
        encoding="utf-8",
    )
    os.chmod(boom_cli, 0o700)

    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        f'cli_bin = "{boom_cli}"\n'
        "timeout_secs = 2.0\n"
        "\n"
        "[[rules]]\n"
        'name = "pane-only-archive"\n'
        'pane = "%7"\n'
        'action = "archive"\n',
        encoding="utf-8",
    )

    ctl = MagicMock()
    ctl.get_pane_origin.return_value = PaneOrigin(
        session="gtd", window_id="@3", window_name="inbox", pane_id="%7"
    )
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    # 1. --session without --select-pane resolves active pane %7 -> Stage 1 archives.
    assert main(["--session", "gtd", "--", "Pulse", "Quiet"]) == 0
    ctl.get_pane_origin.assert_called_once_with(pane_id=None, session="gtd")
    ctl.open_or_signal_viewer.assert_not_called()

    # 2. Explicit --tag urgent skips Stage 2 (cannot be auto-archived by boom_cli)
    #    and skips unnecessary get_pane_origin when --select-pane satisfies pane rule.
    ctl.reset_mock()
    assert (
        main(["--select-pane", "%9", "--tag", "urgent", "--", "Cron", "Manual check"])
        == 0
    )
    ctl.get_pane_origin.assert_not_called()
    ctl.sync_unread_badge.assert_called_with(1)
    ctl.sync_urgent_badge.assert_called_with(1)
    ctl.open_or_signal_viewer.assert_called_once()

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    active = store.list_active()
    assert len(active) == 1
    assert active[0].title == "Cron"
    assert active[0].is_urgent is True
    assert active[0].is_archived is False


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/provides[1]@d56d9eb8 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/provides[2]@3414f7d0 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/provides[3]@7d09e72a positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/provides[4]@e69ce201 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/provides[5]@325d22fa positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/provides[6]@780f3660 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter/rules[1]@a34d80fa positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter/rules[2]@8ec2a661 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter/rules[3]@8fdb42f2 positive
def test_cli_four_tier_delivery_emit_decision_and_router_invariants(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    import json

    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    monkeypatch.delenv("TMUX_PANE", raising=False)
    transcript = tmp_path / "conv_transcript.jsonl"
    transcript.write_text(
        json.dumps(
            {
                "step_index": 1,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "status": "DONE",
                "content": "TRANSCRIPT_YIELD_MARKER waiting for presubmit",
            }
        )
        + "\n",
        encoding="utf-8",
    )
    context_file = tmp_path / "final_output.txt"
    context_file.write_text("CONTEXT_UNCERTAIN_MARKER", encoding="utf-8")

    fake_cli = tmp_path / "fake_four_tier.sh"
    fake_cli.write_text(
        "#!/bin/sh\n"
        'case "$*" in\n'
        '  *"TRANSCRIPT_YIELD_MARKER"*) printf \'{"structured_output":{"classification":"SILENT_ARCHIVE"}}\\n\' ;;\n'
        '  *"CONTEXT_UNCERTAIN_MARKER"*) printf \'{"structured_output":{"classification":"NOTIFY_READ"}}\\n\' ;;\n'
        '  *"URGENT_CASE"*) printf \'{"structured_output":{"classification":"NOTIFY_URGENT"}}\\n\' ;;\n'
        '  *) printf \'{"structured_output":{"classification":"NOTIFY_NORMAL"}}\\n\' ;;\n'
        "esac\n",
        encoding="utf-8",
    )
    os.chmod(fake_cli, 0o700)

    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        f'cli_bin = "{fake_cli}"\n'
        'model = "test-flash"\n'
        "timeout_secs = 3.0\n",
        encoding="utf-8",
    )

    ctl = MagicMock()
    ctl.get_pane_origin.return_value = None
    ctl.find_pane_by_conversation_id.return_value = None
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    outcomes: list[dict[str, object]] = []

    def _assert_router_invariants(
        prev_count: int, expected_tier: str, payload: dict[str, object], opened: bool
    ) -> None:
        all_rows = store.list_all()
        assert len(all_rows) == prev_count + 1
        assert payload["classification"] == expected_tier
        outcomes.append({**payload, "opened_viewer": opened})
        for entry in outcomes:
            tier = entry["classification"]
            if tier in ("SILENT_ARCHIVE", "NOTIFY_READ"):
                assert entry["opened_viewer"] is False
                assert entry["external_allowed"] is False
            if tier == "SILENT_ARCHIVE":
                assert entry["archived"] is True
            if tier == "NOTIFY_READ":
                assert entry["archived"] is False
                assert entry["is_read"] is True

    # 1. SILENT_ARCHIVE driven by transcript tail.
    assert (
        main(
            [
                "--emit-decision",
                "--transcript-path",
                str(transcript),
                "--",
                "Jetski Run Completed",
                "Workspace [ws]: done",
            ]
        )
        == 0
    )
    out1 = json.loads(capsys.readouterr().out.strip())
    assert ctl.open_or_signal_viewer.call_count == 0
    assert ctl.signal_live_viewers.call_count == 0
    assert ctl.sync_unread_badge.call_count == 0
    _assert_router_invariants(0, "SILENT_ARCHIVE", out1, opened=False)

    # 2. NOTIFY_READ driven by --context-file: marks read, silent reload only, no open.
    ctl.reset_mock()
    assert (
        main(
            [
                "--emit-decision",
                "--context-file",
                str(context_file),
                "--",
                "Jetski Run Completed",
                "Workspace [ws]: maybe done",
            ]
        )
        == 0
    )
    out2 = json.loads(capsys.readouterr().out.strip())
    assert out2["is_read"] is True
    assert out2["archived"] is False
    assert out2["external_allowed"] is False
    ctl.open_or_signal_viewer.assert_not_called()
    ctl.sync_unread_badge.assert_not_called()
    ctl.signal_live_viewers.assert_called_once()
    _assert_router_invariants(1, "NOTIFY_READ", out2, opened=False)

    # 3. NOTIFY_NORMAL: unread, badge synced, viewer opened, external allowed.
    ctl.reset_mock()
    assert main(["--emit-decision", "--", "Done", "Ready for next prompt"]) == 0
    out3 = json.loads(capsys.readouterr().out.strip())
    assert out3["archived"] is False
    assert out3["is_read"] is False
    assert out3["tags"] == []
    assert out3["external_allowed"] is True
    ctl.sync_unread_badge.assert_called_with(1)
    ctl.open_or_signal_viewer.assert_called_once()
    _assert_router_invariants(2, "NOTIFY_NORMAL", out3, opened=True)

    # 4. NOTIFY_URGENT: unread + urgent tag, badges synced, viewer opened, external allowed.
    ctl.reset_mock()
    assert main(["--emit-decision", "--", "Alert", "URGENT_CASE"]) == 0
    out4 = json.loads(capsys.readouterr().out.strip())
    assert out4["archived"] is False
    assert out4["is_read"] is False
    assert "urgent" in out4["tags"]
    assert out4["external_allowed"] is True
    ctl.sync_unread_badge.assert_called_with(2)
    ctl.sync_urgent_badge.assert_called_with(1)
    ctl.open_or_signal_viewer.assert_called_once()
    _assert_router_invariants(3, "NOTIFY_URGENT", out4, opened=True)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0004 OriginPaneResolver.resolve/provides[1]@7b8d4068 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0004 OriginPaneResolver.resolve/provides[2]@37c9db22 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0004 OriginPaneResolver.resolve/provides[3]@0c4930d2 positive
def test_cli_origin_pane_short_circuits_and_persists_resolved_pane(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    import json

    db_path = _setup_isolated_env(monkeypatch, tmp_path)
    monkeypatch.delenv("TMUX_PANE", raising=False)
    root_cid = "11111111-2222-3333-4444-555555555555"
    child_cid = "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"

    ctl = MagicMock()
    ctl.find_pane_by_conversation_id.side_effect = lambda cid: (
        PaneOrigin(session="work", window_id="@2", window_name="agent", pane_id="%88")
        if cid == root_cid
        else None
    )
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: ctl)

    # 1. Explicit --select-pane short-circuits: find_pane_by_conversation_id MUST NOT run.
    assert (
        main(
            [
                "--select-pane",
                "%12",
                "--root-conversation-id",
                root_cid,
                "--conversation-id",
                child_cid,
                "--emit-decision",
                "--",
                "ExplicitPane",
                "Done",
            ]
        )
        == 0
    )
    out1 = json.loads(capsys.readouterr().out.strip())
    assert out1["source_pane"] == "%12"
    ctl.find_pane_by_conversation_id.assert_not_called()

    # 2. Missing --select-pane resolves via --root-conversation-id and persists into SQLite.
    ctl.reset_mock()
    assert (
        main(
            [
                "--root-conversation-id",
                root_cid,
                "--conversation-id",
                child_cid,
                "--emit-decision",
                "--",
                "ResolvedPane",
                "Subagent approval",
            ]
        )
        == 0
    )
    out2 = json.loads(capsys.readouterr().out.strip())
    assert out2["source_pane"] == "%88"
    assert out2["source_session"] == "work"
    ctl.find_pane_by_conversation_id.assert_called_once_with(root_cid)

    # 3. Malformed root/conv IDs skip conversation lookup completely and fall back to $TMUX_PANE.
    ctl.reset_mock()
    monkeypatch.setenv("TMUX_PANE", "%55")
    assert (
        main(
            [
                "--root-conversation-id",
                "../evil",
                "--conversation-id",
                "bad;id",
                "--emit-decision",
                "--",
                "AmbientPane",
                "Fallback",
            ]
        )
        == 0
    )
    out3 = json.loads(capsys.readouterr().out.strip())
    assert out3["source_pane"] == "%55"
    ctl.find_pane_by_conversation_id.assert_not_called()

    cfg = load_config()
    store = NotificationStore(db_path, cfg.retention)
    by_title = {row.title: row for row in store.list_all()}
    assert by_title["ExplicitPane"].source_pane == "%12"
    assert by_title["ResolvedPane"].source_pane == "%88"
    assert by_title["ResolvedPane"].source_session == "work"
    assert by_title["AmbientPane"].source_pane == "%55"


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
def test_stage1_keep_rule_with_explicit_urgent_tag_reconciles_to_notify_urgent(
    monkeypatch, tmp_path: Path, capsys
) -> None:
    db_path = tmp_path / "notifications.db"
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[[rules]]\n"
        'name = "keep-deploy"\n'
        'prefix = "Deploy"\n'
        'action = "keep"\n',
        encoding="utf-8",
    )
    monkeypatch.setenv("TMUX_NOTIFY_DB", str(db_path))
    monkeypatch.setenv("TMUX_NOTIFY_CONFIG", str(cfg_path))
    monkeypatch.setenv("TMUX_PANE", "%10")
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: MagicMock())

    assert (
        main(["--tag", "urgent", "--emit-decision", "--", "Deploy", "Approve prod"])
        == 0
    )
    out = json.loads(capsys.readouterr().out.strip())
    assert out["classification"] == "NOTIFY_URGENT"
    assert out["external_allowed"] is True
    assert "urgent" in out["tags"]

    store = NotificationStore(db_path, load_config().retention)
    rows = store.list_all()
    assert len(rows) == 1
    assert rows[0].is_urgent is True
    assert rows[0].is_read is False
    assert rows[0].is_archived is False


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0005 NotificationSummarizer.summarize/provides[1]@f29bb873 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0005 NotificationSummarizer.summarize/provides[2]@e60b22ab positive
def test_summarizer_skips_when_no_conversation_context_or_stage1_archived(
    monkeypatch, tmp_path: Path, capsys
) -> None:
    db_path = tmp_path / "notifications.db"
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[[rules]]\n"
        'name = "arch-gtd"\n'
        'prefix = "gtd-inbox"\n'
        'action = "archive"\n'
        "\n"
        "[classifier]\n"
        "enabled = false\n"
        "\n"
        "[summarizer]\n"
        "enabled = true\n"
        'style = "SHORT"\n',
        encoding="utf-8",
    )
    monkeypatch.setenv("TMUX_NOTIFY_DB", str(db_path))
    monkeypatch.setenv("TMUX_NOTIFY_CONFIG", str(cfg_path))
    monkeypatch.setenv("TMUX_PANE", "%10")
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: MagicMock())

    sum_calls = 0

    def _spy_summarizer(*_a, **_kw):
        nonlocal sum_calls
        sum_calls += 1
        return "Should not be called."

    monkeypatch.setattr("tmux_notify.cli.summarize_with_flash_lite", _spy_summarizer)

    # 1. No conversation/transcript/context_file -> summarizer MUST NOT run.
    assert main(["--emit-decision", "--", "Cron", "gcert expires soon"]) == 0
    out1 = json.loads(capsys.readouterr().out.strip())
    assert out1["summary"] == ""
    assert sum_calls == 0

    # 2. Stage 1 archive rule even with conversation_id -> summarizer MUST NOT run.
    assert (
        main(
            [
                "--conversation-id",
                "11111111-2222-3333-4444-555555555555",
                "--emit-decision",
                "--",
                "gtd-inbox",
                "Synced",
            ]
        )
        == 0
    )
    out2 = json.loads(capsys.readouterr().out.strip())
    assert out2["archived"] is True
    assert out2["summary"] == ""
    assert sum_calls == 0


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_parallel_classifier_and_summarizer_overlap_and_emit_summary(
    monkeypatch, tmp_path: Path, capsys
) -> None:
    import threading
    import time as _time
    from tmux_notify.classifier import IngestionDecision, TIER_NOTIFY_NORMAL

    db_path = tmp_path / "notifications.db"
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        "\n"
        "[summarizer]\n"
        "enabled = true\n"
        'style = "SHORT"\n',
        encoding="utf-8",
    )
    ctx_file = tmp_path / "final.txt"
    ctx_file.write_text("Finished notification filter and passed 251 tests.", encoding="utf-8")

    monkeypatch.setenv("TMUX_NOTIFY_DB", str(db_path))
    monkeypatch.setenv("TMUX_NOTIFY_CONFIG", str(cfg_path))
    monkeypatch.setenv("TMUX_PANE", "%10")
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: MagicMock())

    barrier = threading.Barrier(2, timeout=2.0)

    def _fake_cls(ctx, cfg):
        barrier.wait()
        return IngestionDecision(
            archived=False,
            is_read=False,
            tags=(),
            decided_by="classifier",
            classification=TIER_NOTIFY_NORMAL,
        )

    def _fake_sum(ctx, cfg, *, latest_user_request=None, cancel_event=None):
        barrier.wait()
        return "Notification filter: passed 251 tests, ready to commit."

    monkeypatch.setattr("tmux_notify.cli.classify_with_flash_lite", _fake_cls)
    monkeypatch.setattr("tmux_notify.cli.summarize_with_flash_lite", _fake_sum)

    started = _time.monotonic()
    assert (
        main(
            [
                "--conversation-id",
                "11111111-2222-3333-4444-555555555555",
                "--context-file",
                str(ctx_file),
                "--emit-decision",
                "--",
                "Jetski Run Completed",
                "Done in 84s",
            ]
        )
        == 0
    )
    assert (_time.monotonic() - started) < 2.0
    out = json.loads(capsys.readouterr().out.strip())
    assert out["classification"] == "NOTIFY_NORMAL"
    assert out["summary"] == "Notification filter: passed 251 tests, ready to commit."

    store = NotificationStore(db_path, load_config().retention)
    rows = store.list_all()
    assert len(rows) == 1
    assert rows[0].summary == "Notification filter: passed 251 tests, ready to commit."


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_silent_archive_cancels_summarizer_without_waiting_and_urgent_runs_solo(
    monkeypatch, tmp_path: Path, capsys
) -> None:
    import time as _time
    from tmux_notify.classifier import IngestionDecision, TIER_SILENT_ARCHIVE

    db_path = tmp_path / "notifications.db"
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        "\n"
        "[summarizer]\n"
        "enabled = true\n"
        'style = "SHORT"\n',
        encoding="utf-8",
    )
    ctx_file = tmp_path / "ctx.txt"
    ctx_file.write_text("Waiting on presubmit.", encoding="utf-8")

    monkeypatch.setenv("TMUX_NOTIFY_DB", str(db_path))
    monkeypatch.setenv("TMUX_NOTIFY_CONFIG", str(cfg_path))
    monkeypatch.setenv("TMUX_PANE", "%10")
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: MagicMock())

    cancel_observed = False

    def _fast_archive(ctx, cfg):
        return IngestionDecision(
            archived=True,
            is_read=False,
            tags=(),
            decided_by="classifier",
            classification=TIER_SILENT_ARCHIVE,
        )

    def _slow_sum(ctx, cfg, *, latest_user_request=None, cancel_event=None):
        nonlocal cancel_observed
        if cancel_event is not None and cancel_event.wait(timeout=3.0):
            cancel_observed = True
            return ""
        return "Should have been cancelled."

    monkeypatch.setattr("tmux_notify.cli.classify_with_flash_lite", _fast_archive)
    monkeypatch.setattr("tmux_notify.cli.summarize_with_flash_lite", _slow_sum)

    started = _time.monotonic()
    assert (
        main(
            [
                "--conversation-id",
                "11111111-2222-3333-4444-555555555555",
                "--context-file",
                str(ctx_file),
                "--emit-decision",
                "--",
                "Jetski Run Completed",
                "Waiting on S10",
            ]
        )
        == 0
    )
    assert (_time.monotonic() - started) < 1.5
    out_arch = json.loads(capsys.readouterr().out.strip())
    assert out_arch["archived"] is True
    assert out_arch["summary"] == ""
    assert cancel_observed is True

    # Solo summarizer on --tag urgent with conversation context.
    monkeypatch.setattr(
        "tmux_notify.cli.summarize_with_flash_lite",
        lambda *_a, **_kw: "ASRF transpiler: needs approval to submit CL.",
    )
    assert (
        main(
            [
                "--tag",
                "urgent",
                "--conversation-id",
                "11111111-2222-3333-4444-555555555555",
                "--context-file",
                str(ctx_file),
                "--emit-decision",
                "--",
                "Jetski Approval Required",
                "Permission: hg submit",
            ]
        )
        == 0
    )
    out_urg = json.loads(capsys.readouterr().out.strip())
    assert out_urg["classification"] == "NOTIFY_URGENT"
    assert out_urg["summary"] == "ASRF transpiler: needs approval to submit CL."


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_unreachable_llm_binary_degrades_to_deterministic_only(
    monkeypatch, tmp_path: Path, capsys
) -> None:
    db_path = tmp_path / "notifications.db"
    cfg_path = tmp_path / "config.toml"
    missing_cli = str(tmp_path / "missing_llm_cli")
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        f'cli_bin = "{missing_cli}"\n'
        "\n"
        "[summarizer]\n"
        "enabled = true\n"
        f'cli_bin = "{missing_cli}"\n',
        encoding="utf-8",
    )
    monkeypatch.setenv("TMUX_NOTIFY_DB", str(db_path))
    monkeypatch.setenv("TMUX_NOTIFY_CONFIG", str(cfg_path))
    monkeypatch.setenv("TMUX_PANE", "%10")
    monkeypatch.setattr("tmux_notify.cli.TmuxController", lambda cfg: MagicMock())

    assert (
        main(
            [
                "--conversation-id",
                "11111111-2222-3333-4444-555555555555",
                "--emit-decision",
                "--",
                "Jetski Run Completed",
                "Done in 90s",
            ]
        )
        == 0
    )
    out = json.loads(capsys.readouterr().out.strip())
    assert out["classification"] == "NOTIFY_NORMAL"
    assert out["external_allowed"] is True
    assert out["summary"] == ""
