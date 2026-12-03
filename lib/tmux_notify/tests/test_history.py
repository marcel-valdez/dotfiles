"""Tests for fzf all-history browser and Rich preview renderer."""

from __future__ import annotations

import os
from pathlib import Path
import re
import subprocess
import time
from unittest.mock import MagicMock

import pytest

from tmux_notify.config import NotifyConfig, load_config
from tmux_notify.history import (
    build_fzf_command,
    format_history_line,
    render_preview,
    run_history_browser,
)
from tmux_notify.store import Notification, NotificationStore

_ANSI_RE = re.compile(r"\x1b\[[0-9;:?]*[A-Za-z]")


def _strip_ansi(text: str) -> str:
    return _ANSI_RE.sub("", text)


def _make_cfg(tmp_path: Path, toml_text: str = "") -> NotifyConfig:
    cfg_path = tmp_path / "config.toml"
    if toml_text:
        cfg_path.write_text(toml_text, encoding="utf-8")
        return load_config(path=cfg_path, env={"HOME": str(tmp_path)})
    return load_config(path=tmp_path / "none.toml", env={"HOME": str(tmp_path)})


def test_format_history_line_has_id_timestamp_status_and_single_line_body():
    n = Notification(
        7,
        1700000000.0,
        "Build",
        "Line 1\nLine 2\tmore",
        "%3",
        "main",
        False,
        False,
        None,
        None,
    )
    line = format_history_line(n)
    parts = line.split("\t")
    assert len(parts) == 4
    assert parts[0] == "7"
    assert re.match(r"^\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}$", parts[1])
    assert "\n" not in line
    assert "\r" not in line
    assert "UNREAD" in _strip_ansi(parts[2])
    assert "Build" in parts[3] and "Line 1 Line 2" in parts[3]


def test_format_history_line_status_badges_and_column_safety():
    unread = Notification(1, 1700000000.0, "T1", "B1", None, None, False, False, None, None)
    read = Notification(2, 1700000000.0, "T2", "B2", None, None, True, False, 1700000005.0, None)
    archived = Notification(
        3, 1700000000.0, "T\t3\r\nX", "B\t3\r\nY\x1b[2J", None, None, False, True, None, 1700000010.0
    )
    empty_body = Notification(4, 1700000000.0, "OnlyTitle", "   \n\t  ", None, None, True, False, 1.0, None)

    u_parts = format_history_line(unread).split("\t")
    r_parts = format_history_line(read).split("\t")
    a_parts = format_history_line(archived).split("\t")
    e_parts = format_history_line(empty_body).split("\t")

    assert "● UNREAD" in _strip_ansi(u_parts[2])
    assert "○ READ" in _strip_ansi(r_parts[2])
    assert "▪ ARCH" in _strip_ansi(a_parts[2])
    assert len(a_parts) == 4
    assert "\x1b[2J" not in a_parts[3]
    assert "T 3 X" in a_parts[3] and "B 3 Y" in a_parts[3]
    assert len(e_parts) == 4
    assert e_parts[3] == "OnlyTitle"


def test_render_preview_respects_width_and_includes_metadata():
    n = Notification(
        7,
        1700000000.0,
        "Deploy",
        "word " * 40,
        "%3",
        "main",
        True,
        True,
        1700000010.0,
        1700000020.0,
    )
    out = render_preview(n, width=40)
    assert "Deploy" in out and "ARCHIVED" in out and "%3" in out and "main" in out
    plain = _strip_ansi(out)
    for line in plain.splitlines():
        assert len(line) <= 40


def test_render_preview_handles_ansi_markup_escaping_and_min_width():
    ansi_notif = Notification(
        9,
        1700000000.0,
        "[bold red]Unsafe[/bold red]",
        "\x1b[32mGreen line\x1b[0m\n" + ("longword " * 10),
        "%9",
        "[unclosed",
        False,
        False,
        None,
        None,
    )
    out = render_preview(ansi_notif, width=10)
    plain = _strip_ansi(out)
    collapsed = " ".join(plain.split())
    assert "[bold red]Unsafe[/bold red]" in collapsed
    assert "[unclosed" in collapsed
    assert "UNREAD" in plain
    assert "\x1b[32m" in out
    for line in plain.splitlines():
        assert len(line) <= 20


def test_build_fzf_command_wires_emacs_nav_multi_and_delete_keys(tmp_path):
    cfg = load_config(path=tmp_path / "none.toml", env={"HOME": str(tmp_path)})
    cmd = build_fzf_command(cfg, "/home/marcel/bin/tmux-notify")
    joined = " ".join(cmd)
    assert "--multi" in cmd and "--no-sort" in cmd and "--with-nth=2.." in cmd
    assert "--ansi" in cmd and "--delimiter=\t" in cmd
    assert "ctrl-delete:execute-silent(" in joined and "--delete-ids {+1}" in joined
    assert "shift-delete:execute-silent(" in joined and "--delete-archived" in joined
    assert "ctrl-n:down" in joined and "ctrl-p:up" in joined and "ctrl-g:abort" in joined
    assert "--preview=" in joined and "--preview {1}" in joined


def test_build_fzf_command_quotes_spaces_respects_custom_keys_and_fzf_lookup(
    tmp_path, monkeypatch
):
    cfg = _make_cfg(
        tmp_path,
        """
[keys]
history_delete_selected = "ctrl-x"
history_delete_archived = "alt-d"
""",
    )
    fake_home = tmp_path / "home"
    home_fzf = fake_home / "bin" / "fzf"
    home_fzf.parent.mkdir(parents=True)
    home_fzf.write_text("#!/bin/sh\n", encoding="utf-8")
    os.chmod(home_fzf, 0o755)

    monkeypatch.setattr(Path, "home", classmethod(lambda cls: fake_home))
    cmd = build_fzf_command(cfg, "/tmp/my scripts/tmux-notify")
    joined = " ".join(cmd)
    assert cmd[0] == str(home_fzf)
    assert "'/tmp/my scripts/tmux-notify' --preview {1}" in joined
    assert "ctrl-x:execute-silent('/tmp/my scripts/tmux-notify' --delete-ids {+1})+reload('/tmp/my scripts/tmux-notify' --list-history)" in joined
    assert "alt-d:execute-silent('/tmp/my scripts/tmux-notify' --delete-archived)+reload('/tmp/my scripts/tmux-notify' --list-history)" in joined

    # Non-executable ~/bin/fzf falls back to shutil.which
    os.chmod(home_fzf, 0o644)
    monkeypatch.setattr("tmux_notify.history.shutil.which", lambda name: "/usr/bin/fzf")
    cmd2 = build_fzf_command(cfg, "/usr/local/bin/tmux-notify")
    assert cmd2[0] == "/usr/bin/fzf"


def test_run_history_browser_jumps_to_selected_pane_and_handles_multiselect(
    tmp_path, monkeypatch
):
    cfg = _make_cfg(tmp_path)
    store = NotificationStore(cfg.db_path, cfg.retention)
    now = time.time()
    n1 = store.insert("First", "Body 1", source_pane="%11", source_session="work", now=now - 10.0)
    n2 = store.insert("Second", "Body 2", source_pane="%22", source_session="dev", now=now)

    tmux_ctl = MagicMock()
    tmux_ctl.jump_to_pane.return_value = True

    seen_calls: list[tuple[list[str], str | None]] = []

    def fake_run(cmd, **kwargs):
        seen_calls.append((cmd, kwargs.get("input")))
        return subprocess.CompletedProcess(
            cmd,
            0,
            stdout=f"{n2.id}\t2023-11-14\t● UNREAD\tSecond\n{n1.id}\t2023-11-14\t● UNREAD\tFirst\n",
            stderr="",
        )

    monkeypatch.setattr("tmux_notify.history.subprocess.run", fake_run)
    rc = run_history_browser(store, cfg, tmux_ctl, "/usr/bin/tmux-notify")

    assert rc == 0
    assert len(seen_calls) == 1
    fed_input = seen_calls[0][1] or ""
    lines = fed_input.splitlines()
    assert len(lines) == 2
    assert lines[0].startswith(f"{n2.id}\t")
    assert lines[1].startswith(f"{n1.id}\t")
    tmux_ctl.jump_to_pane.assert_called_once_with("%22")


def test_run_history_browser_handles_abort_no_pane_and_errors(tmp_path, monkeypatch):
    cfg = _make_cfg(tmp_path)
    store = NotificationStore(cfg.db_path, cfg.retention)
    n_nopane = store.insert("NoPane", "Body", source_pane=None, now=time.time())

    tmux_ctl = MagicMock()

    # 1. User aborts with Ctrl-G / Esc (returncode 130)
    monkeypatch.setattr(
        "tmux_notify.history.subprocess.run",
        lambda cmd, **kw: subprocess.CompletedProcess(cmd, 130, stdout="", stderr=""),
    )
    assert run_history_browser(store, cfg, tmux_ctl, "tmux-notify") == 0
    tmux_ctl.jump_to_pane.assert_not_called()

    # 2. Selected item has no source_pane
    monkeypatch.setattr(
        "tmux_notify.history.subprocess.run",
        lambda cmd, **kw: subprocess.CompletedProcess(
            cmd, 0, stdout=f"{n_nopane.id}\t2023-11-14\t● UNREAD\tNoPane\n", stderr=""
        ),
    )
    assert run_history_browser(store, cfg, tmux_ctl, "tmux-notify") == 0
    tmux_ctl.jump_to_pane.assert_not_called()

    # 3. fzf returns error code 2
    monkeypatch.setattr(
        "tmux_notify.history.subprocess.run",
        lambda cmd, **kw: subprocess.CompletedProcess(cmd, 2, stdout="", stderr="error"),
    )
    assert run_history_browser(store, cfg, tmux_ctl, "tmux-notify") == 2

    # 4. fzf binary missing (OSError)
    def raise_missing(*args, **kwargs):
        raise FileNotFoundError("fzf not found")

    monkeypatch.setattr("tmux_notify.history.subprocess.run", raise_missing)
    assert run_history_browser(store, cfg, tmux_ctl, "tmux-notify") == 1


def test_history_line_and_preview_highlight_urgent_and_tags():
    urgent_notif = Notification(
        11,
        1700000000.0,
        "Approval Gate",
        "Need your decision",
        "%4",
        "work",
        False,
        False,
        None,
        None,
        ("urgent", "ops"),
    )
    line = format_history_line(urgent_notif)
    parts = line.split("\t")
    assert len(parts) == 4
    assert "[URGENT]" in _strip_ansi(parts[3])
    assert "\x1b[1;97;41m[URGENT]\x1b[0m" in parts[3]

    preview = render_preview(urgent_notif, width=60)
    plain = _strip_ansi(preview)
    assert "Tags:" in plain
    assert "[URGENT]" in plain
    assert "[ops]" in plain


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_history_line_and_preview_surface_summary_when_present():
    notif = Notification(
        12,
        1700000000.0,
        "Jetski Run Completed",
        "Workspace [ws]: Agent finished in 84s",
        "%5",
        "default",
        False,
        False,
        None,
        None,
        (),
        "Notification filter: passed 251 tests, ready to commit.",
    )
    line = format_history_line(notif)
    parts = line.split("\t")
    assert len(parts) == 4
    assert "Notification filter: passed 251 tests" in _strip_ansi(parts[3])

    preview = render_preview(notif, width=70)
    plain = _strip_ansi(preview)
    assert "Summary:" in plain
    assert "Notification filter: passed 251 tests" in plain
