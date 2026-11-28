from __future__ import annotations

from dataclasses import dataclass
import os
from pathlib import Path
import shlex
import signal
import subprocess
import sys
import time

import pytest

from tmux_notify import tmux_ctl
from tmux_notify.config import NotifyConfig, load_config
from tmux_notify.tmux_ctl import (
    TmuxController,
    ViewerUIState,
    is_floating_supported,
)


@dataclass
class FakeResult:
    returncode: int = 0
    stdout: str = ""
    stderr: str = ""


def _make_cfg(tmp_path: Path, toml_body: str = "") -> NotifyConfig:
    cfg_path = tmp_path / "config.toml"
    if toml_body:
        cfg_path.write_text(toml_body, encoding="utf-8")
    return load_config(
        path=cfg_path,
        env={
            "HOME": str(tmp_path),
            "TMUX_NOTIFY_RUNTIME_DIR": str(tmp_path / "runtime"),
            "TMUX_NOTIFY_DB": str(tmp_path / "notifications.db"),
        },
    )


class RecordingTmuxRunner:
    """Deterministic fake tmux runner simulating tmux 3.8+ or <3.8 behavior."""

    def __init__(
        self,
        *,
        version: str = "3.8",
        client_size: tuple[int, int] = (160, 45),
        active_window: str = "@1",
        panes: list[tuple[str, str, bool, bool, str]] | None = None,
        options: dict[str, str] | None = None,
        next_pane_ids: list[str] | None = None,
        pane_geometry: tuple[int, int, int, int] = (105, 1, 54, 8),
        fail_all: bool = False,
    ) -> None:
        self.version = version
        self.client_size = client_size
        self.active_window = active_window
        self.panes: list[tuple[str, str, bool, bool, str]] = list(
            panes if panes is not None else [("%0", active_window, True, True, "")]
        )
        self.options: dict[str, str] = dict(options or {})
        self.next_pane_ids = list(next_pane_ids if next_pane_ids is not None else ["%9", "%12"])
        self.pane_geometry = pane_geometry
        self.fail_all = fail_all
        self.calls: list[list[str]] = []

    def __call__(self, cmd: list[str]) -> FakeResult:
        self.calls.append(list(cmd))
        if self.fail_all:
            return FakeResult(returncode=1, stdout="", stderr="no server running")

        args = cmd[1:]  # strip tmux binary
        if not args:
            return FakeResult(returncode=1)

        sub = args[0]
        if sub == "display-message":
            fmt = args[-1]
            if "#{version}" in fmt:
                return FakeResult(returncode=0, stdout=f"{self.version}\n")
            if "#{client_width}" in fmt:
                return FakeResult(
                    returncode=0,
                    stdout=f"{self.client_size[0]} {self.client_size[1]}\n",
                )
            if "#{window_id}" in fmt:
                return FakeResult(returncode=0, stdout=f"{self.active_window}\n")
            if "#{pane_left}" in fmt:
                l, t, w, h = self.pane_geometry
                return FakeResult(returncode=0, stdout=f"{l} {t} {w} {h}\n")
            return FakeResult(returncode=0, stdout="")

        if sub == "list-clients":
            return FakeResult(
                returncode=0,
                stdout=f"1000\t{self.active_window}\n",
            )

        if sub == "list-panes":
            fmt = args[-1]
            if fmt == "#{pane_id}":
                lines = [p[0] for p in self.panes]
                return FakeResult(returncode=0, stdout="\n".join(lines) + ("\n" if lines else ""))
            lines = [
                f"{pid}\t{wid}\t{'1' if pa else '0'}\t{'1' if wa else '0'}\t{nv}"
                for pid, wid, pa, wa, nv in self.panes
            ]
            return FakeResult(returncode=0, stdout="\n".join(lines) + ("\n" if lines else ""))

        if sub == "show-options":
            name = args[-1]
            return FakeResult(returncode=0, stdout=f"{self.options.get(name, '')}\n")

        if sub == "set-option":
            if "-gu" in args:
                name = args[-1]
                self.options.pop(name, None)
                return FakeResult(returncode=0)
            if "-p" in args and len(args) >= 5:
                target_pane = args[args.index("-t") + 1]
                opt_name = args[-2]
                opt_val = args[-1]
                if opt_name == "@notify_viewer":
                    self.panes = [
                        (pid, wid, pa, wa, opt_val if pid == target_pane else nv)
                        for pid, wid, pa, wa, nv in self.panes
                    ]
                return FakeResult(returncode=0)
            if "-g" in args and len(args) >= 4:
                self.options[args[-2]] = args[-1]
                return FakeResult(returncode=0)
            return FakeResult(returncode=0)

        if sub == "new-pane":
            existing_ids = {p[0] for p in self.panes}
            new_id = ""
            while self.next_pane_ids:
                cand = self.next_pane_ids.pop(0)
                if cand not in existing_ids:
                    new_id = cand
                    break
            if not new_id:
                idx = 10
                while f"%{idx}" in existing_ids:
                    idx += 1
                new_id = f"%{idx}"
            target_win = self.active_window
            if "-t" in args:
                target_win = args[args.index("-t") + 1]
            focused = "-d" not in args
            if focused:
                self.panes = [
                    (pid, wid, False if wid == target_win else pa, wa, nv)
                    for pid, wid, pa, wa, nv in self.panes
                ]
            self.panes.append((new_id, target_win, focused, target_win == self.active_window, ""))
            return FakeResult(returncode=0, stdout=f"{new_id}\n")

        if sub == "kill-pane":
            if "-t" in args:
                target = args[args.index("-t") + 1]
                self.panes = [p for p in self.panes if p[0] != target]
            return FakeResult(returncode=0)

        if sub == "select-pane":
            if "-t" in args:
                target = args[args.index("-t") + 1]
                if target not in {p[0] for p in self.panes}:
                    return FakeResult(returncode=1, stderr=f"can't find pane: {target}")
                target_win = next(p[1] for p in self.panes if p[0] == target)
                self.panes = [
                    (pid, wid, pid == target if wid == target_win else pa, wa, nv)
                    for pid, wid, pa, wa, nv in self.panes
                ]
            return FakeResult(returncode=0)

        if sub in {"move-pane", "resize-pane", "switch-client", "display-popup"}:
            return FakeResult(returncode=0)

        return FakeResult(returncode=0)


def test_is_floating_supported_matches_tmux_guard_truth_table() -> None:
    for v in (
        "3.8",
        "3.8a",
        "3.9",
        "3.10",
        "4.0",
        "10.0",
        "next-3.8",
        "next-3.9",
        "next-4.0",
        "master",
        "  3.8\n",
    ):
        assert is_floating_supported(v) is True, f"expected True for {v!r}"
    for v in (
        "2.9a",
        "3.0",
        "3.1",
        "3.2a",
        "3.6a",
        "3.7",
        "3.7a",
        "3.08",
        "next-3.7",
        "",
        "unknown",
    ):
        assert is_floating_supported(v) is False, f"expected False for {v!r}"


def test_open_or_signal_viewer_38_spawns_unfocused_above_zoom_and_reuses_existing(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    runner = RecordingTmuxRunner(version="3.8", client_size=(160, 45), active_window="@1")
    ctl = TmuxController(cfg, runner=runner)

    ctl.open_or_signal_viewer("/home/marcel/bin/tmux-notify")

    new_pane_calls = [c for c in runner.calls if len(c) > 1 and c[1] == "new-pane"]
    assert len(new_pane_calls) == 1
    np_cmd = new_pane_calls[0]
    assert "-d" in np_cmd
    assert "-A" in np_cmd
    assert "-P" in np_cmd
    assert "-F" in np_cmd and "#{pane_id}" in np_cmd
    assert "-x" in np_cmd and np_cmd[np_cmd.index("-x") + 1] == "56"
    assert "-y" in np_cmd and np_cmd[np_cmd.index("-y") + 1] == "10"
    assert "--viewer" in np_cmd[-1]
    assert "--popup-mode" not in np_cmd[-1]

    assert any(
        c[1:5] == ["move-pane", "-t", "%9", "-P"] and c[5] == "top-right"
        for c in runner.calls
    )
    assert ["tmux", "set-option", "-p", "-t", "%9", "@notify_viewer", "1"] in runner.calls
    assert runner.options.get("@notify_open") == "1"
    assert runner.options.get("@notify_viewer_pane") == "%9"
    assert ctl.get_viewer_pane_id() == "%9"
    assert ctl.find_viewer_pane(window_only=True) == ("%9", "@1", False)

    # Spawn a real viewer subprocess whose cmdline includes tmux_notify to verify reuse signals it
    proc = subprocess.Popen(
        [
            sys.executable,
            "-c",
            "import signal, time; got=[]; signal.signal(signal.SIGUSR1, lambda *a: got.append(1)); "
            "[time.sleep(0.02) for _ in range(150) if not got]; print('SIGUSR1' if got else 'TIMEOUT')",
            "tmux_notify_test_viewer",
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    try:
        pid_file = ctl.register_viewer_pid(proc.pid)
        assert pid_file.exists()
        time.sleep(0.15)  # allow child to install signal handler

        runner.calls.clear()
        ctl.open_or_signal_viewer("/home/marcel/bin/tmux-notify")

        assert [c for c in runner.calls if len(c) > 1 and c[1] == "new-pane"] == []
        out, _ = proc.communicate(timeout=3)
        assert out.strip() == "SIGUSR1"
    finally:
        if proc.poll() is None:
            proc.kill()
            proc.wait(timeout=2)
        ctl.unregister_viewer_pid(proc.pid)


def test_open_or_signal_viewer_respects_steal_focus_and_session(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path, "[behavior]\nsteal_focus = true\n")
    runner = RecordingTmuxRunner(version="3.8", client_size=(160, 45), active_window="@1")
    ctl = TmuxController(cfg, runner=runner)

    ctl.open_or_signal_viewer("/home/marcel/bin/tmux notify", session="work")

    new_pane_calls = [c for c in runner.calls if len(c) > 1 and c[1] == "new-pane"]
    assert len(new_pane_calls) == 1
    np_cmd = new_pane_calls[0]
    assert "-d" not in np_cmd
    assert "-A" in np_cmd
    assert shlex.join(["/home/marcel/bin/tmux notify", "--viewer"]) == np_cmd[-1]


def test_open_or_signal_viewer_pre38_uses_display_popup_popup_mode(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    runner = RecordingTmuxRunner(version="3.6a", client_size=(120, 40), active_window="@1")
    ctl = TmuxController(cfg, runner=runner)

    assert ctl.supports_floating() is False
    ctl.open_or_signal_viewer("/home/marcel/bin/tmux-notify")

    popup_calls = [c for c in runner.calls if len(c) > 1 and c[1] == "display-popup"]
    assert len(popup_calls) == 1
    pc = popup_calls[0]
    assert "-E" in pc
    assert "-w" in pc and pc[pc.index("-w") + 1] == "56"
    assert "-h" in pc and pc[pc.index("-h") + 1] == "10"
    assert "--viewer" in pc[-1] and "--popup-mode" in pc[-1]
    assert [c for c in runner.calls if len(c) > 1 and c[1] == "new-pane"] == []

    # When a live viewer PID is already running under <3.8, signal it instead of spawning another popup.
    proc = subprocess.Popen(
        [
            sys.executable,
            "-c",
            "import signal, time; got=[]; signal.signal(signal.SIGUSR1, lambda *a: got.append(1)); "
            "[time.sleep(0.02) for _ in range(150) if not got]; print('SIGUSR1' if got else 'TIMEOUT')",
            "tmux_notify_popup_viewer",
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    try:
        ctl.register_viewer_pid(proc.pid)
        time.sleep(0.15)
        runner.calls.clear()
        ctl.open_or_signal_viewer("/home/marcel/bin/tmux-notify")
        assert [c for c in runner.calls if len(c) > 1 and c[1] == "display-popup"] == []
        out, _ = proc.communicate(timeout=3)
        assert out.strip() == "SIGUSR1"
    finally:
        if proc.poll() is None:
            proc.kill()
            proc.wait(timeout=2)
        ctl.unregister_viewer_pid(proc.pid)

    # Pre-3.8 toggle_viewer opens popup viewer when active, popup history when empty
    runner.calls.clear()
    ctl.toggle_viewer("/home/marcel/bin/tmux-notify", has_active=True)
    pop_viewer = [c for c in runner.calls if len(c) > 1 and c[1] == "display-popup"]
    assert len(pop_viewer) == 1 and "--viewer" in pop_viewer[0][-1] and "--popup-mode" in pop_viewer[0][-1]

    runner.calls.clear()
    ctl.toggle_viewer("/home/marcel/bin/tmux-notify", has_active=False)
    pop_hist = [c for c in runner.calls if len(c) > 1 and c[1] == "display-popup"]
    assert len(pop_hist) == 1 and "--history" in pop_hist[0][-1]


def test_no_tmux_server_or_dead_pane_handled_gracefully(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    runner = RecordingTmuxRunner(fail_all=True)
    ctl = TmuxController(cfg, runner=runner)

    assert ctl.is_server_running() is False
    assert ctl.server_version() == ""
    assert ctl.supports_floating() is False
    assert ctl.get_option("@notify_open") == ""
    assert ctl.get_viewer_pane_id() is None
    assert ctl.get_client_size() == (80, 24)
    assert ctl.find_viewer_pane() is None
    ctl.sync_unread_badge(5)
    ctl.set_viewer_open(True, "%9")
    ctl.open_or_signal_viewer("/home/marcel/bin/tmux-notify")
    ctl.toggle_viewer("/home/marcel/bin/tmux-notify", has_active=True)
    assert ctl.follow_active_window("/home/marcel/bin/tmux-notify") is False
    assert ctl.resize_viewer_pane("%9", expanded=True) is None
    assert ctl.jump_to_pane("%999") is False
    ctl.open_history_pane("/home/marcel/bin/tmux-notify")

    # Missing tmux binary (OSError) must also never raise
    ctl_missing = TmuxController(cfg, tmux_bin="/nonexistent/tmux_binary_missing")
    assert ctl_missing.is_server_running() is False
    assert ctl_missing.jump_to_pane("%1") is False

    # Running server, but target pane %999 does not exist
    live_runner = RecordingTmuxRunner(panes=[("%0", "@1", True, True, "")])
    live_ctl = TmuxController(cfg, runner=live_runner)
    assert live_ctl.jump_to_pane("%999") is False
    assert not any(c[1] in {"switch-client", "select-pane"} for c in live_runner.calls)

    # Existing pane %0 succeeds
    assert live_ctl.jump_to_pane("%0") is True
    assert ["tmux", "switch-client", "-t", "%0"] in live_runner.calls
    assert ["tmux", "select-pane", "-t", "%0"] in live_runner.calls


def test_signal_live_viewers_ignores_stale_and_non_viewer_pids(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    cfg = _make_cfg(tmp_path)
    ctl = TmuxController(cfg, runner=RecordingTmuxRunner())

    viewers_dir = cfg.runtime_dir / "viewers"
    viewers_dir.mkdir(parents=True, mode=0o700)
    (viewers_dir / "999999").write_text("999999\n", encoding="utf-8")
    (viewers_dir / "1").write_text("1\n", encoding="utf-8")
    (viewers_dir / "not-a-pid").write_text("bad\n", encoding="utf-8")

    killed_pids: list[tuple[int, int]] = []
    real_kill = os.kill

    def spy_kill(pid: int, sig: int) -> None:
        killed_pids.append((pid, sig))
        real_kill(pid, sig)

    monkeypatch.setattr(os, "kill", spy_kill)

    assert ctl.signal_live_viewers() == 0
    assert killed_pids == []
    assert not (viewers_dir / "999999").exists()
    assert not (viewers_dir / "1").exists()
    assert not (viewers_dir / "not-a-pid").exists()

    # Live unrelated child process whose cmdline lacks tmux_notify must NOT be signaled
    unrelated = subprocess.Popen(
        [sys.executable, "-c", "import time; time.sleep(5)", "unrelated_worker"],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        (viewers_dir / str(unrelated.pid)).write_text(f"{unrelated.pid}\n", encoding="utf-8")
        assert ctl.signal_live_viewers() == 0
        assert killed_pids == []
        assert not (viewers_dir / str(unrelated.pid)).exists()
        assert unrelated.poll() is None
    finally:
        unrelated.kill()
        unrelated.wait(timeout=2)

    # Permissions check on runtime_dir/viewers via register_viewer_pid
    reg = ctl.register_viewer_pid(123456)
    assert reg == viewers_dir / "123456"
    assert reg.exists()
    assert (viewers_dir.stat().st_mode & 0o777) == 0o700
    ctl.unregister_viewer_pid(123456)
    assert not reg.exists()


def test_signal_live_viewers_without_proc_verifies_pids_via_ps(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # macOS has no /proc: live viewer PIDs are verified with `ps -o command=`.
    monkeypatch.setattr(tmux_ctl, "_PROC_ROOT", tmp_path / "no_proc")
    cfg = _make_cfg(tmp_path)
    ctl = TmuxController(cfg, runner=RecordingTmuxRunner())
    viewers_dir = cfg.runtime_dir / "viewers"
    viewers_dir.mkdir(parents=True, mode=0o700)
    (viewers_dir / "999999").write_text("999999\n", encoding="utf-8")

    viewer = subprocess.Popen(
        [
            sys.executable,
            "-c",
            "import signal, time; got=[]; signal.signal(signal.SIGUSR1, lambda *a: got.append(1)); "
            "[time.sleep(0.02) for _ in range(150) if not got]; print('SIGUSR1' if got else 'TIMEOUT')",
            "tmux_notify_ps_viewer",
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    unrelated = subprocess.Popen(
        [sys.executable, "-c", "import time; time.sleep(5)", "unrelated_worker"],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        ctl.register_viewer_pid(viewer.pid)
        (viewers_dir / str(unrelated.pid)).write_text(f"{unrelated.pid}\n", encoding="utf-8")
        time.sleep(0.15)  # allow child to install signal handler

        assert ctl.signal_live_viewers() == 1
        out, _ = viewer.communicate(timeout=3)
        assert out.strip() == "SIGUSR1"
        assert not (viewers_dir / "999999").exists()
        assert not (viewers_dir / str(unrelated.pid)).exists()
        assert unrelated.poll() is None
    finally:
        for proc in (viewer, unrelated):
            if proc.poll() is None:
                proc.kill()
                proc.wait(timeout=2)
        ctl.unregister_viewer_pid(viewer.pid)


def test_toggle_and_follow_decisions(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    self_bin = "/home/marcel/bin/tmux-notify"

    # 1. toggle_viewer: live on active window & focused -> kills pane, sets @notify_open 0
    r_focused = RecordingTmuxRunner(
        active_window="@1",
        panes=[("%0", "@1", False, True, ""), ("%9", "@1", True, True, "1")],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
    )
    TmuxController(cfg, runner=r_focused).toggle_viewer(self_bin, has_active=True)
    assert ["tmux", "kill-pane", "-t", "%9"] in r_focused.calls
    assert r_focused.options.get("@notify_open") == "0"
    assert "@notify_viewer_pane" not in r_focused.options

    # 2. toggle_viewer: live on active window & unfocused -> select-pane -t %9
    r_unfocused = RecordingTmuxRunner(
        active_window="@1",
        panes=[("%0", "@1", True, True, ""), ("%9", "@1", False, True, "1")],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
    )
    TmuxController(cfg, runner=r_unfocused).toggle_viewer(self_bin, has_active=True)
    assert ["tmux", "select-pane", "-t", "%9"] in r_unfocused.calls
    assert not any(c[1] == "kill-pane" for c in r_unfocused.calls)

    # 3. toggle_viewer: not open & has_active=False -> opens history pane
    r_hist = RecordingTmuxRunner(active_window="@1", panes=[("%0", "@1", True, True, "")])
    TmuxController(cfg, runner=r_hist).toggle_viewer(self_bin, has_active=False)
    np_hist = [c for c in r_hist.calls if len(c) > 1 and c[1] == "new-pane"]
    assert len(np_hist) == 1
    assert "--history" in np_hist[0][-1]
    assert "-d" not in np_hist[0]
    assert any(c[1:5] == ["move-pane", "-t", "%9", "-P"] and c[5] == "centre" for c in r_hist.calls)

    # 4. toggle_viewer: not open & has_active=True -> opens viewer focused
    r_open = RecordingTmuxRunner(active_window="@1", panes=[("%0", "@1", True, True, "")])
    TmuxController(cfg, runner=r_open).toggle_viewer(self_bin, has_active=True)
    np_open = [c for c in r_open.calls if len(c) > 1 and c[1] == "new-pane"]
    assert len(np_open) == 1
    assert "--viewer" in np_open[0][-1]
    assert "-d" not in np_open[0]

    # 5. toggle_viewer: live on another window @1 while active is @2 -> follows & focuses
    r_other_win = RecordingTmuxRunner(
        active_window="@2",
        panes=[
            ("%0", "@1", True, False, ""),
            ("%9", "@1", False, False, "1"),
            ("%1", "@2", True, True, ""),
        ],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
        next_pane_ids=["%12"],
    )
    TmuxController(cfg, runner=r_other_win).toggle_viewer(self_bin, has_active=True)
    np_follow_focus = [c for c in r_other_win.calls if len(c) > 1 and c[1] == "new-pane"]
    assert len(np_follow_focus) == 1
    assert "-d" not in np_follow_focus[0]
    assert "-t" in np_follow_focus[0] and np_follow_focus[0][np_follow_focus[0].index("-t") + 1] == "@2"
    assert ["tmux", "kill-pane", "-t", "%9"] in r_other_win.calls
    assert r_other_win.options.get("@notify_viewer_pane") == "%12"

    # 6. follow_active_window: @notify_open != "1" -> returns False with zero new-pane calls
    r_closed = RecordingTmuxRunner(
        active_window="@2",
        panes=[("%0", "@1", True, False, ""), ("%9", "@1", False, False, "1")],
        options={"@notify_open": "0"},
    )
    assert TmuxController(cfg, runner=r_closed).follow_active_window(self_bin) is False
    assert not any(c[1] == "new-pane" for c in r_closed.calls)

    # 7. follow_active_window: viewer on @1, active window @2 -> spawns -d -A on @2 BEFORE killing %9
    r_follow = RecordingTmuxRunner(
        active_window="@2",
        panes=[
            ("%0", "@1", True, False, ""),
            ("%9", "@1", False, False, "1"),
            ("%1", "@2", True, True, ""),
        ],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
        next_pane_ids=["%12"],
    )
    ctl_follow = TmuxController(cfg, runner=r_follow)
    assert ctl_follow.follow_active_window(self_bin) is True
    idx_set_new = next(
        i
        for i, c in enumerate(r_follow.calls)
        if c == ["tmux", "set-option", "-g", "@notify_viewer_pane", "%12"]
    )
    idx_kill_old = next(
        i for i, c in enumerate(r_follow.calls) if c == ["tmux", "kill-pane", "-t", "%9"]
    )
    assert idx_set_new < idx_kill_old
    np_follow = [c for c in r_follow.calls if len(c) > 1 and c[1] == "new-pane"]
    assert len(np_follow) == 1
    assert "-d" in np_follow[0] and "-A" in np_follow[0]
    assert np_follow[0][np_follow[0].index("-t") + 1] == "@2"
    assert r_follow.options.get("@notify_open") == "1"
    assert r_follow.options.get("@notify_viewer_pane") == "%12"


def test_follow_active_window_preserves_expanded_geometry_and_respects_config(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    self_bin = "/home/marcel/bin/tmux-notify"
    r_follow = RecordingTmuxRunner(
        client_size=(160, 45),
        active_window="@2",
        panes=[("%9", "@1", False, False, "1"), ("%1", "@2", True, True, "")],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
        next_pane_ids=["%15"],
    )
    ctl = TmuxController(cfg, runner=r_follow)
    ctl.save_ui_state(
        ViewerUIState(
            selected_id=7,
            paging=True,
            window_expanded=True,
            saved_geometry=(104, 0, 56, 10),
        )
    )
    assert ctl.follow_active_window(self_bin) is True
    np_call = next(c for c in r_follow.calls if len(c) > 1 and c[1] == "new-pane")
    assert np_call[np_call.index("-x") + 1] == "128"
    assert np_call[np_call.index("-y") + 1] == "36"
    assert any(c[1:6] == ["move-pane", "-t", "%15", "-P", "centre"] for c in r_follow.calls)

    # follow_window = false -> no-op
    cfg_no_follow = _make_cfg(tmp_path, "[behavior]\nfollow_window = false\n")
    r_disabled = RecordingTmuxRunner(
        active_window="@2",
        panes=[("%9", "@1", False, False, "1")],
        options={"@notify_open": "1"},
    )
    assert TmuxController(cfg_no_follow, runner=r_disabled).follow_active_window(self_bin) is False
    assert r_disabled.calls == []


def test_resize_viewer_pane_expand_collapse_and_border_accounting(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    runner = RecordingTmuxRunner(client_size=(160, 45), pane_geometry=(105, 1, 54, 8))
    ctl = TmuxController(cfg, runner=runner)

    saved = ctl.resize_viewer_pane("%9", expanded=True)
    # Inner (105, 1, 54, 8) -> outer border box (104, 0, 56, 10)
    assert saved == (104, 0, 56, 10)
    assert ["tmux", "resize-pane", "-t", "%9", "-x", "128", "-y", "36"] in runner.calls
    assert ["tmux", "move-pane", "-t", "%9", "-P", "centre"] in runner.calls

    runner.calls.clear()
    collapsed = ctl.resize_viewer_pane("%9", expanded=False, saved_geometry=saved)
    assert collapsed is None
    assert ["tmux", "resize-pane", "-t", "%9", "-x", "56", "-y", "10"] in runner.calls
    assert ["tmux", "move-pane", "-t", "%9", "-X", "104", "-Y", "0"] in runner.calls

    # Collapse without saved geometry falls back to compact size + configured position
    runner.calls.clear()
    ctl.resize_viewer_pane("%9", expanded=False, saved_geometry=None)
    assert ["tmux", "resize-pane", "-t", "%9", "-x", "56", "-y", "10"] in runner.calls
    assert ["tmux", "move-pane", "-t", "%9", "-P", "top-right"] in runner.calls


def test_sync_unread_badge_and_ui_state_roundtrip(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    runner = RecordingTmuxRunner()
    ctl = TmuxController(cfg, runner=runner)

    ctl.sync_unread_badge(4)
    assert runner.options.get("@notify_unread") == "4"
    ctl.sync_unread_badge(-3)
    assert runner.options.get("@notify_unread") == "0"

    cfg_no_badge = _make_cfg(tmp_path, "[behavior]\nshow_status_badge = false\n")
    runner2 = RecordingTmuxRunner()
    TmuxController(cfg_no_badge, runner=runner2).sync_unread_badge(5)
    assert runner2.calls == []

    # UI state round-trip
    assert ctl.load_ui_state() is None
    state = ViewerUIState(
        selected_id=42,
        paging=True,
        window_expanded=True,
        saved_geometry=(104, 0, 56, 10),
    )
    ctl.save_ui_state(state)
    loaded = ctl.load_ui_state()
    assert loaded == state
    assert (cfg.runtime_dir.stat().st_mode & 0o777) == 0o700

    # Corrupt JSON returns None cleanly
    (cfg.runtime_dir / "viewer_state.json").write_text("{corrupt", encoding="utf-8")
    assert ctl.load_ui_state() is None

    ctl.clear_ui_state()
    assert ctl.load_ui_state() is None


def test_follow_edge_cases_client_size_fallbacks_and_resize_clamping(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    self_bin = "/home/marcel/bin/tmux-notify"

    # follow_active_window: already on active window -> False, zero new-pane
    r_same = RecordingTmuxRunner(
        active_window="@1",
        panes=[("%9", "@1", False, True, "1")],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
    )
    assert TmuxController(cfg, runner=r_same).follow_active_window(self_bin) is False
    assert not any(c[1] == "new-pane" for c in r_same.calls)

    # follow_active_window: @notify_open == "1" but viewer pane vanished -> clears stale state
    r_stale = RecordingTmuxRunner(
        active_window="@2",
        panes=[("%0", "@2", True, True, "")],
        options={"@notify_open": "1", "@notify_viewer_pane": "%9"},
    )
    ctl_stale = TmuxController(cfg, runner=r_stale)
    ctl_stale.save_ui_state(ViewerUIState(selected_id=3))
    assert ctl_stale.follow_active_window(self_bin) is False
    assert r_stale.options.get("@notify_open") == "0"
    assert "@notify_viewer_pane" not in r_stale.options
    assert ctl_stale.load_ui_state() is None

    # get_client_size: detached client_width empty -> falls back to list-clients / window_width
    def detached_runner(cmd: list[str]) -> FakeResult:
        fmt = cmd[-1]
        if "#{client_width}" in fmt and cmd[1] == "display-message":
            return FakeResult(returncode=0, stdout=" \n")
        if cmd[1] == "list-clients":
            return FakeResult(returncode=0, stdout="100\t120\t30\n500\t180\t50\n")
        if "#{window_width}" in fmt:
            return FakeResult(returncode=0, stdout="100 32\n")
        return FakeResult(returncode=0, stdout="")

    assert TmuxController(cfg, runner=detached_runner).get_client_size() == (180, 50)
    assert TmuxController(cfg, runner=detached_runner).get_client_size(session="s1") == (100, 32)

    # resize_viewer_pane clamps saved_geometry when terminal shrunk and ignores empty pane_id
    r_small = RecordingTmuxRunner(client_size=(40, 15))
    ctl_small = TmuxController(cfg, runner=r_small)
    assert ctl_small.resize_viewer_pane("", expanded=True, saved_geometry=(1, 2, 3, 4)) == (1, 2, 3, 4)
    ctl_small.resize_viewer_pane("%9", expanded=False, saved_geometry=(104, 10, 56, 10))
    assert ["tmux", "resize-pane", "-t", "%9", "-x", "40", "-y", "10"] in r_small.calls
    assert ["tmux", "move-pane", "-t", "%9", "-X", "0", "-Y", "5"] in r_small.calls
