"""Tmux version detection, floating-pane/popup orchestration, follow, and PID signaling."""

from __future__ import annotations

from collections.abc import Callable, Sequence
from dataclasses import dataclass
import json
import os
from pathlib import Path
import re
import shlex
import signal
import subprocess
import tempfile
from typing import Any

from tmux_notify._compat import DATACLASS_SLOTS
from tmux_notify.config import NotifyConfig, resolve_dimension
from tmux_notify.transcript import is_valid_conversation_id

# Exact parity with .tmux.conf 3.8+ %if version guard.
_FLOATING_VERSION_RE = re.compile(
    r"^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master)"
)
_TMUX_ID_RE = re.compile(r"^[$@%]\d+$")

_TMUX_TIMEOUT_SEC = 3.0
_PS_TIMEOUT_SEC = 2.0
_DEFAULT_CLIENT_SIZE = (80, 24)
_VIEWER_CMDLINE_MARKER = b"tmux_notify"
_PROC_ROOT = Path("/proc")


def is_floating_supported(version_str: str) -> bool:
    """Return True iff *version_str* supports tmux 3.8+ floating panes."""
    return bool(_FLOATING_VERSION_RE.match(version_str.strip()))


def _read_pid_cmdline(pid: int) -> bytes | None:
    """Return *pid*'s command line, or None when no such process is running.

    Reads /proc/<pid>/cmdline (NUL-separated argv) where /proc exists. macOS has
    no /proc, so it asks `ps -ww -o command= -p <pid>` instead (space-separated
    argv with unlimited width, which the viewer marker substring check accepts
    all the same).
    """
    if _PROC_ROOT.is_dir():
        try:
            return (_PROC_ROOT / str(pid) / "cmdline").read_bytes()
        except OSError:
            return None
    try:
        proc = subprocess.run(
            ["ps", "-ww", "-o", "command=", "-p", str(pid)],
            capture_output=True,
            timeout=_PS_TIMEOUT_SEC,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    cmdline = proc.stdout.strip()
    return cmdline if proc.returncode == 0 and cmdline else None


def _pids_on_tty(pane_tty: str, fallback_pid: int) -> list[int]:
    """Return PIDs attached to *pane_tty*, falling back to *fallback_pid*."""
    pids: list[int] = []
    if pane_tty:
        tty_arg = pane_tty.removeprefix("/dev/")
        try:
            proc = subprocess.run(
                ["ps", "-t", tty_arg, "-o", "pid="],
                capture_output=True,
                text=True,
                timeout=_PS_TIMEOUT_SEC,
                check=False,
            )
            if proc.returncode == 0:
                pids = [
                    int(tok)
                    for tok in proc.stdout.split()
                    if tok.strip().isdigit()
                ]
        except (OSError, subprocess.SubprocessError):
            pids = []
    if not pids and fallback_pid > 0:
        pids = [fallback_pid]
    return pids


def _pid_matches_conversation(pid: int, conversation_id: str) -> bool:
    """Return True if *pid* holds a presence lock or CLI flag for *conversation_id*."""
    lock_suffix = f"presence/{conversation_id}.lock"
    if _PROC_ROOT.is_dir():
        fd_dir = _PROC_ROOT / str(pid) / "fd"
        try:
            for entry in fd_dir.iterdir():
                try:
                    target = os.readlink(entry)
                except OSError:
                    continue
                if target.endswith(lock_suffix) or lock_suffix in target:
                    return True
        except OSError:
            pass
    else:
        try:
            proc = subprocess.run(
                ["lsof", "-n", "-P", "-p", str(pid), "-Fn"],
                capture_output=True,
                text=True,
                timeout=_PS_TIMEOUT_SEC,
                check=False,
            )
            if proc.returncode == 0 and lock_suffix in proc.stdout:
                return True
        except (OSError, subprocess.SubprocessError):
            pass

    cmdline_bytes = _read_pid_cmdline(pid)
    if not cmdline_bytes:
        return False
    cmdline_text = cmdline_bytes.replace(b"\x00", b" ").decode("utf-8", errors="replace")
    return (
        f"--conversation={conversation_id}" in cmdline_text
        or f"--conversation {conversation_id}" in cmdline_text
    )


@dataclass(**DATACLASS_SLOTS)
class ViewerUIState:
    """Transient viewer UI state preserved across window-follow transitions."""

    selected_id: int | None = None
    paging: bool = False
    window_expanded: bool = False
    saved_geometry: tuple[int, int, int, int] | None = None


@dataclass(frozen=True, **DATACLASS_SLOTS)
class PaneOrigin:
    """Resolved tmux session, window, and pane coordinates for an origin target."""

    session: str | None = None
    window_id: str | None = None
    window_name: str | None = None
    pane_id: str | None = None


@dataclass(frozen=True, **DATACLASS_SLOTS)
class _CmdResult:
    returncode: int
    stdout: str = ""
    stderr: str = ""


def _normalize_result(raw: Any) -> _CmdResult:
    if isinstance(raw, tuple):
        rc = int(raw[0]) if len(raw) > 0 else 1
        out = str(raw[1]) if len(raw) > 1 and raw[1] is not None else ""
        err = str(raw[2]) if len(raw) > 2 and raw[2] is not None else ""
        return _CmdResult(rc, out, err)
    return _CmdResult(
        returncode=int(getattr(raw, "returncode", 1)),
        stdout=str(getattr(raw, "stdout", "") or ""),
        stderr=str(getattr(raw, "stderr", "") or ""),
    )


def _ensure_private_dir(path: Path) -> Path:
    existed = path.exists()
    path.mkdir(parents=True, exist_ok=True, mode=0o700)
    if not existed or (path.stat().st_mode & 0o777) != 0o700:
        os.chmod(path, 0o700)
    return path


def _parse_int_tokens(text: str, count: int) -> tuple[int, ...] | None:
    parts = text.strip().split()
    if len(parts) < count:
        return None
    try:
        return tuple(int(parts[i]) for i in range(count))
    except ValueError:
        return None


def _is_strict_int(val: object) -> bool:
    return isinstance(val, int) and not isinstance(val, bool)


def _format_exact_session_target(target: str) -> str:
    """Format a plain tmux session name as an exact ``=name:`` target.

    Preserves tmux IDs (``$0``, ``@1``, ``%2``) and already-qualified targets
    containing ``:``; ensures ``=name`` targets carry a trailing ``:`` as
    required by tmux ``display-message`` and ``set-option``.
    """
    if not target or _TMUX_ID_RE.match(target) or ":" in target:
        return target
    if target.startswith("="):
        return f"{target}:"
    return f"={target}:"


class TmuxController:
    """Orchestrates tmux 3.8+ floating panes, <3.8 popups, badges, and viewer signals."""

    def __init__(
        self,
        cfg: NotifyConfig,
        tmux_bin: str = "tmux",
        runner: Callable[[list[str]], Any] | None = None,
    ) -> None:
        self.cfg = cfg
        self.tmux_bin = tmux_bin
        self._runner = runner

    def _run(self, args: Sequence[str]) -> _CmdResult:
        cmd = [self.tmux_bin, *args]
        try:
            if self._runner is not None:
                return _normalize_result(self._runner(cmd))
            proc = subprocess.run(
                cmd,
                capture_output=True,
                text=True,
                timeout=_TMUX_TIMEOUT_SEC,
                check=False,
            )
            return _normalize_result(proc)
        except (OSError, subprocess.SubprocessError) as exc:
            return _CmdResult(returncode=1, stdout="", stderr=str(exc))

    def _run_bg(self, args: Sequence[str]) -> None:
        """Launch a blocking tmux command (such as display-popup) without blocking CLI."""
        if self._runner is not None:
            self._run(args)
            return
        cmd = [self.tmux_bin, *args]
        try:
            subprocess.Popen(
                cmd,
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                start_new_session=True,
                close_fds=True,
            )
        except OSError:
            pass

    @property
    def _viewers_dir(self) -> Path:
        return self.cfg.runtime_dir / "viewers"

    @property
    def _ui_state_path(self) -> Path:
        return self.cfg.runtime_dir / "viewer_state.json"

    def is_server_running(self) -> bool:
        """Return True when a tmux server is reachable."""
        return bool(self.server_version())

    def server_version(self) -> str:
        """Return tmux server version string, or empty string if unavailable."""
        res = self._run(["display-message", "-p", "#{version}"])
        if res.returncode != 0:
            return ""
        return res.stdout.strip()

    def supports_floating(self) -> bool:
        """Return True if the running tmux server supports 3.8+ floating panes."""
        return is_floating_supported(self.server_version())

    def get_option(self, name: str) -> str:
        """Read a global tmux user option via show-options -gqv, or '' if unset/unavailable."""
        res = self._run(["show-options", "-gqv", name])
        if res.returncode != 0:
            return ""
        return res.stdout.strip()

    def get_viewer_pane_id(self) -> str | None:
        """Return the tracked @notify_viewer_pane ID, or None if unset."""
        val = self.get_option("@notify_viewer_pane")
        return val or None

    def sync_unread_badge(self, count: int) -> None:
        """Sync unread notification count to tmux global option @notify_unread."""
        if not self.cfg.behavior.show_status_badge:
            return
        safe_count = max(0, int(count))
        self._run(["set-option", "-g", "@notify_unread", str(safe_count)])

    def sync_urgent_badge(self, count: int) -> None:
        """Sync unread urgent notification count to tmux global option @notify_urgent.

        Args:
            count: Number of active unread notifications tagged ``urgent``.

        Usage Example:
            >>> ctl.sync_urgent_badge(2)
        """
        if not self.cfg.behavior.show_status_badge:
            return
        safe_count = max(0, int(count))
        self._run(["set-option", "-g", "@notify_urgent", str(safe_count)])

    def get_pane_origin(
        self,
        pane_id: str | None = None,
        *,
        session: str | None = None,
    ) -> PaneOrigin | None:
        """Resolve originating tmux session/window/pane metadata for *pane_id* or *session*.

        Tries *pane_id* first when provided, falling back to *session* if
        *pane_id* is missing or no longer exists.

        Args:
            pane_id: Optional tmux pane ID (e.g. ``"%12"``). Takes precedence
                over *session* when supplied.
            session: Optional tmux session name fallback when no pane ID is known
                or *pane_id* cannot be resolved.

        Returns:
            ``PaneOrigin`` with resolved metadata, or ``None`` if neither target
            was given or tmux could not resolve it.

        Usage Example:
            >>> origin = ctl.get_pane_origin(pane_id="%12")
            >>> origin.session if origin else None
            'gtd'
        """
        targets: list[str] = []
        if pane_id:
            targets.append(pane_id)
        if session and session != pane_id:
            targets.append(session)
        if not targets:
            return None

        for target in targets:
            formatted_target = _format_exact_session_target(target)
            res = self._run(
                [
                    "display-message",
                    "-t",
                    formatted_target,
                    "-p",
                    "#{session_name}\t#{window_id}\t#{window_name}\t#{pane_id}",
                ]
            )
            if res.returncode != 0:
                continue
            parts = res.stdout.rstrip("\r\n").split("\t")
            if len(parts) < 4:
                continue
            resolved_session = parts[0].strip() or None
            resolved_window_id = parts[1].strip() or None
            resolved_window_name = parts[2].strip() or None
            resolved_pane_id = parts[3].strip() or None
            if any(
                (
                    resolved_session,
                    resolved_window_id,
                    resolved_window_name,
                    resolved_pane_id,
                )
            ):
                return PaneOrigin(
                    session=resolved_session,
                    window_id=resolved_window_id,
                    window_name=resolved_window_name,
                    pane_id=resolved_pane_id,
                )
        return None

    # Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
    def find_pane_by_conversation_id(
        self, conversation_id: str | None
    ) -> PaneOrigin | None:
        """Resolve the active tmux pane hosting *conversation_id*, if any.

        Inspects live panes via ``tmux list-panes -a`` and checks attached
        process file descriptors (``presence/<cid>.lock``) and command lines
        (``--conversation=<cid>``). Deduplicates grouped sessions by preferring
        the canonical non-hidden session.

        Args:
            conversation_id: Safe conversation identifier (validated before any
                tmux or process lookup).

        Returns:
            Resolved ``PaneOrigin`` for the hosting pane, or ``None`` if invalid
            or not hosted in any live tmux pane.

        Usage Example:
            >>> ctl.find_pane_by_conversation_id("../invalid") is None
            True
        """
        if not is_valid_conversation_id(conversation_id):
            return None
        assert conversation_id is not None

        res = self._run(
            [
                "list-panes",
                "-a",
                "-F",
                "#{session_name}\t#{session_group}\t#{window_id}\t#{window_name}\t#{pane_id}\t#{pane_tty}\t#{pane_pid}",
            ]
        )
        if res.returncode != 0 or not res.stdout.strip():
            return None

        # Deduplicate panes across grouped sessions, preferring visible canonical sessions.
        by_pane: dict[str, tuple[str, str, str, str, str, str, int]] = {}
        for line in res.stdout.splitlines():
            parts = line.rstrip("\r\n").split("\t")
            if len(parts) < 7:
                continue
            sess_name, sess_group, win_id, win_name, pane_id, pane_tty, pid_raw = (
                p.strip() for p in parts[:7]
            )
            if not pane_id:
                continue
            pane_pid = int(pid_raw) if pid_raw.isdigit() else 0
            cand = (sess_name, sess_group, win_id, win_name, pane_id, pane_tty, pane_pid)
            existing = by_pane.get(pane_id)
            if existing is None:
                by_pane[pane_id] = cand
                continue

            existing_hidden = self.is_hidden_session(existing[0], "")
            cand_hidden = self.is_hidden_session(sess_name, "")
            existing_canonical = bool(existing[1] and existing[0] == existing[1])
            cand_canonical = bool(sess_group and sess_name == sess_group)
            if (existing_hidden and not cand_hidden) or (
                existing_hidden == cand_hidden and cand_canonical and not existing_canonical
            ):
                by_pane[pane_id] = cand

        for sess_name, _, win_id, win_name, pane_id, pane_tty, pane_pid in by_pane.values():
            for pid in _pids_on_tty(pane_tty, pane_pid):
                if _pid_matches_conversation(pid, conversation_id):
                    return PaneOrigin(
                        session=sess_name or None,
                        window_id=win_id or None,
                        window_name=win_name or None,
                        pane_id=pane_id,
                    )
        return None

    def set_viewer_open(self, is_open: bool, pane_id: str | None = None) -> None:
        """Update @notify_open and @notify_viewer_pane tmux global options."""
        if is_open:
            self._run(["set-option", "-g", "@notify_open", "1"])
            if pane_id:
                self._run(["set-option", "-g", "@notify_viewer_pane", pane_id])
        else:
            self._run(["set-option", "-g", "@notify_open", "0"])
            self._run(["set-option", "-gu", "@notify_viewer_pane"])

    def register_viewer_pid(self, pid: int | None = None) -> Path:
        """Register a live viewer process PID under <runtime_dir>/viewers/<pid>."""
        actual_pid = os.getpid() if pid is None else int(pid)
        _ensure_private_dir(self.cfg.runtime_dir)
        viewers_dir = _ensure_private_dir(self._viewers_dir)
        pid_path = viewers_dir / str(actual_pid)
        pid_path.write_text(f"{actual_pid}\n", encoding="utf-8")
        return pid_path

    def unregister_viewer_pid(self, pid: int | None = None) -> None:
        """Remove a viewer PID file on clean shutdown."""
        actual_pid = os.getpid() if pid is None else int(pid)
        (self._viewers_dir / str(actual_pid)).unlink(missing_ok=True)

    def signal_live_viewers(self) -> int:
        """Send SIGUSR1 to verified live tmux_notify viewer processes and prune stale files."""
        viewers_dir = self._viewers_dir
        if not viewers_dir.is_dir():
            return 0

        signaled = 0
        for entry in list(viewers_dir.iterdir()):
            try:
                pid = int(entry.name)
            except ValueError:
                entry.unlink(missing_ok=True)
                continue
            if pid <= 0:
                entry.unlink(missing_ok=True)
                continue

            cmdline = _read_pid_cmdline(pid)
            if cmdline is None:
                entry.unlink(missing_ok=True)
                continue

            if _VIEWER_CMDLINE_MARKER not in cmdline:
                entry.unlink(missing_ok=True)
                continue

            try:
                os.kill(pid, signal.SIGUSR1)
                signaled += 1
            except OSError:
                entry.unlink(missing_ok=True)
        return signaled

    def save_ui_state(self, state: ViewerUIState) -> None:
        """Persist transient viewer UI state atomically into runtime_dir."""
        rt_dir = _ensure_private_dir(self.cfg.runtime_dir)
        payload = {
            "selected_id": state.selected_id,
            "paging": bool(state.paging),
            "window_expanded": bool(state.window_expanded),
            "saved_geometry": (
                list(state.saved_geometry) if state.saved_geometry is not None else None
            ),
        }
        tmp_path: Path | None = None
        try:
            fd, tmp_name = tempfile.mkstemp(
                prefix=".viewer_state_", suffix=".tmp", dir=rt_dir
            )
            tmp_path = Path(tmp_name)
            with os.fdopen(fd, "w", encoding="utf-8") as fh:
                json.dump(payload, fh)
            os.chmod(tmp_path, 0o600)
            os.replace(tmp_path, self._ui_state_path)
            tmp_path = None
        finally:
            if tmp_path is not None:
                tmp_path.unlink(missing_ok=True)

    def load_ui_state(self) -> ViewerUIState | None:
        """Load transient viewer UI state, or None if missing or corrupt."""
        path = self._ui_state_path
        if not path.exists():
            return None
        try:
            data = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError, ValueError):
            return None
        if not isinstance(data, dict):
            return None

        raw_id = data.get("selected_id")
        selected_id = raw_id if _is_strict_int(raw_id) else None
        paging = bool(data.get("paging", False))
        window_expanded = bool(data.get("window_expanded", False))

        raw_geom = data.get("saved_geometry")
        saved_geometry: tuple[int, int, int, int] | None = None
        if (
            isinstance(raw_geom, list)
            and len(raw_geom) == 4
            and all(_is_strict_int(v) for v in raw_geom)
        ):
            saved_geometry = (raw_geom[0], raw_geom[1], raw_geom[2], raw_geom[3])

        return ViewerUIState(
            selected_id=selected_id,
            paging=paging,
            window_expanded=window_expanded,
            saved_geometry=saved_geometry,
        )

    def clear_ui_state(self) -> None:
        """Delete transient viewer UI state file if present."""
        self._ui_state_path.unlink(missing_ok=True)

    def is_hidden_session(self, session_name: str, hidden_flag: str = "") -> bool:
        """Return True when *session_name* or *@hidden* marks a session as hidden.

        Args:
            session_name: Tmux session name (e.g. ``"_jetski_sidebar_h_1_1_1"``).
            hidden_flag: Raw value of the session's ``@hidden`` option.

        Returns:
            ``True`` if ``behavior.ignore_hidden_sessions`` is enabled and the
            session either has ``@hidden == "1"`` or starts with a configured
            prefix in ``behavior.ignore_session_prefixes``.

        Usage Example:
            >>> ctl.is_hidden_session("_scratch")
            True
            >>> ctl.is_hidden_session("work", hidden_flag="1")
            True
            >>> ctl.is_hidden_session("work")
            False
        """
        if not self.cfg.behavior.ignore_hidden_sessions:
            return False
        if hidden_flag.strip() == "1":
            return True
        if session_name and any(
            prefix and session_name.startswith(prefix)
            for prefix in self.cfg.behavior.ignore_session_prefixes
        ):
            return True
        return False

    def _query_all_clients(
        self, fmt: str, expected_cols: int
    ) -> tuple[bool, list[tuple[list[str], str, str]]]:
        """List all attached clients sorted by recency with (fields, session_name, @hidden)."""
        lc = self._run(
            [
                "list-clients",
                "-F",
                f"#{{client_activity}}\t{fmt}\t#{{session_name}}\t#{{@hidden}}",
            ]
        )
        if lc.returncode != 0 or not lc.stdout.strip():
            return (False, [])

        rows: list[tuple[int, list[str], str, str]] = []
        min_cols = expected_cols + 3
        for line in lc.stdout.splitlines():
            if not line:
                continue
            parts = line.split("\t")
            if len(parts) < min_cols:
                continue
            session_name = parts[1 + expected_cols]
            hidden_flag = parts[2 + expected_cols]
            try:
                activity_ts = int(parts[0] or "0")
            except ValueError:
                activity_ts = 0
            rows.append((activity_ts, parts[1 : 1 + expected_cols], session_name, hidden_flag))

        if not rows:
            return (False, [])
        rows.sort(key=lambda item: item[0], reverse=True)
        return (True, [(fields, sess, hidden) for _, fields, sess, hidden in rows])

    def _query_clients(self, fmt: str, expected_cols: int) -> tuple[bool, list[list[str]]]:
        """List attached clients sorted by recency, excluding hidden sessions."""
        saw_any_client, all_rows = self._query_all_clients(fmt, expected_cols)
        visible_rows = [
            fields
            for fields, session_name, hidden_flag in all_rows
            if not self.is_hidden_session(session_name, hidden_flag)
        ]
        return (saw_any_client, visible_rows)

    def _client_rows(self, fmt: str, expected_cols: int) -> list[list[str]]:
        return self._query_clients(fmt, expected_cols)[1]

    def _resolve_active_client(self) -> tuple[bool, str | None]:
        """Return (saw_any_client, most_recent_visible_client_name)."""
        saw_any_client, visible_clients = self._query_clients("#{client_name}", 1)
        for fields in visible_clients:
            client_name = fields[0].strip()
            if client_name:
                return (saw_any_client, client_name)
        return (saw_any_client, None)

    def _query_target_window_info(
        self, target: str | None = None
    ) -> tuple[str, str, str] | None:
        """Query (window_id, session_name, @hidden) for *target* or the current target."""
        target_args = ["-t", _format_exact_session_target(target)] if target else []
        res = self._run(
            [
                "display-message",
                *target_args,
                "-p",
                "#{window_id}\t#{session_name}\t#{@hidden}",
            ]
        )
        if res.returncode != 0:
            return None
        # Preserve trailing empty @hidden tab field by stripping only line endings.
        parts = res.stdout.rstrip("\r\n").split("\t")
        if len(parts) < 3:
            return None
        win_id = parts[0].strip()
        if not win_id:
            return None
        return (win_id, parts[1], parts[2].strip())

    def get_client_size(self, session: str | None = None) -> tuple[int, int]:
        """Return active non-hidden client (width, height), falling back to window size or (80, 24)."""
        if session is not None:
            info = self._query_target_window_info(session)
            if info is not None:
                if self.is_hidden_session(info[1], info[2]):
                    session = None
                else:
                    resolved_session = info[1]
            elif self.is_hidden_session(session, ""):
                session = None
            else:
                resolved_session = session.lstrip("=").rstrip(":")

            if session is not None:
                # Match an attached non-hidden client on this exact session so detached
                # sessions never inherit #{client_width} from an unrelated narrow sidebar.
                _, all_clients = self._query_all_clients(
                    "#{client_width}\t#{client_height}", 2
                )
                for fields, sess_name, hidden_flag in all_clients:
                    if sess_name != resolved_session or self.is_hidden_session(
                        sess_name, hidden_flag
                    ):
                        continue
                    try:
                        cw, ch = int(fields[0]), int(fields[1])
                    except ValueError:
                        continue
                    if cw > 0 and ch > 0:
                        return (cw, ch)

                win_res = self._run(
                    [
                        "display-message",
                        "-t",
                        _format_exact_session_target(session),
                        "-p",
                        "#{window_width} #{window_height}",
                    ]
                )
                if win_res.returncode == 0:
                    dims = _parse_int_tokens(win_res.stdout, 2)
                    if dims is not None and dims[0] > 0 and dims[1] > 0:
                        return (dims[0], dims[1])
                return _DEFAULT_CLIENT_SIZE

        # Prefer the most recently active non-hidden attached client's dimensions so
        # narrow sidebars or hidden popups never shrink the notification pane.
        saw_any_client, visible_clients = self._query_clients(
            "#{client_width}\t#{client_height}", 2
        )
        for fields in visible_clients:
            try:
                cw, ch = int(fields[0]), int(fields[1])
            except ValueError:
                continue
            if cw > 0 and ch > 0:
                return (cw, ch)
        if saw_any_client:
            return _DEFAULT_CLIENT_SIZE

        # Detached server fallback: query current target only if its session is visible.
        for dim_fmt in (
            "#{client_width}\t#{client_height}\t#{session_name}\t#{@hidden}",
            "#{window_width}\t#{window_height}\t#{session_name}\t#{@hidden}",
        ):
            res = self._run(["display-message", "-p", dim_fmt])
            if res.returncode != 0:
                continue
            parts = res.stdout.rstrip("\r\n").split("\t")
            if len(parts) < 4 or self.is_hidden_session(parts[2], parts[3]):
                continue
            dims = _parse_int_tokens(f"{parts[0]} {parts[1]}", 2)
            if dims is not None and dims[0] > 0 and dims[1] > 0:
                return (dims[0], dims[1])

        return _DEFAULT_CLIENT_SIZE

    def _active_window_id(self, session: str | None = None) -> str:
        if session:
            info = self._query_target_window_info(session)
            if info is not None:
                win_id, session_name, hidden_flag = info
                if not self.is_hidden_session(session_name, hidden_flag):
                    return win_id
            elif not self.is_hidden_session(session, ""):
                return ""

        # Prefer the most recently active non-hidden attached client's window over
        # hidden utility/sidebar sessions and detached sessions.
        saw_any_client, visible_clients = self._query_clients("#{window_id}", 1)
        for fields in visible_clients:
            win_id = fields[0].strip()
            if win_id:
                return win_id
        if saw_any_client:
            return ""

        info = self._query_target_window_info()
        if info is not None:
            win_id, session_name, hidden_flag = info
            if not self.is_hidden_session(session_name, hidden_flag):
                return win_id
        return ""

    def _find_viewer_pane(
        self,
        *,
        window_only: bool = False,
        target_window: str | None = None,
    ) -> tuple[str, str, bool] | None:
        res = self._run(
            [
                "list-panes",
                "-a",
                "-F",
                "#{pane_id}\t#{window_id}\t#{pane_active}\t#{window_active}\t#{@notify_viewer}",
            ]
        )
        if res.returncode != 0 or not res.stdout.strip():
            return None

        matches: list[tuple[str, str, bool, bool]] = []
        for raw_line in res.stdout.splitlines():
            if not raw_line.strip():
                continue
            parts = raw_line.split("\t") if "\t" in raw_line else raw_line.split()
            if len(parts) < 5 or parts[4].strip() != "1":
                continue
            pane_id = parts[0].strip()
            win_id = parts[1].strip()
            pane_active = parts[2].strip() == "1"
            win_active = parts[3].strip() == "1"
            if pane_id and win_id:
                matches.append((pane_id, win_id, pane_active, win_active))

        if not matches:
            return None

        active_win = (
            target_window if target_window is not None else self._active_window_id()
        )
        tracked_pane = self.get_viewer_pane_id()

        def _pick(
            candidates: list[tuple[str, str, bool, bool]]
        ) -> tuple[str, str, bool]:
            if tracked_pane:
                for p in candidates:
                    if p[0] == tracked_pane:
                        return (p[0], p[1], p[2])
            first = candidates[0]
            return (first[0], first[1], first[2])

        if active_win:
            on_target = [m for m in matches if m[1] == active_win]
            if on_target:
                return _pick(on_target)
            if window_only:
                return None

        if window_only:
            on_active_flag = [m for m in matches if m[3]]
            if on_active_flag:
                return _pick(on_active_flag)
            return None

        return _pick(matches)

    def find_viewer_pane(
        self, window_only: bool = False
    ) -> tuple[str, str, bool] | None:
        """Find a live @notify_viewer pane returning (pane_id, window_id, is_active)."""
        return self._find_viewer_pane(window_only=window_only)

    def _compact_dimensions(self, session: str | None = None) -> tuple[int, int]:
        client_w, client_h = self.get_client_size(session=session)
        return (
            resolve_dimension(self.cfg.geometry.compact_width, client_w, minimum=1),
            resolve_dimension(self.cfg.geometry.compact_height, client_h, minimum=1),
        )

    def _expanded_dimensions(self, session: str | None = None) -> tuple[int, int]:
        client_w, client_h = self.get_client_size(session=session)
        return (
            resolve_dimension(self.cfg.geometry.expanded_width, client_w, minimum=1),
            resolve_dimension(self.cfg.geometry.expanded_height, client_h, minimum=1),
        )

    def _launch_floating_pane(
        self,
        cmd_args: Sequence[str],
        *,
        target_window: str | None,
        focus: bool,
        width: int,
        height: int,
        position: str,
        title: str,
    ) -> str | None:
        cmd_str = shlex.join(cmd_args)
        args = ["new-pane", "-A"]
        if not focus:
            args.append("-d")
        if target_window:
            args.extend(["-t", target_window])
        args.extend(
            [
                "-x",
                str(width),
                "-y",
                str(height),
                "-P",
                "-F",
                "#{pane_id}",
                "-T",
                title,
                cmd_str,
            ]
        )
        res = self._run(args)
        if res.returncode != 0 or not res.stdout.strip():
            return None
        new_pane_id = res.stdout.strip().splitlines()[0].strip()
        if not new_pane_id:
            return None

        self._run(["move-pane", "-t", new_pane_id, "-P", position])
        return new_pane_id

    def _launch_popup(
        self,
        cmd_args: Sequence[str],
        *,
        width: int,
        height: int,
        title: str,
        client: str | None = None,
    ) -> None:
        cmd_str = shlex.join(cmd_args)
        args = ["display-popup"]
        if client:
            args.extend(["-c", client])
        args.extend(
            [
                "-E",
                "-w",
                str(width),
                "-h",
                str(height),
                "-T",
                title,
                cmd_str,
            ]
        )
        self._run_bg(args)

    def _spawn_floating_viewer(
        self,
        self_bin: str,
        *,
        target_window: str | None,
        focus: bool,
        width: int,
        height: int,
        position: str,
    ) -> str | None:
        new_pane_id = self._launch_floating_pane(
            [self_bin, "--viewer"],
            target_window=target_window,
            focus=focus,
            width=width,
            height=height,
            position=position,
            title="Notifications",
        )
        if new_pane_id is None:
            return None

        self._run(["set-option", "-p", "-t", new_pane_id, "@notify_viewer", "1"])
        self.set_viewer_open(True, pane_id=new_pane_id)
        return new_pane_id

    def _transfer_viewer_to_window(
        self,
        self_bin: str,
        *,
        old_pane_id: str,
        target_window: str | None,
        focus: bool,
        session: str | None = None,
    ) -> str | None:
        ui_state = self.load_ui_state()
        if ui_state is not None and ui_state.window_expanded:
            w, h = self._expanded_dimensions(session=session)
            pos = "centre"
        else:
            w, h = self._compact_dimensions(session=session)
            pos = self.cfg.geometry.position

        # Spawn and register new pane BEFORE killing old_pane_id so old viewer's
        # exit handler sees @notify_viewer_pane != self.pane_id and preserves @notify_open 1.
        new_pane_id = self._spawn_floating_viewer(
            self_bin,
            target_window=target_window,
            focus=focus,
            width=w,
            height=h,
            position=pos,
        )
        if new_pane_id is None:
            return None

        if new_pane_id != old_pane_id:
            self._run(["kill-pane", "-t", old_pane_id])
        return new_pane_id

    def open_or_signal_viewer(
        self,
        self_bin: str,
        force_focus: bool = False,
        session: str | None = None,
    ) -> None:
        """Open a single notification viewer or signal an existing live viewer via SIGUSR1."""
        version = self.server_version()
        if not version:
            return

        focus = force_focus or self.cfg.behavior.steal_focus
        if is_floating_supported(version):
            target_win = self._active_window_id(session=session)
            if not target_win:
                # No non-hidden target window is available (e.g. only sidebar/hidden
                # sessions are attached). Refresh any already-docked viewer without
                # spawning a new floating pane inside a hidden session.
                if self._find_viewer_pane(window_only=False, target_window="") is not None:
                    self.signal_live_viewers()
                return

            existing = self._find_viewer_pane(
                window_only=True, target_window=target_win
            )
            if existing is not None:
                pane_id, _, is_active = existing
                self.signal_live_viewers()
                if force_focus and not is_active:
                    self._run(["select-pane", "-t", pane_id])
                return

            anywhere = self._find_viewer_pane(window_only=False, target_window=target_win)
            if anywhere is not None:
                old_pane_id, _, _ = anywhere
                if self.cfg.behavior.follow_window or force_focus:
                    self._transfer_viewer_to_window(
                        self_bin,
                        old_pane_id=old_pane_id,
                        target_window=target_win,
                        focus=focus,
                        session=session,
                    )
                else:
                    self.signal_live_viewers()
                return

            self.clear_ui_state()
            w, h = self._compact_dimensions(session=session)
            self._spawn_floating_viewer(
                self_bin,
                target_window=target_win,
                focus=focus,
                width=w,
                height=h,
                position=self.cfg.geometry.position,
            )
            return

        if self.signal_live_viewers() > 0:
            return
        saw_any_client, client_name = self._resolve_active_client()
        if saw_any_client and client_name is None:
            return
        if not saw_any_client:
            info = self._query_target_window_info(session)
            if info is not None and self.is_hidden_session(info[1], info[2]):
                return
            if info is None and session is not None and self.is_hidden_session(session, ""):
                return
        # When targeting an attached non-hidden client via display-popup -c, size
        # the popup against that client rather than a detached --session target.
        w, h = self._compact_dimensions(session=None if client_name else session)
        self._launch_popup(
            [self_bin, "--viewer", "--popup-mode"],
            width=w,
            height=h,
            title="Notifications",
            client=client_name,
        )

    def toggle_viewer(self, self_bin: str, has_active: bool) -> None:
        """Toggle/focus/hide viewer on Prefix+n, or open history when queue is empty."""
        version = self.server_version()
        if not version:
            return

        if is_floating_supported(version):
            active_win = self._active_window_id()
            if not active_win:
                return
            on_window = self._find_viewer_pane(
                window_only=True, target_window=active_win
            )
            if on_window is not None:
                pane_id, _, is_active = on_window
                if is_active:
                    self._run(["kill-pane", "-t", pane_id])
                    self.set_viewer_open(False)
                    self.clear_ui_state()
                else:
                    self._run(["select-pane", "-t", pane_id])
                return

            anywhere = self._find_viewer_pane(window_only=False, target_window=active_win)
            if anywhere is not None:
                old_pane_id, _, _ = anywhere
                self._transfer_viewer_to_window(
                    self_bin,
                    old_pane_id=old_pane_id,
                    target_window=active_win,
                    focus=True,
                )
                return

            if has_active:
                self.open_or_signal_viewer(self_bin, force_focus=True)
            else:
                self.open_history_pane(self_bin)
            return

        if has_active:
            self.open_or_signal_viewer(self_bin, force_focus=True)
        else:
            self.open_history_pane(self_bin)

    def follow_active_window(
        self,
        self_bin: str,
        *,
        target_window: str | None = None,
        session: str | None = None,
    ) -> bool:
        """Move open viewer floating pane onto newly active non-hidden window without unzooming."""
        if not self.cfg.behavior.follow_window:
            return False
        if not self.supports_floating():
            return False
        if self.get_option("@notify_open") != "1":
            return False

        # Resolve the follow destination: when the tmux hook supplies the exact
        # event window/session, reject hidden or detached targets directly so we
        # never yank the viewer onto an unrelated idle work client.
        size_session: str | None = None
        if target_window:
            saw_any_client, all_clients = self._query_all_clients("#{window_id}", 1)
            if saw_any_client:
                matching = [
                    (sess_name, hidden_flag)
                    for fields, sess_name, hidden_flag in all_clients
                    if fields[0].strip() == target_window
                ]
                if not matching:
                    return False
                visible_session = next(
                    (
                        sess_name
                        for sess_name, hidden_flag in matching
                        if not self.is_hidden_session(sess_name, hidden_flag)
                    ),
                    None,
                )
                if visible_session is None:
                    return False
                active_win = target_window
                size_session = visible_session
            else:
                info = self._query_target_window_info(target_window)
                if info is None or self.is_hidden_session(info[1], info[2]):
                    return False
                active_win = info[0]
                size_session = info[1]
        elif session:
            info = self._query_target_window_info(session)
            if info is None or self.is_hidden_session(info[1], info[2]):
                return False
            active_win = info[0]
            size_session = info[1]
        else:
            # Resolve the most recently active non-hidden window; returns "" when only
            # hidden utility/sidebar sessions are active so the pane stays docked.
            active_win = self._active_window_id()
            if not active_win:
                return False

        if self._find_viewer_pane(window_only=True, target_window=active_win) is not None:
            return False

        anywhere = self._find_viewer_pane(window_only=False, target_window=active_win)
        if anywhere is None:
            self.set_viewer_open(False)
            self.clear_ui_state()
            return False

        old_pane_id, _, _ = anywhere
        new_pane_id = self._transfer_viewer_to_window(
            self_bin,
            old_pane_id=old_pane_id,
            target_window=active_win,
            focus=False,
            session=size_session,
        )
        return new_pane_id is not None

    def resize_viewer_pane(
        self,
        pane_id: str,
        expanded: bool,
        saved_geometry: tuple[int, int, int, int] | None = None,
    ) -> tuple[int, int, int, int] | None:
        """Expand viewer pane centered or collapse back to saved/compact geometry."""
        if not pane_id:
            return saved_geometry

        if expanded:
            geom_res = self._run(
                [
                    "display-message",
                    "-t",
                    pane_id,
                    "-p",
                    "#{pane_left} #{pane_top} #{pane_width} #{pane_height}",
                ]
            )
            if geom_res.returncode != 0:
                return saved_geometry
            parsed = _parse_int_tokens(geom_res.stdout, 4)
            # tmux reports inner pane coordinates/dimensions inside the 1-cell border,
            # while resize-pane -x/-y and move-pane -X/-Y operate on the outer border box.
            current_geom = (
                (
                    max(0, parsed[0] - 1),
                    max(0, parsed[1] - 1),
                    parsed[2] + 2,
                    parsed[3] + 2,
                )
                if parsed is not None
                else saved_geometry
            )
            target_w, target_h = self._expanded_dimensions()
            self._run(["resize-pane", "-t", pane_id, "-x", str(target_w), "-y", str(target_h)])
            self._run(["move-pane", "-t", pane_id, "-P", "centre"])
            return current_geom

        if saved_geometry is not None:
            client_w, client_h = self.get_client_size()
            sx, sy, sw, sh = saved_geometry
            w = max(1, min(int(sw), client_w))
            h = max(1, min(int(sh), client_h))
            x = max(0, min(int(sx), max(0, client_w - w)))
            y = max(0, min(int(sy), max(0, client_h - h)))
            self._run(["resize-pane", "-t", pane_id, "-x", str(w), "-y", str(h)])
            self._run(["move-pane", "-t", pane_id, "-X", str(x), "-Y", str(y)])
            return None

        compact_w, compact_h = self._compact_dimensions()
        self._run(["resize-pane", "-t", pane_id, "-x", str(compact_w), "-y", str(compact_h)])
        self._run(["move-pane", "-t", pane_id, "-P", self.cfg.geometry.position])
        return None

    def jump_to_pane(self, pane_id: str) -> bool:
        """Verify *pane_id* exists across all sessions and switch a non-hidden client to it."""
        if not pane_id:
            return False
        res = self._run(["list-panes", "-a", "-F", "#{pane_id}"])
        if res.returncode != 0:
            return False
        panes = {line.strip() for line in res.stdout.splitlines() if line.strip()}
        if pane_id not in panes:
            return False

        # Target the most recently active non-hidden client so jumping from a
        # notification never hijacks a narrow _jetski_sidebar_* or hidden client.
        saw_any_client, client_name = self._resolve_active_client()
        if saw_any_client and client_name is None:
            return False
        switch_args = (
            ["switch-client", "-c", client_name, "-t", pane_id]
            if client_name
            else ["switch-client", "-t", pane_id]
        )
        self._run(switch_args)
        sel = self._run(["select-pane", "-t", pane_id])
        return sel.returncode == 0

    def open_history_pane(self, self_bin: str) -> None:
        """Open the fzf all-history browser in a separate floating pane or popup."""
        version = self.server_version()
        if not version:
            return

        if is_floating_supported(version):
            active_win = self._active_window_id()
            if not active_win:
                return
            client_w, client_h = self.get_client_size()
            w = resolve_dimension(self.cfg.geometry.history_width, client_w, minimum=1)
            h = resolve_dimension(self.cfg.geometry.history_height, client_h, minimum=1)
            self._launch_floating_pane(
                [self_bin, "--history", "--inline"],
                target_window=active_win,
                focus=True,
                width=w,
                height=h,
                position="centre",
                title="Notification History",
            )
            return

        saw_any_client, client_name = self._resolve_active_client()
        if saw_any_client and client_name is None:
            return
        if not saw_any_client:
            info = self._query_target_window_info()
            if info is not None and self.is_hidden_session(info[1], info[2]):
                return
        client_w, client_h = self.get_client_size()
        w = resolve_dimension(self.cfg.geometry.history_width, client_w, minimum=1)
        h = resolve_dimension(self.cfg.geometry.history_height, client_h, minimum=1)
        self._launch_popup(
            [self_bin, "--history", "--inline"],
            width=w,
            height=h,
            title="Notification History",
            client=client_name,
        )
