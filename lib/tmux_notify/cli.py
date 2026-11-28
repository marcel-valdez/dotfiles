"""CLI entrypoint for tmux-notify ingest, viewer, history, follow, and maintenance."""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass
import os
from pathlib import Path
import re
import subprocess
import sys

from tmux_notify._compat import DATACLASS_SLOTS
from tmux_notify.config import load_config
from tmux_notify.store import NotificationStore
from tmux_notify.tmux_ctl import TmuxController

_DEFAULT_PREVIEW_COLS = 80
_CONTROL_MODES: dict[str, str] = {
    "--toggle": "toggle",
    "--history": "history",
    "--viewer": "viewer",
    "--follow": "follow",
    "--list-history": "list_history",
    "--preview": "preview",
    "--delete-ids": "delete_ids",
    "--delete-archived": "delete_archived",
    "--sync-badge": "sync_badge",
    "--setup": "setup",
}


@dataclass(frozen=True, **DATACLASS_SLOTS)
class _ParsedArgs:
    mode: str | None
    popup_mode: bool
    inline: bool
    help_requested: bool
    select_pane: str | None
    session: str | None
    positional: list[str]


def _base_dir() -> Path:
    return Path(__file__).resolve().parents[2]


def _resolve_self_bin() -> str:
    env_bin = os.environ.get("TMUX_NOTIFY_SELF_BIN")
    if env_bin:
        return env_bin
    candidate = _base_dir() / "bin" / "tmux-notify"
    if candidate.exists():
        return str(candidate)
    return str(Path.home() / "bin" / "tmux-notify")


def _resolve_setup_script() -> Path:
    candidate = _base_dir() / "scripts" / "setup_tmux_notify_venv.sh"
    if candidate.exists():
        return candidate
    return Path.home() / "scripts" / "setup_tmux_notify_venv.sh"


def _resolve_preview_cols(raw_cols: str | None) -> int | None:
    if raw_cols is not None and raw_cols.strip():
        try:
            val = int(raw_cols)
        except ValueError:
            return None
        return val if val > 0 else None

    env_cols = os.environ.get("FZF_PREVIEW_COLUMNS", "").strip()
    if env_cols:
        try:
            val = int(env_cols)
        except ValueError:
            val = 0
        if val > 0:
            return val
    return _DEFAULT_PREVIEW_COLS


def _parse_args(argv: Sequence[str]) -> _ParsedArgs | int:
    mode: str | None = None
    popup_mode = False
    inline = False
    help_requested = False
    select_pane: str | None = None
    session: str | None = None
    positional: list[str] = []

    i = 0
    n = len(argv)
    while i < n:
        arg = argv[i]
        if arg == "--":
            positional.extend(argv[i + 1 :])
            break

        if arg in ("-h", "--help"):
            help_requested = True
            i += 1
            continue

        if arg in _CONTROL_MODES:
            new_mode = _CONTROL_MODES[arg]
            if mode is not None and mode != new_mode:
                sys.stderr.write(
                    f"tmux-notify: conflicting control flags '--{mode.replace('_', '-')}' and '{arg}'\n"
                )
                return 2
            mode = new_mode
            i += 1
            continue

        if arg == "--popup-mode":
            popup_mode = True
            i += 1
            continue

        if arg == "--inline":
            inline = True
            i += 1
            continue

        if arg == "--select-pane":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --select-pane requires a pane ID\n")
                return 2
            select_pane = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--select-pane="):
            select_pane = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--session":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --session requires a session name\n")
                return 2
            session = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--session="):
            session = arg.split("=", 1)[1]
            i += 1
            continue

        positional.extend(argv[i:])
        break

    if popup_mode and mode != "viewer":
        sys.stderr.write("tmux-notify: --popup-mode requires --viewer\n")
        return 2
    if inline and mode != "history":
        sys.stderr.write("tmux-notify: --inline requires --history\n")
        return 2

    return _ParsedArgs(
        mode=mode,
        popup_mode=popup_mode,
        inline=inline,
        help_requested=help_requested,
        select_pane=select_pane,
        session=session,
        positional=positional,
    )


def _print_usage() -> None:
    sys.stdout.write(
        "Usage:\n"
        "  tmux-notify [--select-pane PANE] [--session SESSION] [--] [title] <message...>\n"
        "  tmux-notify [--toggle | --history [--inline] | --viewer [--popup-mode] | --follow]\n"
        "  tmux-notify [--list-history | --preview ID [COLS] | --delete-ids ID... | --delete-archived | --sync-badge | --setup]\n"
    )


def _handle_preview(store: NotificationStore, positional: Sequence[str]) -> int:
    if not positional or len(positional) > 2:
        sys.stderr.write("tmux-notify: --preview requires ID [COLS]\n")
        return 2
    try:
        notif_id = int(positional[0])
    except ValueError:
        sys.stderr.write(f"tmux-notify: invalid notification ID '{positional[0]}'\n")
        return 2

    cols = _resolve_preview_cols(positional[1] if len(positional) > 1 else None)
    if cols is None:
        sys.stderr.write(f"tmux-notify: invalid preview width '{positional[1]}'\n")
        return 2

    notif = store.get(notif_id)
    if notif is None:
        sys.stderr.write(f"tmux-notify: notification #{notif_id} not found\n")
        return 1

    from tmux_notify.history import render_preview

    sys.stdout.write(render_preview(notif, width=cols))
    return 0


def _handle_delete_ids(
    store: NotificationStore,
    tmux_ctl: TmuxController,
    positional: Sequence[str],
) -> int:
    ids: list[int] = []
    for token in positional:
        for part in re.split(r"[\s,]+", token.strip()):
            if not part:
                continue
            try:
                ids.append(int(part))
            except ValueError:
                sys.stderr.write(f"tmux-notify: invalid notification ID '{part}'\n")
                return 2
    if ids:
        store.delete_ids(ids)
    tmux_ctl.sync_unread_badge(store.unread_count())
    tmux_ctl.signal_live_viewers()
    return 0


def main(argv: list[str] | None = None) -> int:
    """CLI entrypoint for notification ingestion and viewer/history control."""
    raw_argv = list(sys.argv[1:] if argv is None else argv)
    parsed = _parse_args(raw_argv)
    if isinstance(parsed, int):
        return parsed

    if parsed.help_requested:
        _print_usage()
        return 0

    if parsed.mode == "setup":
        setup_script = _resolve_setup_script()
        return subprocess.run(["bash", str(setup_script)], check=False).returncode

    cfg = load_config()
    tmux_ctl = TmuxController(cfg)
    self_bin = _resolve_self_bin()

    if parsed.mode == "follow":
        tmux_ctl.follow_active_window(self_bin)
        return 0

    store = NotificationStore(cfg.db_path, cfg.retention)

    if parsed.mode == "toggle":
        active = store.list_active()
        unread = sum(1 for item in active if not item.is_read)
        tmux_ctl.sync_unread_badge(unread)
        tmux_ctl.toggle_viewer(self_bin, has_active=bool(active))
        return 0

    if parsed.mode == "viewer":
        from tmux_notify.viewer import NotificationViewerApp

        pane_id = None if parsed.popup_mode else (os.environ.get("TMUX_PANE") or None)
        app = NotificationViewerApp(
            store,
            cfg,
            tmux_ctl,
            self_bin,
            popup_mode=parsed.popup_mode,
            pane_id=pane_id,
        )
        app.run()
        return 0

    if parsed.mode == "history":
        if not parsed.inline and tmux_ctl.is_server_running():
            tmux_ctl.open_history_pane(self_bin)
            return 0
        from tmux_notify.history import run_history_browser

        return run_history_browser(store, cfg, tmux_ctl, self_bin)

    if parsed.mode == "list_history":
        from tmux_notify.history import format_history_line

        for notif in store.list_all():
            sys.stdout.write(format_history_line(notif) + "\n")
        return 0

    if parsed.mode == "preview":
        return _handle_preview(store, parsed.positional)

    if parsed.mode == "delete_ids":
        return _handle_delete_ids(store, tmux_ctl, parsed.positional)

    if parsed.mode == "delete_archived":
        store.delete_archived()
        tmux_ctl.sync_unread_badge(store.unread_count())
        tmux_ctl.signal_live_viewers()
        return 0

    if parsed.mode == "sync_badge":
        tmux_ctl.sync_unread_badge(store.unread_count())
        return 0

    if not parsed.positional:
        title = "NOTIFICATION"
        message = ""
    elif len(parsed.positional) == 1:
        title = "NOTIFICATION"
        message = parsed.positional[0]
    else:
        title = parsed.positional[0]
        message = " ".join(parsed.positional[1:])

    source_pane = parsed.select_pane or None
    source_session = parsed.session or None
    store.insert(
        title,
        message,
        source_pane=source_pane,
        source_session=source_session,
    )
    tmux_ctl.sync_unread_badge(store.unread_count())
    tmux_ctl.open_or_signal_viewer(self_bin, session=source_session)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
