"""fzf all-history browser and width-aware Rich preview renderer."""

from __future__ import annotations

from collections.abc import Sequence
from datetime import datetime
import io
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
from typing import Any

from rich.console import Console
from rich.markdown import Markdown
from rich.rule import Rule
from rich.text import Text

from tmux_notify.config import NotifyConfig
from tmux_notify.sanitize import sanitize_text
from tmux_notify.store import Notification, NotificationStore
from tmux_notify.tmux_ctl import TmuxController

_SGR_RE = re.compile(r"\x1b\[[0-9;:]*m")
_WHITESPACE_RE = re.compile(r"\s+")

_STATUS_BADGES: dict[str, tuple[str, str, str]] = {
    "archived": ("\x1b[2m▪ ARCH  \x1b[0m", "ARCHIVED", "dim"),
    "read": ("\x1b[36m○ READ  \x1b[0m", "READ", "cyan"),
    "unread": ("\x1b[1;33m● UNREAD\x1b[0m", "UNREAD", "bold yellow"),
}


def _status_key(n: Notification) -> str:
    if n.is_archived:
        return "archived"
    if n.is_read:
        return "read"
    return "unread"


def _single_line(raw: str) -> str:
    cleaned = _SGR_RE.sub("", sanitize_text(raw))
    return _WHITESPACE_RE.sub(" ", cleaned).strip()


def _format_timestamp(ts: float) -> str:
    return datetime.fromtimestamp(ts).strftime("%Y-%m-%d %H:%M:%S")


def _convert_softbreaks(tokens: Sequence[Any]) -> None:
    """Preserve single newline breaks inside Markdown notifications."""
    for tok in tokens:
        if tok.type == "softbreak":
            tok.type = "hardbreak"
        if tok.children:
            _convert_softbreaks(tok.children)


def _build_body_renderable(message: str) -> Text | Markdown:
    clean = sanitize_text(message)
    if "\x1b[" in clean:
        return Text.from_ansi(clean)
    md = Markdown(clean)
    _convert_softbreaks(md.parsed)
    return md


def _locate_fzf() -> str:
    home_fzf = Path.home() / "bin" / "fzf"
    if home_fzf.is_file() and os.access(home_fzf, os.X_OK):
        return str(home_fzf)
    return shutil.which("fzf") or "fzf"


def _parse_selected_id(stdout: str) -> int | None:
    for line in stdout.splitlines():
        if not line.strip():
            continue
        id_token = line.split("\t", 1)[0].strip()
        try:
            return int(id_token)
        except ValueError:
            return None
    return None


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def format_history_line(n: Notification) -> str:
    """Format a notification as a single tab-delimited ANSI line for fzf."""
    badge, _, _ = _STATUS_BADGES[_status_key(n)]
    ts_str = _format_timestamp(n.created_at)
    title = _single_line(n.title) or "NOTIFICATION"
    summary_text = _single_line(n.summary) if n.summary else ""
    body = summary_text or _single_line(n.message)
    summary = f"{title} — {body}" if body else title
    if n.is_urgent:
        summary = f"\x1b[1;97;41m[URGENT]\x1b[0m {summary}"
    return f"{n.id}\t{ts_str}\t{badge}\t{summary}"


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def render_preview(n: Notification, width: int = 80) -> str:
    """Render ANSI-colored notification metadata and wrapped body for fzf --preview."""
    effective_width = max(20, int(width))
    env = dict(os.environ)
    if env.get("TERM", "").lower() in ("", "dumb", "unknown"):
        # Avoid Rich falling back to 80x25 monochrome when TERM is unset or dumb.
        env["TERM"] = "xterm-256color"

    buf = io.StringIO()
    console = Console(
        file=buf,
        force_terminal=True,
        width=effective_width,
        record=False,
        legacy_windows=False,
        _environ=env,
    )

    _, status_label, status_style = _STATUS_BADGES[_status_key(n)]
    clean_title = _single_line(n.title) or "NOTIFICATION"
    console.print(Text(clean_title, style="bold"))
    console.print(
        Text.assemble(
            ("Status: ", "dim"),
            (status_label, status_style),
            ("  ID: ", "dim"),
            (f"#{n.id}", "bold"),
        )
    )
    console.print(Text.assemble(("Time:   ", "dim"), (_format_timestamp(n.created_at), "")))

    if n.tags:
        tag_parts: list[str | tuple[str, str]] = [("Tags:   ", "dim")]
        for idx, tag in enumerate(n.tags):
            if idx > 0:
                tag_parts.append((" ", ""))
            if tag == "urgent":
                tag_parts.append(("[URGENT]", "bold white on red"))
            else:
                tag_parts.append((f"[{tag}]", "magenta"))
        console.print(Text.assemble(*tag_parts))

    clean_session = _single_line(n.source_session) if n.source_session else ""
    clean_pane = _single_line(n.source_pane) if n.source_pane else ""
    if clean_session or clean_pane:
        src_parts: list[str | tuple[str, str]] = [("Source: ", "dim")]
        if clean_session:
            src_parts.append((clean_session, "green"))
        if clean_session and clean_pane:
            src_parts.append((" (", "dim"))
        if clean_pane:
            src_parts.append((clean_pane, "cyan"))
        if clean_session and clean_pane:
            src_parts.append((")", "dim"))
        console.print(Text.assemble(*src_parts))

    clean_summary = _single_line(n.summary) if n.summary else ""
    if clean_summary:
        console.print(
            Text.assemble(("Summary: ", "dim"), (clean_summary, "bold cyan"))
        )

    console.print(Rule(style="dim"))
    console.print(_build_body_renderable(n.message))
    return buf.getvalue()


def build_fzf_command(cfg: NotifyConfig, self_bin: str) -> list[str]:
    """Build the fzf invocation with Emacs navigation, multi-select, preview, and deletes."""
    fzf_bin = _locate_fzf()
    quoted_bin = shlex.quote(self_bin)
    del_sel = cfg.keys.history_delete_selected
    del_arch = cfg.keys.history_delete_archived
    del_sel_label = "C-Del" if del_sel == "ctrl-delete" else del_sel
    del_arch_label = "S-Del" if del_arch == "shift-delete" else del_arch
    header = (
        f"C-n/p:nav  Tab:select  {del_sel_label}:delete selected  "
        f"{del_arch_label}:delete archived  Enter:pane  C-g/Esc:close"
    )
    return [
        fzf_bin,
        "--multi",
        "--ansi",
        "--no-sort",
        "--layout=reverse",
        "--delimiter=\t",
        "--with-nth=2..",
        "--bind=ctrl-n:down",
        "--bind=ctrl-p:up",
        "--bind=ctrl-g:abort",
        (
            f"--bind={del_sel}:execute-silent({quoted_bin} --delete-ids {{+1}})"
            f"+reload({quoted_bin} --list-history)"
        ),
        (
            f"--bind={del_arch}:execute-silent({quoted_bin} --delete-archived)"
            f"+reload({quoted_bin} --list-history)"
        ),
        f"--preview={quoted_bin} --preview {{1}}",
        "--preview-window=right:55%:wrap",
        f"--header={header}",
    ]


def run_history_browser(
    store: NotificationStore,
    cfg: NotifyConfig,
    tmux_ctl: TmuxController,
    self_bin: str,
) -> int:
    """Run the interactive fzf history browser and jump to the selected pane on Enter."""
    payload = "\n".join(format_history_line(n) for n in store.list_all())
    cmd = build_fzf_command(cfg, self_bin)
    try:
        proc = subprocess.run(
            cmd,
            input=payload,
            stdout=subprocess.PIPE,
            text=True,
            check=False,
        )
    except OSError as exc:
        sys.stderr.write(f"tmux-notify: failed to run fzf: {exc}\n")
        return 1

    if proc.returncode in (1, 130):
        return 0
    if proc.returncode != 0:
        return proc.returncode

    selected_id = _parse_selected_id(proc.stdout)
    if selected_id is not None:
        notif = store.get(selected_id)
        if notif is not None and notif.source_pane:
            tmux_ctl.jump_to_pane(notif.source_pane)
    return 0
