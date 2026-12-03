"""Textual live notification viewer with Emacs keybindings, pager, and popup mode."""

from __future__ import annotations

import asyncio
from collections.abc import Sequence
from datetime import datetime
import signal
from typing import Any

from rich.cells import cell_len
from rich.console import Console
from rich.markdown import Markdown
from rich.text import Text
from textual import events
from textual.app import App, ComposeResult
from textual.containers import VerticalScroll
from textual.keys import (
    KEY_TO_UNICODE_NAME,
    REPLACED_KEYS,
    _character_to_key,
    key_to_character,
)
from textual.timer import Timer
from textual.widgets import Static

from tmux_notify.config import KeysConfig, NotifyConfig
from tmux_notify.store import Notification, NotificationStore
from tmux_notify.tmux_ctl import TmuxController, ViewerUIState

_PAGER_DOWN_KEYS: frozenset[str] = frozenset({"ctrl+n", "down"})
_PAGER_UP_KEYS: frozenset[str] = frozenset({"ctrl+p", "up"})
_PAGER_PAGE_DOWN_KEYS: frozenset[str] = frozenset({"ctrl+v", "space", "pagedown"})
_PAGER_PAGE_UP_KEYS: frozenset[str] = frozenset({"alt+v", "backspace", "pageup"})
_PAGER_TOP_KEYS: frozenset[str] = frozenset(
    {
        "alt+less_than_sign",
        "alt+<",
        "alt+shift+less_than_sign",
        "less_than_sign",
        "home",
    }
)
_PAGER_BOTTOM_KEYS: frozenset[str] = frozenset(
    {
        "alt+greater_than_sign",
        "alt+>",
        "alt+shift+greater_than_sign",
        "greater_than_sign",
        "end",
    }
)
_PAGER_SCROLL_KEYS: frozenset[str] = (
    _PAGER_DOWN_KEYS
    | _PAGER_UP_KEYS
    | _PAGER_PAGE_DOWN_KEYS
    | _PAGER_PAGE_UP_KEYS
    | _PAGER_TOP_KEYS
    | _PAGER_BOTTOM_KEYS
)
_SCROLL_ACTION_MAP: tuple[tuple[frozenset[str], str], ...] = (
    (_PAGER_DOWN_KEYS, "scroll_down"),
    (_PAGER_UP_KEYS, "scroll_up"),
    (_PAGER_PAGE_DOWN_KEYS, "scroll_page_down"),
    (_PAGER_PAGE_UP_KEYS, "scroll_page_up"),
    (_PAGER_TOP_KEYS, "scroll_home"),
    (_PAGER_BOTTOM_KEYS, "scroll_end"),
)
_ENTER_KEYS: frozenset[str] = frozenset({"enter", "ctrl+m"})

_KEY_HINT_SPECIALS: dict[str, str] = {
    "escape": "Esc",
    "shift+tab": "S-Tab",
    "tab": "Tab",
    "enter": "↵",
    "space": "Space",
    "pagedown": "PgDn",
    "pageup": "PgUp",
    "backspace": "Bksp",
    "question_mark": "?",
    "less_than_sign": "<",
    "greater_than_sign": ">",
    "slash": "/",
    "minus": "-",
    "plus": "+",
}


def compute_next_after_rotate(
    queue: list[Notification],
    current_id: int,
    was_unread: bool,
    direction: int,
) -> int | None:
    """Compute next selected notification ID after reading/rotating through *queue*."""
    if not queue:
        return None
    if was_unread and direction >= 0 and not queue[0].is_read:
        return queue[0].id

    pos = next((i for i, item in enumerate(queue) if item.id == current_id), None)
    if pos is None:
        return queue[0].id if direction >= 0 else queue[-1].id
    step = 1 if direction >= 0 else -1
    return queue[(pos + step) % len(queue)].id


def compute_next_after_archive(
    queue: list[Notification],
    current_id: int,
) -> int | None:
    """Compute target notification ID to show after archiving *current_id*."""
    if not queue:
        return None
    pos = next((i for i, item in enumerate(queue) if item.id == current_id), None)
    if pos is None:
        return queue[0].id
    if len(queue) == 1:
        return None
    if pos + 1 < len(queue):
        return queue[pos + 1].id
    return queue[pos - 1].id


def _expand_base_key(base: str) -> set[str]:
    """Expand a single unmodified key name or punctuation char into equivalent forms."""
    out: set[str] = {base}
    if len(base) == 1 and not base.isalnum():
        out.add(_character_to_key(base))
    canonical_base = REPLACED_KEYS.get(base, base)
    if canonical_base in KEY_TO_UNICODE_NAME or base in REPLACED_KEYS:
        ch = key_to_character(canonical_base) or key_to_character(base)
        if ch:
            out.add(ch)
    return out


def _expand_key_spec(spec: str) -> frozenset[str]:
    """Expand a single key config spec into all equivalent Textual key names."""
    out: set[str] = {spec}
    if len(spec) == 1 or "+" not in spec:
        out.update(_expand_base_key(spec))
        if len(spec) == 1 and spec.isalpha() and spec.isupper():
            out.update({f"shift+{spec.lower()}", f"shift+{spec}"})
        return frozenset(out)

    mods_raw, base = spec.rsplit("+", 1)
    if not base and mods_raw.endswith("+"):
        mods_raw = mods_raw[:-1]
        base = "+"
    mod_parts = [m.lower() for m in mods_raw.split("+") if m]
    if not mod_parts:
        out.update(_expand_base_key(base))
        return frozenset(out)

    has_shift = "shift" in mod_parts
    non_shift = sorted(m for m in mod_parts if m != "shift")

    if len(base) == 1 and base.isalpha() and (has_shift or base.isupper()):
        lower_b = base.lower()
        upper_b = base.upper()
        shifted_prefix = [*non_shift, "shift"]
        out.add("+".join([*shifted_prefix, lower_b]))
        out.add("+".join([*shifted_prefix, upper_b]))
        if non_shift:
            out.add("+".join([*non_shift, upper_b]))
        else:
            out.add(upper_b)
        return frozenset(out)

    norm_mods = "+".join(sorted(mod_parts))
    for base_alias in _expand_base_key(base):
        out.add(f"{mods_raw}+{base_alias}")
        out.add(f"{norm_mods}+{base_alias}")
    return frozenset(out)


def _expand_key_group(specs: Sequence[str]) -> frozenset[str]:
    merged: set[str] = set()
    for spec in specs:
        merged.update(_expand_key_spec(spec))
    return frozenset(merged)


def _matches_key(event: events.Key, allowed: frozenset[str]) -> bool:
    if event.key in allowed:
        return True
    return any(alias in allowed for alias in event.aliases)


def _format_key_hint(spec: str) -> str:
    """Format a Textual key name into compact Emacs-style hint notation."""
    if spec in _KEY_HINT_SPECIALS:
        return _KEY_HINT_SPECIALS[spec]
    parts = spec.split("+")
    base = _KEY_HINT_SPECIALS.get(parts[-1], parts[-1])
    mods = parts[:-1]
    if not mods:
        return base
    prefix: list[str] = []
    has_shift = False
    for mod in mods:
        low = mod.lower()
        if low == "ctrl":
            prefix.append("C")
        elif low == "alt":
            prefix.append("M")
        elif low == "shift":
            has_shift = True
        else:
            prefix.append(mod)
    if has_shift:
        prefix.append("S")
    elif len(base) == 1 and base.isupper():
        prefix.append("S")
        base = base.lower()
    return f"{'-'.join(prefix)}-{base}"


def _build_body_renderable(message: str) -> Text | Markdown:
    """Render ANSI SGR payloads with Text.from_ansi or Markdown preserving line breaks."""
    if "\x1b[" in message:
        return Text.from_ansi(message)
    md = Markdown(message)
    _convert_softbreaks(md.parsed)
    return md


def _convert_softbreaks(tokens: Sequence[Any]) -> None:
    """Preserve single newline breaks inside Markdown notifications."""
    for tok in tokens:
        if tok.type == "softbreak":
            tok.type = "hardbreak"
        if tok.children:
            _convert_softbreaks(tok.children)


def _format_timestamp(ts: float, now_dt: datetime | None = None) -> str:
    dt = datetime.fromtimestamp(ts)
    ref = now_dt or datetime.now()
    if dt.date() == ref.date():
        return dt.strftime("%H:%M")
    return dt.strftime("%m-%d %H:%M")


def _truncate_cells(text: str, max_cells: int) -> str:
    """Truncate *text* cleanly to at most *max_cells* terminal columns."""
    if max_cells <= 0:
        return ""
    if cell_len(text) <= max_cells:
        return text
    if max_cells == 1:
        return "…"
    acc: list[str] = []
    used = 0
    limit = max_cells - 1
    for ch in text:
        cw = cell_len(ch)
        if used + cw > limit:
            break
        acc.append(ch)
        used += cw
    return "".join(acc) + "…"


def _format_header_text(
    notif: Notification,
    *,
    index: int,
    total: int,
    unread_count: int,
    width: int,
    urgent_count: int = 0,
) -> Text:
    if unread_count > 0:
        if urgent_count > 0 and width >= 76:
            badge_str = f"● {unread_count} unread ({urgent_count} urgent)"
        else:
            badge_str = f"● {unread_count} unread"
        badge_style = "bold red" if urgent_count > 0 else "bold yellow"
    else:
        badge_str = "0 unread"
        badge_style = "dim"
    pos_str = f"{index + 1}/{total}"
    urgent_badge = "[URGENT]" if notif.is_urgent else ""
    ts_str = _format_timestamp(notif.created_at)
    pane_str = " [↵ pane]" if notif.source_pane else ""

    # Fixed cells: badge + "  " + pos + "  " + [urgent + " "] + "  " + ts + pane_str
    urgent_cells = (cell_len(urgent_badge) + 1) if urgent_badge else 0
    fixed_cells = (
        cell_len(badge_str)
        + 2
        + cell_len(pos_str)
        + 2
        + urgent_cells
        + 2
        + cell_len(ts_str)
        + cell_len(pane_str)
    )
    title_budget = max(4, width - fixed_cells)
    title_str = _truncate_cells(notif.title, title_budget)

    parts: list[tuple[str, str]] = [
        (badge_str, badge_style),
        ("  ", ""),
        (pos_str, "bold cyan"),
        ("  ", ""),
    ]
    if urgent_badge:
        parts.append((urgent_badge, "bold white on red"))
        parts.append((" ", ""))
    parts.extend(
        [
            (title_str, "bold red" if notif.is_urgent else "bold"),
            ("  ", ""),
            (ts_str, "dim"),
        ]
    )
    if pane_str:
        parts.append((pane_str, "cyan"))
    return Text.assemble(*parts)


def _format_footer_text(
    keys: KeysConfig,
    *,
    paging: bool,
    popup_mode: bool,
    width: int,
) -> Text:
    help_hint = _format_key_hint(keys.help[0])
    size_hint = _format_key_hint(keys.expand_window[0])
    collapse_hints = "/".join(_format_key_hint(k) for k in keys.hide)
    non_ctrl_v_page = [k for k in keys.page if k != "ctrl+v"]
    if non_ctrl_v_page:
        collapse_hints = f"{collapse_hints}/{_format_key_hint(non_ctrl_v_page[0])}"

    if paging:
        if width >= 76:
            line = (
                f"PAGER  C-n/p C-v/M-v M-</>  [{collapse_hints}] collapse"
                + ("" if popup_mode else f"  [{size_hint}]size")
                + f"  [{help_hint}]help"
            )
        else:
            line = (
                f"PAGER C-n/p C-v/M-v [{collapse_hints}]exit"
                + ("" if popup_mode else f" [{size_hint}]")
                + f" [{help_hint}]"
            )
        return Text(line, style="bold")

    arch = _format_key_hint(keys.archive[0])
    arch_rd = _format_key_hint(keys.archive_read[0])
    arch_old = _format_key_hint(keys.archive_older[0])
    arch_all = _format_key_hint(keys.archive_all[0])
    next_hint = _format_key_hint(keys.next[0])
    prev_hint = _format_key_hint(keys.prev[0])
    if next_hint.startswith("C-") and prev_hint.startswith("C-"):
        nav = f"{next_hint}/{prev_hint.removeprefix('C-')}"
    else:
        nav = f"{next_hint}/{prev_hint}"
    page = "/".join(_format_key_hint(k) for k in keys.page)
    hist = _format_key_hint(keys.history[0])

    if width >= 85:
        parts = [
            f"[{arch}]arch",
            f"[{arch_rd}]read",
            f"[{arch_old}]older",
            f"[{arch_all}]all",
            f"[{nav}]nav",
            f"[{page}]page",
        ]
        if not popup_mode:
            parts.append(f"[{size_hint}]size")
        parts.extend([f"[{hist}]hist", f"[{help_hint}]help"])
        return Text(" ".join(parts), style="bold")

    parts = [
        f"[{arch}]arch",
        f"[{arch_rd}/{arch_old}/{arch_all}]",
        f"[{nav}]",
        f"[{page}]",
    ]
    if not popup_mode:
        parts.append(f"[{size_hint}]")
    parts.extend([f"[{hist}]", f"[{help_hint}]"])
    return Text(" ".join(parts), style="bold")


def _build_help_text(keys: KeysConfig, *, popup_mode: bool) -> Text:
    rows: list[tuple[str, str]] = [
        ("Navigation & Actions", ""),
        (", ".join(keys.next), "Next notification (marks current read)"),
        (", ".join(keys.prev), "Previous notification (marks current read)"),
        (", ".join(keys.page), "Enter / toggle in-pane pager mode"),
    ]
    if not popup_mode:
        rows.append((", ".join(keys.expand_window), "Toggle compact / expanded floating pane"))
    rows.extend(
        [
            (", ".join(keys.archive), "Archive current notification"),
            (", ".join(keys.archive_read), "Archive all read notifications"),
            (", ".join(keys.archive_older), "Archive current and all older active"),
            (", ".join(keys.archive_all), "Archive all active notifications & close"),
            (", ".join(keys.history), "Open fzf all-history browser"),
            ("enter", "Jump to originating tmux pane"),
            (", ".join(keys.help), "Toggle this keyboard shortcuts help"),
            (", ".join(keys.hide), "Close help / collapse pager / hide viewer"),
            ("", ""),
            ("Pager Mode Navigation", ""),
            ("ctrl+n / down", "Scroll down one line"),
            ("ctrl+p / up", "Scroll up one line"),
            ("ctrl+v / space / pagedown", "Scroll down one page"),
            ("alt+v / backspace / pageup", "Scroll up one page"),
            ("alt+< / home", "Jump to top of notification"),
            ("alt+> / end", "Jump to bottom of notification"),
        ]
    )
    if popup_mode:
        rows.append(("", ""))
        rows.append(("any unbound key", "Dismiss popup immediately without archiving"))

    text = Text()
    for idx, (shortcut, desc) in enumerate(rows):
        if idx > 0:
            text.append("\n")
        if not shortcut and not desc:
            continue
        if not desc:
            text.append(shortcut, style="bold underline yellow")
            continue
        text.append(f"{shortcut:<28}", style="bold cyan")
        text.append(desc)
    return text


class HelpOverlay(VerticalScroll):
    """Scrollable keyboard-shortcuts help view displaying active config keys."""

    def compose(self) -> ComposeResult:
        yield Static("", id="help_content")


class NotificationViewerApp(App[None]):
    """Live Textual notification viewer for tmux 3.8+ floating panes and <3.8 popups."""

    ENABLE_COMMAND_PALETTE = False

    CSS = """
    Screen {
        layout: vertical;
        background: $surface;
        color: $text;
    }
    #header {
        height: 1;
        padding: 0;
        background: $boost;
        overflow: hidden;
    }
    #header.urgent {
        background: $error 35%;
    }
    #summary_banner {
        height: auto;
        padding: 0 1;
        background: $primary 18%;
        color: $text;
        text-style: bold;
        display: none;
    }
    #body_scroll {
        height: 1fr;
        overflow-y: auto;
        overflow-x: hidden;
        scrollbar-size-vertical: 1;
    }
    #body_content {
        width: 1fr;
        height: auto;
    }
    #help_overlay {
        height: 1fr;
        display: none;
        overflow-y: auto;
        overflow-x: hidden;
        scrollbar-size-vertical: 1;
        padding: 0 1;
    }
    #help_content {
        width: 1fr;
        height: auto;
    }
    #overflow_cue {
        height: 1;
        display: none;
        color: $warning;
        text-style: italic;
        overflow: hidden;
    }
    #notice {
        height: 1;
        display: none;
        background: $error 25%;
        color: $error;
        text-style: bold;
        overflow: hidden;
    }
    #footer {
        height: 1;
        background: $panel;
        overflow: hidden;
    }
    """

    def __init__(
        self,
        store: NotificationStore,
        config: NotifyConfig,
        tmux_ctl: TmuxController,
        self_bin: str,
        popup_mode: bool = False,
        pane_id: str | None = None,
        client_width: int | None = None,
    ) -> None:
        super().__init__()
        self.store = store
        self.config = config
        self.tmux_ctl = tmux_ctl
        self.self_bin = self_bin
        self.popup_mode = popup_mode
        self.pane_id = pane_id
        self._client_width_override = client_width

        self.queue: list[Notification] = []
        self.current_id: int | None = None
        self.paging: bool = False
        self.help_open: bool = False
        self.window_expanded: bool = False
        self.pending_jump_to_latest: bool = False
        self._saved_geometry: tuple[int, int, int, int] | None = None
        self._auto_expanded_by_pager: bool = False
        self._cleaned_up: bool = False
        self._signal_installed: bool = False
        self._notice_timer: Timer | None = None
        self._console = Console(legacy_windows=False)
        self._current_renderable: Text | Markdown | None = None
        self._rendered_notif_id: int | None = None
        self._rendered_message: str | None = None

        keys = config.keys
        self._keys_next = _expand_key_group(keys.next)
        self._keys_prev = _expand_key_group(keys.prev)
        self._keys_page = _expand_key_group(keys.page)
        self._keys_expand = _expand_key_group(keys.expand_window)
        self._keys_archive = _expand_key_group(keys.archive)
        self._keys_archive_read = _expand_key_group(keys.archive_read)
        self._keys_archive_older = _expand_key_group(keys.archive_older)
        self._keys_archive_all = _expand_key_group(keys.archive_all)
        self._keys_history = _expand_key_group(keys.history)
        self._keys_help = _expand_key_group(keys.help)
        self._keys_hide = _expand_key_group(keys.hide)
        self._keys_pager_exit = self._keys_hide | (
            self._keys_page - _PAGER_SCROLL_KEYS
        )

    def compose(self) -> ComposeResult:
        yield Static("", id="header")
        yield Static("", id="summary_banner")
        with VerticalScroll(id="body_scroll"):
            yield Static("", id="body_content")
        yield HelpOverlay(id="help_overlay")
        yield Static("", id="overflow_cue")
        yield Static("", id="notice")
        yield Static("", id="footer")

    def on_mount(self) -> None:
        self._register_pid_and_signal()
        self.queue = self.store.list_active()
        self._sync_unread_badge()

        if not self.queue:
            self._close_viewer()
            return

        if not self.popup_mode:
            ui_state = self._load_ui_state()
            if ui_state is not None:
                if ui_state.selected_id is not None and any(
                    n.id == ui_state.selected_id for n in self.queue
                ):
                    self.current_id = ui_state.selected_id
                else:
                    self.current_id = self.queue[0].id
                self.paging = ui_state.paging
                self.window_expanded = ui_state.window_expanded
                self._saved_geometry = ui_state.saved_geometry
                self._auto_expanded_by_pager = (
                    ui_state.paging
                    and ui_state.window_expanded
                    and self._should_auto_expand_on_page()
                )
            else:
                self.current_id = self.queue[0].id
            self._save_ui_state()
        else:
            self.current_id = self.queue[0].id

        self.query_one("#help_content", Static).update(
            _build_help_text(self.config.keys, popup_mode=self.popup_mode)
        )
        self._refresh_view(scroll_top=True)

    def on_unmount(self) -> None:
        self._cleanup_on_exit()

    def on_app_focus(self, _event: events.AppFocus) -> None:
        if self.is_mounted and self.is_running:
            self.reload_from_store()

    def on_resize(self, event: events.Resize) -> None:
        if not self.is_mounted or not self.queue:
            return
        self._refresh_header_and_footer(width=event.size.width)
        self._refresh_overflow_cue(width=event.size.width, height=event.size.height)

    def _register_pid_and_signal(self) -> None:
        register = getattr(self.tmux_ctl, "register_viewer_pid", None)
        if callable(register):
            register()
        try:
            loop = asyncio.get_running_loop()
            loop.add_signal_handler(signal.SIGUSR1, self.reload_from_store)
            self._signal_installed = True
        except (NotImplementedError, RuntimeError, ValueError):
            self._signal_installed = False

    def _cleanup_on_exit(self) -> None:
        if self._cleaned_up:
            return
        self._cleaned_up = True

        if self._notice_timer is not None:
            self._notice_timer.stop()
            self._notice_timer = None

        if self._signal_installed:
            try:
                asyncio.get_running_loop().remove_signal_handler(signal.SIGUSR1)
            except (NotImplementedError, RuntimeError, ValueError):
                pass
            self._signal_installed = False

        unregister = getattr(self.tmux_ctl, "unregister_viewer_pid", None)
        if callable(unregister):
            unregister()

        if self._should_clear_viewer_open_on_exit():
            self.tmux_ctl.set_viewer_open(False)
            clear_state = getattr(self.tmux_ctl, "clear_ui_state", None)
            if callable(clear_state):
                clear_state()

    def _should_clear_viewer_open_on_exit(self) -> bool:
        get_pane = getattr(self.tmux_ctl, "get_viewer_pane_id", None)
        if not callable(get_pane):
            return True
        tracked = get_pane()
        if self.pane_id is not None:
            return tracked == self.pane_id
        return tracked is None

    def _close_viewer(self) -> None:
        self._cleanup_on_exit()
        self.exit()

    def _sync_unread_badge(self) -> None:
        unread = sum(1 for item in self.queue if not item.is_read)
        urgent = sum(1 for item in self.queue if not item.is_read and item.is_urgent)
        self.tmux_ctl.sync_unread_badge(unread)
        self.tmux_ctl.sync_urgent_badge(urgent)

    def _load_ui_state(self) -> ViewerUIState | None:
        loader = getattr(self.tmux_ctl, "load_ui_state", None)
        return loader() if callable(loader) else None

    def _save_ui_state(self) -> None:
        if self.popup_mode:
            return
        saver = getattr(self.tmux_ctl, "save_ui_state", None)
        if callable(saver):
            saver(
                ViewerUIState(
                    selected_id=self.current_id,
                    paging=self.paging,
                    window_expanded=self.window_expanded,
                    saved_geometry=self._saved_geometry,
                )
            )

    def _current_notification(self) -> tuple[int, Notification] | tuple[None, None]:
        if not self.queue:
            return (None, None)
        if self.current_id is not None:
            for idx, item in enumerate(self.queue):
                if item.id == self.current_id:
                    return (idx, item)
        self.current_id = self.queue[0].id
        return (0, self.queue[0])

    def _effective_client_width(self) -> int:
        if self._client_width_override is not None:
            return self._client_width_override
        get_size = getattr(self.tmux_ctl, "get_client_size", None)
        if callable(get_size):
            return int(get_size()[0])
        return self.size.width or self.config.geometry.compact_width

    def _should_auto_expand_on_page(self) -> bool:
        if self.popup_mode:
            return False
        if self.config.behavior.auto_expand_window_on_page:
            return True
        threshold = self.config.behavior.auto_expand_below_width
        return threshold > 0 and self._effective_client_width() < threshold

    def reload_from_store(self) -> None:
        """Reload active notifications from SQLite, preserving pager lock or handling deletions."""
        prev_ids = [item.id for item in self.queue]
        prev_set = set(prev_ids)
        prev_id = self.current_id
        prev_pos = next((i for i, nid in enumerate(prev_ids) if nid == prev_id), 0)

        new_queue = self.store.list_active()
        self.queue = new_queue
        self._sync_unread_badge()

        if not new_queue:
            self.current_id = None
            self.pending_jump_to_latest = False
            if self.is_mounted:
                self._close_viewer()
            return

        # Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
        new_set = {item.id for item in new_queue}
        new_unread_arrival = any(
            item.id not in prev_set and not item.is_read for item in new_queue
        )
        current_missing = prev_id is None or prev_id not in new_set

        scroll_top = False
        if current_missing:
            if new_unread_arrival and not self.paging:
                self.current_id = new_queue[0].id
            else:
                nearest_idx = min(prev_pos, len(new_queue) - 1)
                self.current_id = new_queue[nearest_idx].id
            if self.paging:
                self._collapse_pager_state(jump_to_latest=False)
            self.pending_jump_to_latest = False
            scroll_top = True
        elif new_unread_arrival:
            if self.paging:
                self.pending_jump_to_latest = True
            else:
                self.current_id = new_queue[0].id
                scroll_top = True

        self._save_ui_state()
        if self.is_mounted:
            self._refresh_view(scroll_top=scroll_top)

    def _refresh_view(self, *, scroll_top: bool = False) -> None:
        idx, notif = self._current_notification()
        if notif is None or idx is None:
            return

        if (
            self._rendered_notif_id != notif.id
            or self._rendered_message != notif.message
            or self._current_renderable is None
        ):
            self._current_renderable = _build_body_renderable(notif.message)
            self._rendered_notif_id = notif.id
            self._rendered_message = notif.message
            self.query_one("#body_content", Static).update(self._current_renderable)

        # Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
        banner = self.query_one("#summary_banner", Static)
        if notif.summary and not self.help_open:
            banner.update(Text(notif.summary))
            banner.display = True
        else:
            banner.update("")
            banner.display = False

        if scroll_top:
            self.query_one("#body_scroll", VerticalScroll).scroll_home(animate=False)

        width, height = self._viewport_size()
        self._refresh_header_and_footer(width=width)
        self._refresh_overflow_cue(width=width, height=height)

    def _viewport_size(self) -> tuple[int, int]:
        return (
            self.size.width or self.config.geometry.compact_width,
            self.size.height or self.config.geometry.compact_height,
        )

    def _resize_window(self, expanded: bool) -> None:
        self._saved_geometry = self.tmux_ctl.resize_viewer_pane(
            self.pane_id or "", expanded, self._saved_geometry
        )
        self.window_expanded = expanded

    def _refresh_header_and_footer(self, *, width: int) -> None:
        idx, notif = self._current_notification()
        if notif is None or idx is None:
            return
        unread = sum(1 for item in self.queue if not item.is_read)
        urgent = sum(1 for item in self.queue if not item.is_read and item.is_urgent)
        header_widget = self.query_one("#header", Static)
        header_widget.set_class(notif.is_urgent, "urgent")
        header_widget.update(
            _format_header_text(
                notif,
                index=idx,
                total=len(self.queue),
                unread_count=unread,
                urgent_count=urgent,
                width=max(1, width),
            )
        )
        self.query_one("#footer", Static).update(
            _format_footer_text(
                self.config.keys,
                paging=self.paging,
                popup_mode=self.popup_mode,
                width=max(1, width),
            )
        )

    def _refresh_overflow_cue(self, *, width: int, height: int) -> None:
        cue = self.query_one("#overflow_cue", Static)
        if self.paging or self.help_open or self._current_renderable is None:
            cue.display = False
            return

        notice_rows = 1 if self.query_one("#notice", Static).display else 0
        banner = self.query_one("#summary_banner", Static)
        banner_rows = 0
        if banner.display:
            _, current_notif = self._current_notification()
            if current_notif is not None and current_notif.summary:
                banner_lines = self._console.render_lines(
                    Text(current_notif.summary),
                    self._console.options.update_width(max(1, width - 2)),
                    pad=False,
                )
                banner_rows = max(1, len(banner_lines))
        avail_h = max(1, height - 2 - notice_rows - banner_rows)
        fit_w = max(1, width)
        lines = self._console.render_lines(
            self._current_renderable,
            self._console.options.update_width(fit_w),
            pad=False,
        )
        overflowing = len(lines) > avail_h
        if overflowing:
            page_hints = " / ".join(_format_key_hint(k) for k in self.config.keys.page)
            cue.update(Text(f"... press [{page_hints}] to page ..."))
        cue.display = overflowing

    def _show_notice(self, message: str) -> None:
        notice = self.query_one("#notice", Static)
        notice.update(Text(message))
        notice.display = True
        if self._notice_timer is not None:
            self._notice_timer.stop()
        self._notice_timer = self.set_timer(3.0, self._clear_notice)
        width, height = self._viewport_size()
        self._refresh_overflow_cue(width=width, height=height)

    def _clear_notice(self) -> None:
        if self._notice_timer is not None:
            self._notice_timer.stop()
            self._notice_timer = None
        if not self.is_mounted:
            return
        notice = self.query_one("#notice", Static)
        if notice.display:
            notice.display = False
            notice.update("")
            width, height = self._viewport_size()
            self._refresh_overflow_cue(width=width, height=height)

    def _open_help(self) -> None:
        self._clear_notice()
        self.help_open = True
        self.query_one("#summary_banner", Static).display = False
        self.query_one("#body_scroll", VerticalScroll).display = False
        self.query_one("#overflow_cue", Static).display = False
        overlay = self.query_one("#help_overlay", HelpOverlay)
        overlay.display = True
        overlay.scroll_home(animate=False)

    def _close_help(self) -> None:
        self.help_open = False
        self.query_one("#help_overlay", HelpOverlay).display = False
        _, notif = self._current_notification()
        banner = self.query_one("#summary_banner", Static)
        if notif is not None and notif.summary:
            banner.update(Text(notif.summary))
            banner.display = True
        else:
            banner.display = False
        self.query_one("#body_scroll", VerticalScroll).display = True
        width, height = self._viewport_size()
        self._refresh_overflow_cue(width=width, height=height)

    def _enter_pager(self) -> None:
        self._clear_notice()
        self.paging = True
        if (
            not self.popup_mode
            and not self.window_expanded
            and self._should_auto_expand_on_page()
        ):
            self._resize_window(True)
            self._auto_expanded_by_pager = True
        self._save_ui_state()
        self._refresh_view(scroll_top=False)

    def _collapse_pager_state(self, *, jump_to_latest: bool) -> None:
        self.paging = False
        if (
            not self.popup_mode
            and self._auto_expanded_by_pager
            and self.window_expanded
        ):
            self._resize_window(False)
        self._auto_expanded_by_pager = False
        if jump_to_latest and self.pending_jump_to_latest and self.queue:
            self.current_id = self.queue[0].id
            self.pending_jump_to_latest = False

    def _exit_pager(self) -> None:
        self._collapse_pager_state(jump_to_latest=True)
        self._save_ui_state()
        self._refresh_view(scroll_top=True)

    def _toggle_window_expand(self) -> None:
        if self.popup_mode:
            return
        self._resize_window(not self.window_expanded)
        self._auto_expanded_by_pager = False
        self._save_ui_state()

    def _rotate(self, direction: int) -> None:
        self._clear_notice()
        _, current = self._current_notification()
        if current is None:
            self._close_viewer()
            return
        was_unread = not current.is_read
        if was_unread:
            self.store.mark_read(current.id)
        self.queue = self.store.list_active()
        self._sync_unread_badge()
        if not self.queue:
            self._close_viewer()
            return
        next_id = compute_next_after_rotate(
            self.queue, current.id, was_unread=was_unread, direction=direction
        )
        self.current_id = next_id if next_id is not None else self.queue[0].id
        self._save_ui_state()
        self._refresh_view(scroll_top=True)

    def _archive_current(self) -> None:
        self._clear_notice()
        _, current = self._current_notification()
        if current is None:
            self._close_viewer()
            return
        target_id = compute_next_after_archive(self.queue, current.id)
        self.store.archive(current.id)
        self._finish_archive_update(preferred_id=target_id)

    def _archive_read(self) -> None:
        self._clear_notice()
        _, current = self._current_notification()
        keep_id = current.id if current is not None else None
        self.store.archive_all_read()
        self._finish_archive_update(preferred_id=keep_id)

    def _archive_older(self) -> None:
        self._clear_notice()
        _, current = self._current_notification()
        if current is None:
            self._close_viewer()
            return
        self.store.archive_this_and_older(current.id)
        self._finish_archive_update(preferred_id=None)

    def _archive_all(self) -> None:
        self._clear_notice()
        self.store.archive_all()
        self._finish_archive_update(preferred_id=None)

    def _finish_archive_update(self, *, preferred_id: int | None) -> None:
        self.queue = self.store.list_active()
        self._sync_unread_badge()
        if not self.queue:
            self.current_id = None
            self._close_viewer()
            return
        if preferred_id is not None and any(n.id == preferred_id for n in self.queue):
            self.current_id = preferred_id
        else:
            self.current_id = self.queue[0].id
        self._save_ui_state()
        self._refresh_view(scroll_top=True)

    def _jump_to_source_pane(self) -> None:
        _, current = self._current_notification()
        if current is None:
            return
        if not current.source_pane:
            self._show_notice("No originating pane")
            return
        if not self.tmux_ctl.jump_to_pane(current.source_pane):
            self._show_notice(f"Pane {current.source_pane} no longer exists")
            return
        self._clear_notice()
        if not current.is_read:
            self.store.mark_read(current.id)
            self.queue = self.store.list_active()
            self._sync_unread_badge()
            if not self.queue:
                self._close_viewer()
                return
            if any(n.id == current.id for n in self.queue):
                self.current_id = current.id
        self._save_ui_state()
        self._refresh_view(scroll_top=False)
        if self.popup_mode:
            self._close_viewer()

    def _scroll_container(self, container: VerticalScroll, event: events.Key) -> bool:
        for key_set, method_name in _SCROLL_ACTION_MAP:
            if _matches_key(event, key_set):
                getattr(container, method_name)(animate=False)
                return True
        return False

    def on_key(self, event: events.Key) -> None:
        # Priority order: help_open -> paging -> card actions -> popup_mode dismiss.
        if self.help_open:
            if _matches_key(event, self._keys_help | self._keys_hide):
                self._close_help()
            else:
                self._scroll_container(
                    self.query_one("#help_overlay", HelpOverlay), event
                )
            event.prevent_default()
            event.stop()
            return

        if self.paging:
            if _matches_key(event, self._keys_pager_exit):
                self._exit_pager()
            elif _matches_key(event, self._keys_help):
                self._open_help()
            elif _matches_key(event, self._keys_expand):
                self._toggle_window_expand()
            else:
                self._scroll_container(
                    self.query_one("#body_scroll", VerticalScroll), event
                )
            event.prevent_default()
            event.stop()
            return

        handled = True
        if _matches_key(event, self._keys_help):
            self._open_help()
        elif _matches_key(event, self._keys_hide):
            self._close_viewer()
        elif _matches_key(event, self._keys_next):
            self._rotate(+1)
        elif _matches_key(event, self._keys_prev):
            self._rotate(-1)
        elif _matches_key(event, self._keys_page):
            self._enter_pager()
        elif _matches_key(event, self._keys_expand):
            self._toggle_window_expand()
        elif _matches_key(event, self._keys_archive):
            self._archive_current()
        elif _matches_key(event, self._keys_archive_read):
            self._archive_read()
        elif _matches_key(event, self._keys_archive_older):
            self._archive_older()
        elif _matches_key(event, self._keys_archive_all):
            self._archive_all()
        elif _matches_key(event, self._keys_history):
            self.tmux_ctl.open_history_pane(self.self_bin)
        elif _matches_key(event, _ENTER_KEYS):
            self._jump_to_source_pane()
        else:
            handled = False

        if handled:
            event.prevent_default()
            event.stop()
            return

        if self.popup_mode:
            event.prevent_default()
            event.stop()
            self._close_viewer()
            return

        if event.key != "ctrl+c":
            event.prevent_default()
            event.stop()
