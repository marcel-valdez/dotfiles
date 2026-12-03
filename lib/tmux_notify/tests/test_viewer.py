from __future__ import annotations

from dataclasses import dataclass, field
import os
from pathlib import Path
import signal
import time

import pytest
from rich.console import Console
from textual import events

from tmux_notify.config import NotifyConfig, load_config
from tmux_notify.store import Notification, NotificationStore
from tmux_notify.tmux_ctl import ViewerUIState
from tmux_notify.viewer import (
    NotificationViewerApp,
    _expand_key_spec,
    compute_next_after_archive,
    compute_next_after_rotate,
)


def _make_cfg(tmp_path: Path, toml_body: str = "") -> NotifyConfig:
    tmp_path.mkdir(parents=True, exist_ok=True)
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


def _make_store(cfg: NotifyConfig) -> NotificationStore:
    return NotificationStore(cfg.db_path, cfg.retention)


@dataclass
class StubTmuxController:
    """Test stub recording viewer-facing TmuxController calls."""

    cfg: NotifyConfig
    live_panes: set[str] = field(default_factory=lambda: {"%4"})
    client_size: tuple[int, int] = (160, 45)
    tracked_pane_id: str | None = None
    viewer_open: bool | None = None
    badge_calls: list[int] = field(default_factory=list)
    urgent_badge_calls: list[int] = field(default_factory=list)
    resize_calls: list[tuple[str, bool, tuple[int, int, int, int] | None]] = field(
        default_factory=list
    )
    jump_calls: list[str] = field(default_factory=list)
    history_calls: list[str] = field(default_factory=list)
    set_open_calls: list[tuple[bool, str | None]] = field(default_factory=list)
    ui_state: ViewerUIState | None = None
    pid_registered: list[int] = field(default_factory=list)
    pid_unregistered: list[int] = field(default_factory=list)

    def sync_unread_badge(self, count: int) -> None:
        self.badge_calls.append(count)

    def sync_urgent_badge(self, count: int) -> None:
        self.urgent_badge_calls.append(count)

    def resize_viewer_pane(
        self,
        pane_id: str,
        expanded: bool,
        saved_geometry: tuple[int, int, int, int] | None = None,
    ) -> tuple[int, int, int, int] | None:
        self.resize_calls.append((pane_id, expanded, saved_geometry))
        if expanded:
            return (104, 0, 56, 10)
        return None

    def jump_to_pane(self, pane_id: str) -> bool:
        self.jump_calls.append(pane_id)
        return pane_id in self.live_panes

    def open_history_pane(self, self_bin: str) -> None:
        self.history_calls.append(self_bin)

    def set_viewer_open(self, is_open: bool, pane_id: str | None = None) -> None:
        self.set_open_calls.append((is_open, pane_id))
        self.viewer_open = is_open
        if is_open and pane_id:
            self.tracked_pane_id = pane_id
        elif not is_open:
            self.tracked_pane_id = None

    def get_viewer_pane_id(self) -> str | None:
        return self.tracked_pane_id

    def get_client_size(self, session: str | None = None) -> tuple[int, int]:
        return self.client_size

    def register_viewer_pid(self, pid: int | None = None) -> Path:
        actual = os.getpid() if pid is None else int(pid)
        self.pid_registered.append(actual)
        return self.cfg.runtime_dir / "viewers" / str(actual)

    def unregister_viewer_pid(self, pid: int | None = None) -> None:
        actual = os.getpid() if pid is None else int(pid)
        self.pid_unregistered.append(actual)

    def save_ui_state(self, state: ViewerUIState) -> None:
        self.ui_state = ViewerUIState(
            selected_id=state.selected_id,
            paging=state.paging,
            window_expanded=state.window_expanded,
            saved_geometry=state.saved_geometry,
        )

    def load_ui_state(self) -> ViewerUIState | None:
        return self.ui_state

    def clear_ui_state(self) -> None:
        self.ui_state = None


def _render_text(widget) -> str:
    content = widget.content
    if hasattr(content, "plain"):
        return str(content.plain)
    console = Console(width=max(80, widget.size.width or 80), legacy_windows=False)
    lines = console.render_lines(content, console.options, pad=False)
    return "\n".join("".join(seg.text for seg in line) for line in lines)


def _header_text(app: NotificationViewerApp) -> str:
    return _render_text(app.query_one("#header"))


def _body_text(app: NotificationViewerApp) -> str:
    return _render_text(app.query_one("#body_content"))


def _footer_text(app: NotificationViewerApp) -> str:
    return _render_text(app.query_one("#footer"))


def _overflow_widget(app: NotificationViewerApp):
    return app.query_one("#overflow_cue")


def _notice_text(app: NotificationViewerApp) -> str:
    return _render_text(app.query_one("#notice"))


def _help_text(app: NotificationViewerApp) -> str:
    return _render_text(app.query_one("#help_content"))


def _fake_notif(
    nid: int, *, is_read: bool = False, created_at: float = 100.0
) -> Notification:
    return Notification(
        id=nid,
        created_at=created_at,
        title=f"T{nid}",
        message=f"M{nid}",
        source_pane=None,
        source_session=None,
        is_read=is_read,
        is_archived=False,
        read_at=None,
        archived_at=None,
    )


def test_compute_next_after_rotate_and_archive_pure_helpers() -> None:
    assert compute_next_after_rotate([], 1, True, 1) is None
    assert compute_next_after_archive([], 1) is None

    # Unread items remain at front -> always pick queue[0] when rotating forward after reading.
    q_unread_left = [
        _fake_notif(2, is_read=False, created_at=200.0),
        _fake_notif(1, is_read=False, created_at=100.0),
        _fake_notif(3, is_read=True, created_at=300.0),
    ]
    assert compute_next_after_rotate(q_unread_left, 3, was_unread=True, direction=1) == 2

    # Unread just dropped to 0 -> advance past current_id without repeating it.
    q_all_read = [
        _fake_notif(3, is_read=True, created_at=300.0),
        _fake_notif(2, is_read=True, created_at=200.0),
        _fake_notif(1, is_read=True, created_at=100.0),
    ]
    assert compute_next_after_rotate(q_all_read, 1, was_unread=True, direction=1) == 3
    assert compute_next_after_rotate(q_all_read, 3, was_unread=False, direction=1) == 2
    assert compute_next_after_rotate(q_all_read, 3, was_unread=False, direction=-1) == 1

    single = [_fake_notif(9, is_read=True)]
    assert compute_next_after_rotate(single, 9, was_unread=True, direction=1) == 9
    assert compute_next_after_archive(single, 9) is None

    assert compute_next_after_archive(q_all_read, 3) == 2
    assert compute_next_after_archive(q_all_read, 2) == 1
    assert compute_next_after_archive(q_all_read, 1) == 2


@pytest.mark.asyncio
async def test_live_arrival_auto_switches_unless_paging_then_switches_on_collapse(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    long_body = "\n".join(f"Line {i:02d} body content" for i in range(1, 26))
    n1 = store.insert("First", long_body, now=base - 300.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(56, 10)) as pilot:
        assert app.current_id == n1.id
        assert "First" in _header_text(app)
        assert "1 unread" in _header_text(app)
        assert _overflow_widget(app).display is True
        assert "... press [C-v / p] to page ..." in _render_text(_overflow_widget(app))

        n2 = store.insert(
            "Second",
            "Line A\nLine B\n" + "\n".join(f"Extra {i}" for i in range(20)),
            now=base - 200.0,
        )
        app.reload_from_store()
        await pilot.pause()
        assert app.current_id == n2.id
        assert "Second" in _header_text(app)
        assert "2 unread" in _header_text(app)

        await pilot.press("p")
        assert app.paging is True
        assert _overflow_widget(app).display is False
        assert "PAGER" in _footer_text(app)

        n3 = store.insert("Third", "Newest arrival body", now=base - 100.0)
        app.reload_from_store()
        await pilot.pause()
        # Pinned on N2 while paging, badge updates, pending_jump_to_latest set.
        assert app.current_id == n2.id
        assert "Second" in _header_text(app)
        assert "3 unread" in _header_text(app)
        assert app.pending_jump_to_latest is True

        await pilot.press("ctrl+g")
        assert app.paging is False
        assert app.pending_jump_to_latest is False
        assert app.current_id == n3.id
        assert "Third" in _header_text(app)
        assert _overflow_widget(app).display is False


@pytest.mark.asyncio
async def test_dynamic_overflow_prompt_updates_on_resize(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    twelve_lines = "\n".join(f"Line {i:02d}" for i in range(1, 13))
    store.insert("Twelve", twelve_lines, now=base - 100.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(56, 10)) as pilot:
        assert _overflow_widget(app).display is True

        await pilot.resize_terminal(80, 25)
        assert _overflow_widget(app).display is False

        await pilot.resize_terminal(56, 8)
        assert _overflow_widget(app).display is True

    # Verify a 50KB body renders and computes overflow cleanly without stalling.
    cfg2 = _make_cfg(tmp_path / "big")
    store2 = _make_store(cfg2)
    tmux2 = StubTmuxController(cfg2)
    big_body = ("Fifty kilobyte notification line with **bold** text.\n") * 1000
    assert len(big_body) > 50_000
    store2.insert("BigBody", big_body, now=base - 50.0)

    app2 = NotificationViewerApp(store2, cfg2, tmux2, "/bin/tmux-notify")
    t0 = time.monotonic()
    async with app2.run_test(size=(56, 10)) as pilot2:
        assert _overflow_widget(app2).display is True
        await pilot2.resize_terminal(80, 25)
        assert _overflow_widget(app2).display is True
    assert time.monotonic() - t0 < 5.0


@pytest.mark.asyncio
async def test_emacs_rotation_and_read_ordering(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    u1 = store.insert("U1", "Body 1", now=base - 300.0)
    u2 = store.insert("U2", "Body 2", now=base - 200.0)
    u3 = store.insert("U3", "Body 3", now=base - 100.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(80, 12)) as pilot:
        assert app.current_id == u3.id
        assert "3 unread" in _header_text(app)

        await pilot.press("ctrl+n")
        assert app.current_id == u2.id
        assert store.get(u3.id).is_read is True
        assert tmux.badge_calls[-1] == 2
        assert "2 unread" in _header_text(app)

        await pilot.press("tab")
        assert app.current_id == u1.id
        assert store.get(u2.id).is_read is True
        assert tmux.badge_calls[-1] == 1
        assert "1 unread" in _header_text(app)

        await pilot.press("ctrl+n")
        assert app.is_running is True
        assert store.get(u1.id).is_read is True
        assert tmux.badge_calls[-1] == 0
        assert "0 unread" in _header_text(app)
        assert app.current_id == u3.id  # advances without repeating U1

        await pilot.press("ctrl+p")
        assert app.current_id == u1.id

        await pilot.press("shift+tab")
        assert app.current_id == u2.id


@pytest.mark.asyncio
async def test_grouped_e_archiving_and_auto_close_rules(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    tmux.set_viewer_open(True, pane_id="%9")
    base = time.time()

    n1 = store.insert("N1", "M1", now=base - 500.0)
    n2 = store.insert("N2", "M2", now=base - 400.0)
    n3 = store.insert("N3", "M3", now=base - 300.0)
    n4 = store.insert("N4", "M4", now=base - 200.0)
    n5 = store.insert("N5", "M5", now=base - 100.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify", pane_id="%9")
    async with app.run_test(size=(80, 12)) as pilot:
        assert app.current_id == n5.id
        await pilot.press("ctrl+n")
        assert app.current_id == n4.id
        assert store.get(n5.id).is_read is True

        # Archive current (N4) -> advances to N3 (sent before it).
        await pilot.press("e")
        assert store.get(n4.id).is_archived is True
        assert app.current_id == n3.id
        assert app.is_running is True

        # Archive all read (N5) -> stays open on N3.
        await pilot.press("ctrl+e")
        assert store.get(n5.id).is_archived is True
        assert app.current_id == n3.id
        assert app.is_running is True

        # Archive this and older (N3, N2, N1) -> active queue empty -> auto-close & @notify_open 0!
        await pilot.press("E")
        assert store.list_active() == []
        assert app.is_running is False
        assert tmux.viewer_open is False

    # Separate run: insert 2 unread items, press "alt+E" -> both archived, app exits cleanly.
    store.insert("A1", "Body A1", now=base - 80.0)
    store.insert("A2", "Body A2", now=base - 70.0)
    tmux.set_viewer_open(True, pane_id="%10")
    app2 = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify", pane_id="%10")
    async with app2.run_test(size=(80, 12)) as pilot2:
        await pilot2.press("alt+E")
        assert store.list_active() == []
        assert app2.is_running is False
        assert tmux.viewer_open is False

    # Also test ctrl+shift+e and alt+shift+e chord variants.
    x1 = store.insert("X1", "M1", now=base - 60.0)
    x2 = store.insert("X2", "M2", now=base - 50.0)
    tmux.set_viewer_open(True, pane_id="%11")
    app3 = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify", pane_id="%11")
    async with app3.run_test(size=(80, 12)) as pilot3:
        assert app3.current_id == x2.id
        await pilot3.press("ctrl+shift+e")
        assert store.list_active() == []
        assert store.get(x1.id).is_archived is True
        assert app3.is_running is False


@pytest.mark.asyncio
async def test_auto_expand_window_on_page_and_below_width_and_alt_z_only(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    base = time.time()
    store.insert("T", "\n".join(f"L{i}" for i in range(25)), now=base - 100.0)

    # 1. client_width=100 < auto_expand_below_width=120 (auto_expand_window_on_page=False)
    tmux1 = StubTmuxController(cfg)
    tmux1.set_viewer_open(True, "%9")
    app1 = NotificationViewerApp(
        store, cfg, tmux1, "/bin/tmux-notify", pane_id="%9", client_width=100
    )
    async with app1.run_test(size=(56, 10)) as pilot1:
        await pilot1.press("ctrl+v")
        assert app1.paging is True
        assert tmux1.resize_calls == [("%9", True, None)]

        await pilot1.press("escape")
        assert app1.paging is False
        assert tmux1.resize_calls == [("%9", True, None), ("%9", False, (104, 0, 56, 10))]

    # 2. client_width=200 >= 120: ctrl+v does NOT resize; z does NOT resize; alt+z toggles.
    tmux2 = StubTmuxController(cfg)
    tmux2.set_viewer_open(True, "%9")
    app2 = NotificationViewerApp(
        store, cfg, tmux2, "/bin/tmux-notify", pane_id="%9", client_width=200
    )
    async with app2.run_test(size=(56, 10)) as pilot2:
        await pilot2.press("ctrl+v")
        assert app2.paging is True
        assert tmux2.resize_calls == []
        await pilot2.press("p")
        assert app2.paging is False
        assert tmux2.resize_calls == []

        await pilot2.press("z")
        assert tmux2.resize_calls == []

        await pilot2.press("alt+z")
        assert tmux2.resize_calls == [("%9", True, None)]
        assert app2.window_expanded is True

        # Entering & exiting pager when manually expanded should keep window expanded.
        await pilot2.press("p")
        await pilot2.press("q")
        assert app2.window_expanded is True
        assert len(tmux2.resize_calls) == 1

        await pilot2.press("alt+z")
        assert tmux2.resize_calls == [("%9", True, None), ("%9", False, (104, 0, 56, 10))]
        assert app2.window_expanded is False

    # 3. auto_expand_window_on_page=True expands even when client_width=200.
    cfg_always = _make_cfg(
        tmp_path / "always", "[behavior]\nauto_expand_window_on_page = true\n"
    )
    store_always = _make_store(cfg_always)
    store_always.insert("T", "Line 1\nLine 2", now=base - 90.0)
    tmux3 = StubTmuxController(cfg_always)
    app3 = NotificationViewerApp(
        store_always, cfg_always, tmux3, "/bin/tmux-notify", pane_id="%9", client_width=200
    )
    async with app3.run_test(size=(56, 10)) as pilot3:
        await pilot3.press("p")
        assert tmux3.resize_calls == [("%9", True, None)]
        await pilot3.press("p")
        assert tmux3.resize_calls == [("%9", True, None), ("%9", False, (104, 0, 56, 10))]


@pytest.mark.asyncio
async def test_pager_emacs_navigation_and_ansi_rendering(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    ansi_body = "\n".join(f"\x1b[32mRow {i:02d}\x1b[0m content" for i in range(1, 41))
    store.insert("ANSI", ansi_body, now=base - 100.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(56, 10)) as pilot:
        assert "\x1b[" not in _body_text(app)
        assert "Row 01" in _body_text(app)

        await pilot.press("ctrl+v")
        scroll = app.query_one("#body_scroll")
        assert scroll.scroll_y == 0

        await pilot.press("ctrl+n")
        assert scroll.scroll_y > 0
        y_after_cn = scroll.scroll_y

        await pilot.press("ctrl+p")
        assert scroll.scroll_y < y_after_cn

        await pilot.press("space")
        y_after_space = scroll.scroll_y
        assert y_after_space > 0

        await pilot.press("alt+v")
        assert scroll.scroll_y < y_after_space

        await pilot.press("alt+>")
        assert scroll.scroll_y == scroll.max_scroll_y
        assert scroll.max_scroll_y > 0

        await pilot.press("alt+<")
        assert scroll.scroll_y == 0

        await pilot.press("pagedown")
        assert scroll.scroll_y > 0
        await pilot.press("pageup")
        assert scroll.scroll_y == 0

        await pilot.press("end")
        assert scroll.scroll_y == scroll.max_scroll_y
        await pilot.press("home")
        assert scroll.scroll_y == 0


@pytest.mark.asyncio
async def test_history_ctrl_s_only_help_overlay_and_pane_jump_dead_pane(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg, live_panes={"%4"})
    base = time.time()

    n_live = store.insert("LivePane", "Body live", source_pane="%4", now=base - 200.0)
    n_dead = store.insert("DeadPane", "Body dead", source_pane="%999", now=base - 100.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(80, 12)) as pilot:
        assert app.current_id == n_dead.id
        assert "[↵ pane]" in _header_text(app)

        # Plain 'h' must NOT open history.
        await pilot.press("h")
        assert tmux.history_calls == []

        await pilot.press("ctrl+s")
        assert tmux.history_calls == ["/bin/tmux-notify"]

        # Help overlay '?' lists active configured keys and closes cleanly without closing viewer.
        await pilot.press("?")
        assert app.help_open is True
        assert app.query_one("#help_overlay").display is True
        help_txt = _help_text(app)
        for token in ("ctrl+n", "ctrl+v", "alt+z", "ctrl+e", "ctrl+s"):
            assert token in help_txt

        await pilot.press("q")
        assert app.help_open is False
        assert app.query_one("#help_overlay").display is False
        assert app.is_running is True

        # Dead pane jump shows inline error notice without closing or marking read.
        await pilot.press("enter")
        assert tmux.jump_calls == ["%999"]
        assert app.is_running is True
        assert app.query_one("#notice").display is True
        assert "%999" in _notice_text(app)
        assert store.get(n_dead.id).is_read is False

        # Rotate to n_live and jump -> marks read and calls jump_to_pane("%4").
        await pilot.press("ctrl+n")
        assert app.current_id == n_live.id
        await pilot.press("enter")
        assert tmux.jump_calls == ["%999", "%4"]
        assert store.get(n_live.id).is_read is True


@pytest.mark.asyncio
async def test_external_delete_of_current_notification_handled_safely(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    n1 = store.insert("N1", "Body 1", now=base - 200.0)
    n2 = store.insert("N2", "Body 2", now=base - 100.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(56, 10)) as pilot:
        assert app.current_id == n2.id
        store.delete_ids([n2.id])
        app.reload_from_store()
        await pilot.pause()

        assert app.is_running is True
        assert app.current_id == n1.id
        assert "N1" in _header_text(app)

        store.delete_ids([n1.id])
        app.reload_from_store()
        await pilot.pause()
        assert app.is_running is False


@pytest.mark.asyncio
async def test_popup_mode_action_keys_work_and_unbound_key_dismisses(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    n1 = store.insert("P1", "\n".join(f"Line {i}" for i in range(25)), now=base - 200.0)
    store.insert("P2", "Body 2", now=base - 100.0)

    app = NotificationViewerApp(
        store, cfg, tmux, "/bin/tmux-notify", popup_mode=True
    )
    async with app.run_test(size=(56, 10)) as pilot:
        assert "M-z" not in _footer_text(app)
        assert "alt+z" not in _footer_text(app)

        # '?' opens help and 'escape' closes help without dismissing popup.
        await pilot.press("?")
        assert app.help_open is True
        assert "alt+z" not in _help_text(app)
        assert app.is_running is True
        await pilot.press("escape")
        assert app.help_open is False
        assert app.is_running is True

        # 'alt+z' in popup_mode is a no-op (neither resizes nor dismisses).
        await pilot.press("alt+z")
        assert tmux.resize_calls == []
        assert app.is_running is True

        # 'ctrl+n' rotates without dismissing.
        await pilot.press("ctrl+n")
        assert app.current_id == n1.id
        assert app.is_running is True

        # Inside pager mode, unbound keys do NOT dismiss.
        await pilot.press("p")
        assert app.paging is True
        await pilot.press("x")
        assert app.is_running is True
        await pilot.press("q")
        assert app.paging is False
        assert app.is_running is True

        # Mouse events must NOT dismiss.
        await pilot.click("#body_scroll")
        assert app.is_running is True

        # Unbound key outside pager/help immediately dismisses without archiving.
        await pilot.press("z")
        assert app.is_running is False

    assert len(store.list_active()) == 2

    for unbound in ("h", "x"):
        tmux_u = StubTmuxController(cfg)
        app_u = NotificationViewerApp(
            store, cfg, tmux_u, "/bin/tmux-notify", popup_mode=True
        )
        async with app_u.run_test(size=(56, 10)) as pilot_u:
            await pilot_u.press(unbound)
            assert app_u.is_running is False
        assert len(store.list_active()) == 2


@pytest.mark.asyncio
async def test_exit_race_safety_sigusr1_and_config_key_overrides(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(
        tmp_path,
        '[keys]\nnext = ["j"]\npage = ["f"]\nhide = ["x"]\n',
    )
    store = _make_store(cfg)
    base = time.time()

    # 1. Follow handoff: tracked pane changed from %9 to %10 -> exit must NOT clear @notify_open 0 or UI state.
    tmux_follow = StubTmuxController(cfg)
    tmux_follow.set_viewer_open(True, pane_id="%9")
    n1 = store.insert("One", "Body one", now=base - 300.0)
    store.insert("Two", "Body two", now=base - 200.0)

    app_follow = NotificationViewerApp(
        store, cfg, tmux_follow, "/bin/tmux-notify", pane_id="%9"
    )
    async with app_follow.run_test(size=(80, 12)) as pilot:
        await pilot.press("j")  # custom 'next' key
        assert app_follow.current_id == n1.id
        assert tmux_follow.ui_state is not None
        assert tmux_follow.ui_state.selected_id == n1.id

        # Simulate _transfer_viewer_to_window updating @notify_viewer_pane to %10 before killing %9.
        tmux_follow.tracked_pane_id = "%10"

    assert tmux_follow.viewer_open is True
    assert tmux_follow.ui_state is not None
    assert os.getpid() in tmux_follow.pid_unregistered

    # 2. Matching pane_id + SIGUSR1 live signal + custom hide key 'x' -> clears @notify_open 0.
    tmux_close = StubTmuxController(cfg)
    tmux_close.set_viewer_open(True, pane_id="%10")
    app_close = NotificationViewerApp(
        store, cfg, tmux_close, "/bin/tmux-notify", pane_id="%10"
    )
    async with app_close.run_test(size=(80, 12)) as pilot:
        # Custom help key check and custom hide/page check
        await pilot.press("?")
        assert "j" in _help_text(app_close)
        assert "f" in _help_text(app_close)
        await pilot.press("x")
        assert app_close.help_open is False
        assert app_close.is_running is True

        n3 = store.insert("Signaled", "Live via SIGUSR1", now=base - 100.0)
        os.kill(os.getpid(), signal.SIGUSR1)
        await pilot.pause()
        assert app_close.current_id == n3.id

        await pilot.press("x")
        assert app_close.is_running is False
        assert tmux_close.viewer_open is False
        assert tmux_close.ui_state is None


@pytest.mark.asyncio
async def test_untrusted_markup_empty_body_and_chord_variants(tmp_path: Path) -> None:
    cfg = _make_cfg(tmp_path, "[retention]\nauto_archive_hours = 0\n")
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    # Older than 1 day -> MM-DD HH:MM; markup brackets in title & body must not crash.
    n_old = store.insert(
        "[red]--history[/]",
        "",
        now=base - 2 * 86400.0,
    )
    n_brk = store.insert(
        "Bracketed",
        "[bold]Hello[/] [1/2] world",
        now=base - 60.0,
    )

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(80, 12)) as pilot:
        assert app.current_id == n_brk.id
        assert "[bold]Hello[/] [1/2] world" in _body_text(app)
        assert _overflow_widget(app).display is False

        await pilot.press("ctrl+n")
        assert app.current_id == n_old.id
        hdr_old = _header_text(app)
        assert "[red]--history[/]" in hdr_old
        assert "-" in hdr_old  # MM-DD HH:MM date prefix for older-than-today item
        assert _overflow_widget(app).display is False

        # Test alt+shift+e archives all and closes cleanly.
        await pilot.press("alt+shift+e")
        assert store.list_active() == []
        assert app.is_running is False


@pytest.mark.asyncio
async def test_follow_ui_state_restore_empty_startup_and_external_delete_while_paging(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)

    # Empty store on startup exits cleanly and sets @notify_open 0.
    tmux_empty = StubTmuxController(cfg)
    tmux_empty.set_viewer_open(True, pane_id="%9")
    app_empty = NotificationViewerApp(
        store, cfg, tmux_empty, "/bin/tmux-notify", pane_id="%9"
    )
    async with app_empty.run_test(size=(56, 10)):
        assert app_empty.is_running is False
    assert tmux_empty.viewer_open is False

    # Restore ViewerUIState (from --follow handoff) while paging & window_expanded.
    base = time.time()
    n1 = store.insert("One", "\n".join(f"L{i}" for i in range(30)), now=base - 200.0)
    n2 = store.insert("Two", "Short body", now=base - 100.0)

    tmux = StubTmuxController(cfg)
    tmux.set_viewer_open(True, pane_id="%12")
    tmux.save_ui_state(
        ViewerUIState(
            selected_id=n1.id,
            paging=True,
            window_expanded=True,
            saved_geometry=(100, 0, 56, 10),
        )
    )

    app = NotificationViewerApp(
        store, cfg, tmux, "/bin/tmux-notify", pane_id="%12", client_width=100
    )
    async with app.run_test(size=(80, 20)) as pilot:
        assert app.current_id == n1.id
        assert app.paging is True
        assert app.window_expanded is True

        # Pager down/up/backspace/alt+greater_than_sign/alt+less_than_sign
        scroll = app.query_one("#body_scroll")
        await pilot.press("down")
        assert scroll.scroll_y > 0
        await pilot.press("up")
        assert scroll.scroll_y == 0
        await pilot.press("alt+greater_than_sign")
        assert scroll.scroll_y == scroll.max_scroll_y
        await pilot.press("backspace")
        assert scroll.scroll_y < scroll.max_scroll_y
        await pilot.press("alt+less_than_sign")
        assert scroll.scroll_y == 0

        # External deletion of currently viewed n1 while paging transitions safely to n2!
        store.delete_ids([n1.id])
        app.reload_from_store()
        await pilot.pause()
        assert app.is_running is True
        assert app.current_id == n2.id
        assert app.paging is False
        assert tmux.resize_calls == [("%12", False, (100, 0, 56, 10))]


def test_expand_key_spec_handles_shift_case_and_punctuation_aliases() -> None:
    assert {"ctrl+shift+e", "ctrl+shift+E", "ctrl+E"} <= _expand_key_spec(
        "ctrl+shift+e"
    )
    assert {"alt+shift+e", "alt+shift+E", "alt+E"} <= _expand_key_spec(
        "alt+shift+e"
    )
    assert {"alt+E", "alt+shift+e", "alt+shift+E"} <= _expand_key_spec("alt+E")
    assert {"ctrl+E", "ctrl+shift+e", "ctrl+shift+E"} <= _expand_key_spec("ctrl+E")
    assert {"shift+e", "shift+E", "E"} <= _expand_key_spec("shift+e")

    assert {"question_mark", "?"} <= _expand_key_spec("question_mark")
    assert {"?", "question_mark"} <= _expand_key_spec("?")
    assert {"less_than_sign", "<"} <= _expand_key_spec("less_than_sign")
    assert {"greater_than_sign", ">"} <= _expand_key_spec("greater_than_sign")
    assert {"alt+<", "alt+less_than_sign"} <= _expand_key_spec("alt+<")
    assert {"alt+less_than_sign", "alt+<"} <= _expand_key_spec("alt+less_than_sign")

    # Lowercase / non-shifted variants must remain distinct.
    assert _expand_key_spec("e") == frozenset({"e"})
    assert _expand_key_spec("ctrl+e") == frozenset({"ctrl+e"})


@pytest.mark.asyncio
async def test_single_entry_shift_and_alias_config_overrides_match_equivalents(
    tmp_path: Path,
) -> None:
    # 1. archive_older = ["ctrl+shift+e"] matches a "ctrl+E" key event; help = ["question_mark"] matches "?".
    cfg1 = _make_cfg(
        tmp_path / "cfg1",
        '[keys]\narchive_older = ["ctrl+shift+e"]\nhelp = ["question_mark"]\n',
    )
    store1 = _make_store(cfg1)
    tmux1 = StubTmuxController(cfg1)
    base = time.time()
    store1.insert("Old1", "M1", now=base - 200.0)
    store1.insert("Old2", "M2", now=base - 100.0)

    app1 = NotificationViewerApp(store1, cfg1, tmux1, "/bin/tmux-notify")
    async with app1.run_test(size=(80, 12)) as pilot1:
        await pilot1.press("?")
        assert app1.help_open is True
        await pilot1.press("?")
        assert app1.help_open is False

        await pilot1.press("ctrl+E")
        assert store1.list_active() == []
        assert app1.is_running is False

    # 2. archive_all = ["alt+E"] matches an "alt+shift+e" key event.
    cfg2 = _make_cfg(
        tmp_path / "cfg2",
        '[keys]\narchive_all = ["alt+E"]\n',
    )
    store2 = _make_store(cfg2)
    tmux2 = StubTmuxController(cfg2)
    store2.insert("All1", "M1", now=base - 200.0)
    store2.insert("All2", "M2", now=base - 100.0)

    app2 = NotificationViewerApp(store2, cfg2, tmux2, "/bin/tmux-notify")
    async with app2.run_test(size=(80, 12)) as pilot2:
        await pilot2.press("alt+shift+e")
        assert store2.list_active() == []
        assert app2.is_running is False


@pytest.mark.asyncio
async def test_urgent_notifications_sort_first_render_badge_and_sync_urgent_count(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    # Older urgent notification + newer normal "done" notification.
    n_urgent = store.insert(
        "Approval Needed",
        "Proceed with migration?",
        tags=("urgent",),
        now=base - 200.0,
    )
    n_normal = store.insert(
        "Build Done",
        "All tests passed",
        now=base - 100.0,
    )

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(80, 12)) as pilot:
        # Urgent item is prioritized at index 0 ahead of newer normal notification.
        assert app.current_id == n_urgent.id
        hdr = _header_text(app)
        assert "[URGENT]" in hdr
        assert "Approval Needed" in hdr
        assert "2 unread (1 urgent)" in hdr
        assert app.query_one("#header").has_class("urgent") is True
        assert tmux.badge_calls[-1] == 2
        assert tmux.urgent_badge_calls[-1] == 1

        # Rotating past the urgent item marks it read, drops @notify_urgent to 0,
        # moves to the normal item, and clears the .urgent header highlight.
        await pilot.press("ctrl+n")
        assert app.current_id == n_normal.id
        hdr_norm = _header_text(app)
        assert "[URGENT]" not in hdr_norm
        assert "Build Done" in hdr_norm
        assert app.query_one("#header").has_class("urgent") is False
        assert tmux.badge_calls[-1] == 1
        assert tmux.urgent_badge_calls[-1] == 0

        # Arrival of a new urgent notification immediately jumps to top & highlights.
        n_urgent2 = store.insert(
            "Permission Gate",
            "Approve unsandboxed command?",
            tags=("urgent",),
            now=base - 50.0,
        )
        app.reload_from_store()
        await pilot.pause()
        assert app.current_id == n_urgent2.id
        assert "[URGENT]" in _header_text(app)
        assert app.query_one("#header").has_class("urgent") is True
        assert tmux.urgent_badge_calls[-1] == 1

        # Arrival of a passive normal notification does NOT displace an unread urgent item.
        store.insert("Routine Done", "Completed cleanly", now=base - 10.0)
        app.reload_from_store()
        await pilot.pause()
        assert app.current_id == n_urgent2.id
        assert "[URGENT]" in _header_text(app)
        assert tmux.badge_calls[-1] == 3
        assert tmux.urgent_badge_calls[-1] == 1


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
@pytest.mark.asyncio
async def test_notify_read_arrival_reloads_silently_without_jumping_selection(
    tmp_path: Path,
) -> None:
    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    n_first = store.insert("First", "Old read item", now=base - 200.0)
    n_second = store.insert("Second", "Currently viewed", now=base - 100.0)
    store.mark_read(n_first.id, now=base - 150.0)
    store.mark_read(n_second.id, now=base - 90.0)

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(80, 12)) as pilot:
        # Navigate onto n_first (index 1 in read list).
        await pilot.press("ctrl+n")
        assert app.current_id == n_first.id

        # A NOTIFY_READ arrival enters the read list without yanking current_id.
        n_read = store.insert(
            "Uncertain", "Maybe internal", now=base - 10.0, is_read=True
        )
        app.reload_from_store()
        await pilot.pause()
        assert app.current_id == n_first.id
        assert app.pending_jump_to_latest is False
        assert any(item.id == n_read.id for item in app.queue)
        assert tmux.badge_calls[-1] == 0


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
@pytest.mark.asyncio
async def test_summary_banner_renders_when_present_and_hides_when_empty(
    tmp_path: Path,
) -> None:
    from textual.widgets import Static

    cfg = _make_cfg(tmp_path)
    store = _make_store(cfg)
    tmux = StubTmuxController(cfg)
    base = time.time()

    store.insert("Plain", "Raw body without summary", now=base - 200.0)
    store.insert(
        "Jetski Run Completed",
        "Workspace [ws]: done in 84s",
        summary="Notification filter: passed 251 tests, ready to commit.",
        now=base - 100.0,
    )

    app = NotificationViewerApp(store, cfg, tmux, "/bin/tmux-notify")
    async with app.run_test(size=(80, 14)) as pilot:
        banner = app.query_one("#summary_banner", Static)
        assert banner.display is True
        assert "Notification filter: passed 251 tests" in str(banner.render())

        # Rotate to notification without summary -> banner hides cleanly.
        await pilot.press("ctrl+n")
        assert banner.display is False
