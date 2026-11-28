from __future__ import annotations

from dataclasses import FrozenInstanceError
import os
from pathlib import Path

import pytest

from tmux_notify.config import (
    BehaviorConfig,
    GeometryConfig,
    KeysConfig,
    NotifyConfig,
    RetentionConfig,
    load_config,
    resolve_dimension,
)


def test_missing_config_returns_spec_defaults(tmp_path: Path) -> None:
    cfg = load_config(path=tmp_path / "missing.toml", env={"HOME": str(tmp_path)})

    assert isinstance(cfg, NotifyConfig)
    assert isinstance(cfg.behavior, BehaviorConfig)
    assert isinstance(cfg.geometry, GeometryConfig)
    assert isinstance(cfg.retention, RetentionConfig)
    assert isinstance(cfg.keys, KeysConfig)

    assert cfg.behavior.steal_focus is False
    assert cfg.behavior.follow_window is True
    assert cfg.behavior.auto_expand_window_on_page is False
    assert cfg.behavior.auto_expand_below_width == 120
    assert cfg.behavior.show_status_badge is True

    assert cfg.geometry.position == "top-right"
    assert (cfg.geometry.compact_width, cfg.geometry.compact_height) == (56, 10)
    assert cfg.geometry.expanded_width == "80%"
    assert cfg.geometry.expanded_height == "80%"
    assert cfg.geometry.history_width == "90%"
    assert cfg.geometry.history_height == "85%"

    assert (
        cfg.retention.auto_archive_hours,
        cfg.retention.max_age_days,
        cfg.retention.max_entries,
    ) == (24, 90, 2000)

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


def test_partial_override_and_single_string_key_normalization(tmp_path: Path) -> None:
    p = tmp_path / "config.toml"
    p.write_text(
        "[behavior]\n"
        "steal_focus = true\n"
        "auto_expand_below_width = 0\n"
        "[geometry]\n"
        'position = "centre"\n'
        "expanded_width = 100\n"
        "[retention]\n"
        "auto_archive_hours = 0\n"
        "max_age_days = 7.5\n"
        "[keys]\n"
        'archive = "x"\n'
        'next = ["j", "down"]\n'
        'history_delete_selected = "delete"\n',
        encoding="utf-8",
    )
    cfg = load_config(path=p, env={"HOME": str(tmp_path)})

    assert cfg.behavior.steal_focus is True
    assert cfg.behavior.follow_window is True
    assert cfg.behavior.auto_expand_below_width == 0
    assert cfg.geometry.position == "centre"
    assert cfg.geometry.expanded_width == 100
    assert cfg.geometry.compact_width == 56
    assert cfg.retention.auto_archive_hours == 0.0
    assert cfg.retention.max_age_days == 7.5
    assert cfg.keys.archive == ("x",)
    assert cfg.keys.next == ("j", "down")
    assert cfg.keys.history == ("ctrl+s",)
    assert cfg.keys.history_delete_selected == "delete"


def test_malformed_toml_and_invalid_values_warn_and_fallback(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    bad = tmp_path / "bad.toml"
    bad.write_text("[behavior\nnot valid toml", encoding="utf-8")
    cfg = load_config(path=bad, env={"HOME": str(tmp_path)})
    assert cfg.behavior.steal_focus is False
    assert "config" in capsys.readouterr().err.lower()

    weird = tmp_path / "weird.toml"
    weird.write_text(
        "[behavior]\n"
        "steal_focus = 1\n"
        "auto_expand_below_width = true\n"
        "[geometry]\n"
        'position = "mars"\n'
        "compact_width = -5\n"
        "compact_height = true\n"
        'expanded_width = "0%"\n'
        'expanded_height = "150%"\n'
        'history_width = "abc"\n'
        "[retention]\n"
        "auto_archive_hours = -1\n"
        "max_entries = -10\n"
        "max_age_days = 0\n"
        "[keys]\n"
        'archive = ""\n'
        "next = []\n"
        "prev = [123]\n"
        'history_delete_selected = ""\n',
        encoding="utf-8",
    )
    cfg2 = load_config(path=weird, env={"HOME": str(tmp_path)})
    err = capsys.readouterr().err
    assert "config" in err.lower()
    assert cfg2.behavior.steal_focus is False
    assert cfg2.behavior.auto_expand_below_width == 120
    assert cfg2.geometry.position == "top-right"
    assert cfg2.geometry.compact_width == 56
    assert cfg2.geometry.compact_height == 10
    assert cfg2.geometry.expanded_width == "80%"
    assert cfg2.geometry.expanded_height == "80%"
    assert cfg2.geometry.history_width == "90%"
    assert cfg2.retention.auto_archive_hours == 24
    assert cfg2.retention.max_entries == 2000
    assert cfg2.retention.max_age_days == 90
    assert cfg2.keys.archive == ("e",)
    assert cfg2.keys.next == ("ctrl+n", "tab")
    assert cfg2.keys.prev == ("ctrl+p", "shift+tab")
    assert cfg2.keys.history_delete_selected == "ctrl-delete"


def test_bool_is_rejected_for_int_and_float_fields(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    p = tmp_path / "bools.toml"
    p.write_text(
        "[retention]\n"
        "auto_archive_hours = false\n"
        "max_age_days = true\n"
        "max_entries = true\n",
        encoding="utf-8",
    )
    cfg = load_config(path=p, env={"HOME": str(tmp_path)})
    assert cfg.retention.auto_archive_hours == 24
    assert cfg.retention.max_age_days == 90
    assert cfg.retention.max_entries == 2000
    assert "config" in capsys.readouterr().err.lower()


def test_non_dict_section_warns_and_falls_back(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    p = tmp_path / "section.toml"
    p.write_text('behavior = "oops"\n', encoding="utf-8")
    cfg = load_config(path=p, env={"HOME": str(tmp_path)})
    assert cfg.behavior == BehaviorConfig()
    assert "config" in capsys.readouterr().err.lower()


def test_xdg_and_env_path_resolution(tmp_path: Path) -> None:
    home = tmp_path / "home"
    cfg_default = load_config(env={"HOME": str(home)})
    assert cfg_default.config_path == home / ".config" / "tmux-notify" / "config.toml"
    assert (
        cfg_default.db_path == home / ".local" / "share" / "tmux-notify" / "notifications.db"
    )
    assert (
        cfg_default.runtime_dir
        == Path(f"/tmp/runtime-{os.getuid()}") / "tmux-notify"
    )

    cfg_xdg = load_config(
        env={
            "HOME": str(home),
            "XDG_CONFIG_HOME": str(tmp_path / "xdg_cfg"),
            "XDG_DATA_HOME": str(tmp_path / "xdg_data"),
            "XDG_RUNTIME_DIR": str(tmp_path / "xdg_rt"),
        }
    )
    assert cfg_xdg.config_path == tmp_path / "xdg_cfg" / "tmux-notify" / "config.toml"
    assert cfg_xdg.db_path == tmp_path / "xdg_data" / "tmux-notify" / "notifications.db"
    assert cfg_xdg.runtime_dir == tmp_path / "xdg_rt" / "tmux-notify"

    custom_cfg = tmp_path / "custom.toml"
    custom_cfg.write_text("[behavior]\nsteal_focus = true\n", encoding="utf-8")
    cfg_env = load_config(
        env={
            "HOME": str(home),
            "XDG_CONFIG_HOME": str(tmp_path / "xdg_cfg"),
            "XDG_DATA_HOME": str(tmp_path / "xdg_data"),
            "XDG_RUNTIME_DIR": str(tmp_path / "xdg_rt"),
            "TMUX_NOTIFY_CONFIG": str(custom_cfg),
            "TMUX_NOTIFY_DB": str(tmp_path / "override.db"),
            "TMUX_NOTIFY_RUNTIME_DIR": str(tmp_path / "override_rt"),
        }
    )
    assert cfg_env.config_path == custom_cfg
    assert cfg_env.db_path == tmp_path / "override.db"
    assert cfg_env.runtime_dir == tmp_path / "override_rt"
    assert cfg_env.behavior.steal_focus is True

    explicit_cfg = tmp_path / "explicit.toml"
    cfg_arg = load_config(
        path=explicit_cfg,
        env={"HOME": str(home), "TMUX_NOTIFY_CONFIG": str(custom_cfg)},
    )
    assert cfg_arg.config_path == explicit_cfg


def test_resolve_dimension_percent_and_clamping() -> None:
    assert resolve_dimension("80%", 200) == 160
    assert resolve_dimension(56, 40) == 40
    assert resolve_dimension("10%", 5, minimum=3) == 3
    assert resolve_dimension("29%", 100) == 29
    assert resolve_dimension("120", 200) == 120
    assert resolve_dimension("120", 80) == 80


def test_dataclasses_are_frozen(tmp_path: Path) -> None:
    cfg = load_config(path=tmp_path / "missing.toml", env={"HOME": str(tmp_path)})
    with pytest.raises(FrozenInstanceError):
        cfg.behavior.steal_focus = True  # type: ignore[misc]
