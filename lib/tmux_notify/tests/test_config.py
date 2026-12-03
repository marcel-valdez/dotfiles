from __future__ import annotations

from dataclasses import FrozenInstanceError
import os
from pathlib import Path

import pytest

from tmux_notify.config import (
    BehaviorConfig,
    ClassifierConfig,
    FilterRule,
    GeometryConfig,
    KeysConfig,
    NotifyConfig,
    RetentionConfig,
    load_config,
    normalize_tags,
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
    assert cfg.behavior.ignore_hidden_sessions is True
    assert cfg.behavior.ignore_session_prefixes == ("_",)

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


def test_hidden_session_config_valid_overrides(tmp_path: Path) -> None:
    cfg_list = tmp_path / "list.toml"
    cfg_list.write_text(
        "[behavior]\n"
        "ignore_hidden_sessions = false\n"
        'ignore_session_prefixes = ["_", "popup-"]\n',
        encoding="utf-8",
    )
    loaded = load_config(path=cfg_list, env={"HOME": str(tmp_path)})
    assert loaded.behavior.ignore_hidden_sessions is False
    assert loaded.behavior.ignore_session_prefixes == ("_", "popup-")

    cfg_single = tmp_path / "single.toml"
    cfg_single.write_text(
        '[behavior]\nignore_session_prefixes = "tmp_"\n',
        encoding="utf-8",
    )
    loaded_single = load_config(path=cfg_single, env={"HOME": str(tmp_path)})
    assert loaded_single.behavior.ignore_hidden_sessions is True
    assert loaded_single.behavior.ignore_session_prefixes == ("tmp_",)

    cfg_empty = tmp_path / "empty.toml"
    cfg_empty.write_text(
        "[behavior]\nignore_session_prefixes = []\n",
        encoding="utf-8",
    )
    loaded_empty = load_config(path=cfg_empty, env={"HOME": str(tmp_path)})
    assert loaded_empty.behavior.ignore_hidden_sessions is True
    assert loaded_empty.behavior.ignore_session_prefixes == ()


@pytest.mark.parametrize(
    "toml_line",
    [
        "ignore_hidden_sessions = 1",
        'ignore_hidden_sessions = "false"',
        'ignore_session_prefixes = ""',
        'ignore_session_prefixes = [""]',
        'ignore_session_prefixes = ["_", ""]',
        "ignore_session_prefixes = [123]",
        "ignore_session_prefixes = true",
    ],
)
def test_hidden_session_config_invalid_values_warn_and_fallback(
    tmp_path: Path, capsys: pytest.CaptureFixture[str], toml_line: str
) -> None:
    p = tmp_path / "bad_hidden.toml"
    p.write_text(f"[behavior]\n{toml_line}\n", encoding="utf-8")
    loaded = load_config(path=p, env={"HOME": str(tmp_path)})
    assert loaded.behavior.ignore_hidden_sessions is True
    assert loaded.behavior.ignore_session_prefixes == ("_",)
    assert "config" in capsys.readouterr().err.lower()


def test_rules_and_classifier_defaults_when_omitted(tmp_path: Path) -> None:
    cfg = load_config(path=tmp_path / "missing.toml", env={"HOME": str(tmp_path)})
    assert cfg.rules == ()
    assert cfg.classifier == ClassifierConfig()
    assert cfg.classifier.enabled is False
    assert cfg.classifier.model == "flash-lite"
    assert cfg.classifier.timeout_secs == 4.0
    assert cfg.classifier.max_input_chars == 1200
    assert cfg.classifier.auto_archive_enabled is True


def test_rules_and_classifier_valid_toml_loading(tmp_path: Path) -> None:
    cfg_path = tmp_path / "rules.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        'cli_bin = "~/bin/fake-cli"\n'
        'model = "flash_lite"\n'
        "timeout_secs = 2.5\n"
        "max_input_chars = 600\n"
        "auto_archive_enabled = false\n"
        "\n"
        "[[rules]]\n"
        'name = "gtd-inbox-archive"\n'
        'prefix = "gtd-inbox"\n'
        'session = "gtd"\n'
        'action = "archive"\n'
        "\n"
        "[[rules]]\n"
        'name = "urgent-approval"\n'
        'regex = "approval required"\n'
        'window = "agent"\n'
        'pane = "%7"\n'
        'tag = "URGENT"\n'
        "\n"
        "[[rules]]\n"
        'title_prefix = "GTD"\n'
        "case_sensitive = true\n"
        'tags = ["ops", "urgent", "OPS"]\n',
        encoding="utf-8",
    )
    cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})

    assert cfg.classifier.enabled is True
    assert cfg.classifier.cli_bin == str(tmp_path / "bin" / "fake-cli")
    assert cfg.classifier.model == "flash_lite"
    assert cfg.classifier.timeout_secs == 2.5
    assert cfg.classifier.max_input_chars == 600
    assert cfg.classifier.auto_archive_enabled is False

    assert len(cfg.rules) == 3
    assert cfg.rules[0] == FilterRule(
        name="gtd-inbox-archive",
        prefix="gtd-inbox",
        session="gtd",
        action="archive",
        tags=(),
    )
    assert cfg.rules[1] == FilterRule(
        name="urgent-approval",
        regex="approval required",
        window="agent",
        pane="%7",
        action="keep",
        tags=("urgent",),
    )
    assert cfg.rules[2] == FilterRule(
        name="",
        title_prefix="GTD",
        case_sensitive=True,
        action="keep",
        tags=("ops", "urgent"),
    )
    assert normalize_tags(["Urgent, ops", "urgent", "  "]) == ("urgent", "ops")


def test_invalid_rules_are_skipped_without_dropping_valid_rules(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    cfg_path = tmp_path / "mixed_rules.toml"
    cfg_path.write_text(
        # 1. Missing matchers -> skipped
        "[[rules]]\n"
        'name = "no-matcher"\n'
        'action = "archive"\n'
        # 2. Invalid regex -> skipped
        "[[rules]]\n"
        'name = "bad-regex"\n'
        'regex = "[unclosed"\n'
        'action = "archive"\n'
        # 3. Empty matcher string -> skipped (must not widen match scope)
        "[[rules]]\n"
        'name = "empty-prefix"\n'
        'prefix = ""\n'
        'session = "gtd"\n'
        'action = "archive"\n'
        # 4. Invalid action -> skipped
        "[[rules]]\n"
        'name = "bad-action"\n'
        'prefix = "x"\n'
        'action = "delete"\n'
        # 5. Missing action and tag -> skipped
        "[[rules]]\n"
        'name = "no-effect"\n'
        'prefix = "x"\n'
        # 6. Invalid tag type -> skipped
        "[[rules]]\n"
        'name = "bad-tag"\n'
        'prefix = "x"\n'
        "tag = 123\n"
        # 7. Unknown matcher key typo alongside valid matcher -> skipped (must not widen scope)
        "[[rules]]\n"
        'name = "typo-key"\n'
        'title = "gtd-inbox"\n'
        'session = "gtd"\n'
        'action = "archive"\n'
        # 8. Invalid non-bool case_sensitive -> skipped (must not widen case-sensitive rule)
        "[[rules]]\n"
        'name = "bad-case-sensitive"\n'
        'title_prefix = "GTD"\n'
        'case_sensitive = "true"\n'
        'action = "archive"\n'
        # 9. Valid rule survives
        "[[rules]]\n"
        'name = "valid"\n'
        'prefix = "gtd-inbox"\n'
        'action = "archive"\n',
        encoding="utf-8",
    )
    cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})
    err = capsys.readouterr().err
    assert "config warning" in err.lower()
    assert "unknown key" in err.lower()
    assert "case_sensitive" in err.lower()
    assert len(cfg.rules) == 1
    assert cfg.rules[0].name == "valid"


def test_invalid_rules_section_and_classifier_values_warn_and_fallback(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    cfg_path = tmp_path / "bad_cls.toml"
    cfg_path.write_text(
        'rules = "not-a-list"\n'
        "[classifier]\n"
        "enabled = 1\n"
        'cli_bin = ""\n'
        'model = ""\n'
        "timeout_secs = 0\n"
        "max_input_chars = true\n"
        'auto_archive_enabled = "yes"\n',
        encoding="utf-8",
    )
    cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})
    err = capsys.readouterr().err
    assert "config warning" in err.lower()
    assert cfg.rules == ()
    assert cfg.classifier == ClassifierConfig()


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def test_stage1_read_action_and_classifier_transcript_settings_parse(
    tmp_path: Path,
) -> None:
    cfg_path = tmp_path / "four_tier.toml"
    cfg_path.write_text(
        "[[rules]]\n"
        'name = "mark-ambiguous-read"\n'
        'prefix = "info-sync"\n'
        'action = "read"\n'
        "\n"
        "[classifier]\n"
        "enabled = true\n"
        "transcript_tail_bytes = 131072\n"
        "transcript_max_messages = 6\n"
        "transcript_max_chars = 2400\n"
        'transcript_path_templates = ["~/.logs/{conversation_id}/transcript.jsonl"]\n',
        encoding="utf-8",
    )
    cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})
    assert len(cfg.rules) == 1
    assert cfg.rules[0].action == "read"
    assert cfg.classifier.transcript_tail_bytes == 131072
    assert cfg.classifier.transcript_max_messages == 6
    assert cfg.classifier.transcript_max_chars == 2400
    assert cfg.classifier.transcript_path_templates == (
        "~/.logs/{conversation_id}/transcript.jsonl",
    )


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_summarizer_config_parses_all_summary_styles_and_defaults(
    tmp_path: Path,
) -> None:
    from tmux_notify.config import SummarizerConfig, SummaryStyle

    default_cfg = load_config(path=tmp_path / "missing.toml", env={"HOME": str(tmp_path)})
    assert default_cfg.summarizer == SummarizerConfig()
    assert default_cfg.summarizer.enabled is False
    assert default_cfg.summarizer.style is SummaryStyle.SHORT
    assert default_cfg.summarizer.timeout_secs == 12.0

    for raw_style, expected in (
        ("SHORTEST", SummaryStyle.SHORTEST),
        ("short", SummaryStyle.SHORT),
        ("Rich", SummaryStyle.RICH),
        ("PARAGRAPH", SummaryStyle.PARAGRAPH),
    ):
        cfg_path = tmp_path / f"sum_{raw_style}.toml"
        cfg_path.write_text(
            "[summarizer]\n"
            "enabled = true\n"
            'cli_bin = "~/bin/fake-llm"\n'
            'model = "gemini-3.5-flash-lite"\n'
            f'style = "{raw_style}"\n'
            "timeout_secs = 9.5\n",
            encoding="utf-8",
        )
        cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})
        assert cfg.summarizer.enabled is True
        assert cfg.summarizer.cli_bin == str(tmp_path / "bin" / "fake-llm")
        assert cfg.summarizer.model == "gemini-3.5-flash-lite"
        assert cfg.summarizer.style is expected
        assert cfg.summarizer.timeout_secs == 9.5


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_invalid_summarizer_style_and_fields_warn_and_fallback(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    from tmux_notify.config import SummaryStyle

    cfg_path = tmp_path / "bad_sum.toml"
    cfg_path.write_text(
        "[summarizer]\n"
        'enabled = "yes"\n'
        'cli_bin = ""\n'
        'model = ""\n'
        'style = "NOVEL"\n'
        "timeout_secs = -2\n",
        encoding="utf-8",
    )
    cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})
    err = capsys.readouterr().err.lower()
    assert "config warning" in err
    assert cfg.summarizer.enabled is False
    assert cfg.summarizer.style is SummaryStyle.SHORT
    assert cfg.summarizer.timeout_secs == 12.0
