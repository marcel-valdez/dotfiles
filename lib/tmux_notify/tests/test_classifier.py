"""Unit tests for Stage 1 deterministic rules and Stage 2 Flash-Lite classifier."""

from __future__ import annotations

import json
import os
from pathlib import Path
import stat
import subprocess
import tempfile
import time

import pytest

from tmux_notify.classifier import (
    IngestionDecision,
    NotificationContext,
    build_classifier_argv,
    build_classifier_prompt,
    classify_with_flash_lite,
    decide_ingestion,
    evaluate_rules,
    parse_classifier_output,
    rules_need_origin,
    rules_need_pane,
    rules_need_session,
    rules_need_window,
    validate_delivery_tier,
)
from tmux_notify.config import (
    ClassifierConfig,
    FilterRule,
    load_config,
)


def test_stage1_prefix_rule_archives_gtd_inbox_title_and_message() -> None:
    rules = (FilterRule(name="gtd-pulse", prefix="gtd-inbox", action="archive"),)

    title_hit = evaluate_rules(
        NotificationContext(title="gtd-inbox: processed 3 items", message="ok"),
        rules,
    )
    assert title_hit == IngestionDecision(
        archived=True,
        is_read=False,
        tags=(),
        decided_by="rule:gtd-pulse",
        classification="SILENT_ARCHIVE",
    )

    # Case-insensitive by default and resilient to ANSI SGR styling & leading whitespace.
    msg_hit = evaluate_rules(
        NotificationContext(
            title="Knock",
            message="\n  \x1b[32mGTD-Inbox\x1b[0m: pulse complete",
        ),
        rules,
    )
    assert msg_hit is not None
    assert msg_hit.archived is True

    miss = evaluate_rules(
        NotificationContext(title="Build", message="Something gtd-inbox later"),
        rules,
    )
    assert miss is None


def test_stage1_title_and_message_prefix_and_case_sensitivity() -> None:
    rules = (
        FilterRule(
            name="exact-title",
            title_prefix="GTD-Inbox",
            case_sensitive=True,
            action="archive",
        ),
        FilterRule(
            name="msg-prefix",
            message_prefix="heartbeat:",
            action="archive",
        ),
    )

    assert (
        evaluate_rules(
            NotificationContext(title="gtd-inbox: lower", message="ok"), rules
        )
        is None
    )
    exact = evaluate_rules(
        NotificationContext(title="GTD-Inbox: exact", message="ok"), rules
    )
    assert exact is not None and exact.decided_by == "rule:exact-title"

    msg_only = evaluate_rules(
        NotificationContext(title="daemon", message="Heartbeat: alive"), rules
    )
    assert msg_only is not None and msg_only.decided_by == "rule:msg-prefix"


def test_stage1_regex_title_regex_and_message_regex_matchers() -> None:
    rules = (
        FilterRule(
            name="approval-needed",
            regex=r"approval\s+required|permission\s+needed",
            tags=("urgent",),
        ),
        FilterRule(
            name="title-re",
            title_regex=r"^gcert.*expir",
            tags=("urgent", "auth"),
        ),
        FilterRule(
            name="msg-re",
            message_regex=r"synced\s+\d+\s+items",
            action="archive",
        ),
    )

    urgent = evaluate_rules(
        NotificationContext(title="Jetski", message="Approval required to run rm"),
        rules,
    )
    assert urgent == IngestionDecision(
        archived=False,
        is_read=False,
        tags=("urgent",),
        decided_by="rule:approval-needed",
        classification="NOTIFY_URGENT",
    )

    auth = evaluate_rules(
        NotificationContext(title="gcert expiring soon", message="Run gcert"),
        rules,
    )
    assert auth is not None and auth.tags == ("urgent", "auth") and not auth.archived

    synced = evaluate_rules(
        NotificationContext(title="Status", message="Synced 12 items cleanly"),
        rules,
    )
    assert synced is not None and synced.archived is True


def test_stage1_session_window_pane_origin_matchers_and_and_conjunction() -> None:
    rules = (
        FilterRule(
            name="gtd-session-inbox",
            session="gtd",
            prefix="gtd-inbox",
            action="archive",
        ),
        FilterRule(
            name="window-by-name",
            window="inbox",
            action="archive",
        ),
        FilterRule(
            name="window-by-id",
            window="@9",
            tags=("urgent",),
        ),
        FilterRule(
            name="pane-exact",
            pane="%42",
            tags=("urgent",),
        ),
        FilterRule(
            name="regex-origins",
            session_regex=r"^prod-",
            window_regex=r"^deploy",
            pane_regex=r"^%\d+$",
            tags=("urgent",),
        ),
    )

    # AND conjunction: session='gtd' without prefix='gtd-inbox' must NOT match rule 1.
    assert (
        evaluate_rules(
            NotificationContext(
                title="Needs decision",
                message="Should I reschedule?",
                source_session="gtd",
            ),
            rules,
        )
        is None
    )

    # Both session='gtd' and prefix='gtd-inbox' -> matches rule 1.
    hit_gtd = evaluate_rules(
        NotificationContext(
            title="gtd-inbox update",
            message="done",
            source_session="gtd",
        ),
        rules,
    )
    assert hit_gtd is not None and hit_gtd.archived is True

    # Matches window by name and by ID.
    hit_win_name = evaluate_rules(
        NotificationContext(title="Pulse", message="ok", source_window_name="inbox"),
        rules,
    )
    assert hit_win_name is not None and hit_win_name.decided_by == "rule:window-by-name"

    hit_win_id = evaluate_rules(
        NotificationContext(title="Alert", message="ok", source_window_id="@9"),
        rules,
    )
    assert hit_win_id is not None and hit_win_id.tags == ("urgent",)

    # Matches pane exact.
    hit_pane = evaluate_rules(
        NotificationContext(title="Blocked", message="ok", source_pane="%42"),
        rules,
    )
    assert hit_pane is not None and hit_pane.decided_by == "rule:pane-exact"

    # Matches regex origin combination.
    hit_origin_re = evaluate_rules(
        NotificationContext(
            title="Push",
            message="Confirm rollout",
            source_session="prod-us",
            source_window_name="deploy-canary",
            source_pane="%7",
        ),
        rules,
    )
    assert hit_origin_re is not None and hit_origin_re.decided_by == "rule:regex-origins"


def test_stage1_first_matching_rule_wins_and_origin_predicates() -> None:
    rules = (
        FilterRule(name="urgent-override", prefix="gtd-inbox: blocked", tags=("urgent",)),
        FilterRule(name="archive-default", prefix="gtd-inbox", action="archive"),
    )
    res = evaluate_rules(
        NotificationContext(title="gtd-inbox: blocked on conflict", message="choose"),
        rules,
    )
    assert res is not None
    assert res.decided_by == "rule:urgent-override"
    assert res.archived is False
    assert res.tags == ("urgent",)

    assert rules_need_origin(rules) is False
    assert rules_need_session(rules) is False
    assert rules_need_window(rules) is False
    assert rules_need_pane(rules) is False
    assert rules_need_origin([FilterRule(pane="%1", action="archive")]) is True
    assert rules_need_pane([FilterRule(pane="%1", action="archive")]) is True
    assert rules_need_session([FilterRule(pane="%1", action="archive")]) is False
    assert rules_need_window([FilterRule(pane="%1", action="archive")]) is False
    assert rules_need_session([FilterRule(session_regex="^gtd", action="archive")]) is True
    assert rules_need_window([FilterRule(window_regex="bg", action="archive")]) is True


def test_stage2_disabled_classifier_returns_default_without_running() -> None:
    called = False

    def _boom(*_args):
        nonlocal called
        called = True
        raise AssertionError("runner must not be invoked when classifier is disabled")

    res = classify_with_flash_lite(
        NotificationContext(title="Done", message="Build finished"),
        ClassifierConfig(enabled=False),
        runner=_boom,
    )
    assert called is False
    assert res == IngestionDecision(
        archived=False,
        is_read=False,
        tags=(),
        decided_by="default",
        classification="NOTIFY_NORMAL",
    )


def test_stage2_prompt_and_argv_enforce_prompt_only_and_truncation() -> None:
    cfg = ClassifierConfig(
        enabled=True,
        cli_bin="/custom/cli",
        model="gemini-3.5-flash-lite",
        timeout_secs=2.5,
        max_input_chars=100,
    )
    prompt = build_classifier_prompt(
        NotificationContext(
            title="Question",
            message="x" * 250,
            source_session="work",
            source_window_name="agent",
            source_pane="%5",
        ),
        max_input_chars=100,
    )
    assert "Do NOT call any other tools" in prompt
    assert "finish tool" in prompt
    assert "session=work, window=agent, pane=%5" in prompt
    assert "... [truncated]" in prompt

    argv = build_classifier_argv(cfg, prompt)
    assert argv[0] == "/custom/cli"
    assert "--isolated_env" in argv
    assert "--include-default-customizations=false" in argv
    assert "--disable-slash-commands" in argv
    assert "--disable_telemetry" in argv
    assert "--output-format" in argv and "json" in argv
    assert "--json-schema" in argv
    assert "--print-timeout" in argv and "3s" in argv
    assert "--model" in argv and "gemini-3.5-flash-lite" in argv
    assert any(arg.startswith("--print=") for arg in argv)


@pytest.mark.parametrize(
    ("raw_stdout", "expected"),
    [
        ('{"structured_output": {"classification": "NOTIFY_URGENT"}}', "NOTIFY_URGENT"),
        ('{"structured_output": {"classification": "notify_normal"}}', "NOTIFY_NORMAL"),
        ('{"structured_output": {"classification": "NOTIFY_READ"}}', "NOTIFY_READ"),
        ('{"structured_output": "{\\"classification\\": \\"SILENT_ARCHIVE\\"}"}', "SILENT_ARCHIVE"),
        ('{"classification": "NOTIFY_URGENT"}', "NOTIFY_URGENT"),
        ('{"response": "{\\"classification\\": \\"NOTIFY_NORMAL\\"}"}', "NOTIFY_NORMAL"),
        (
            '{"status": "SUCCESS", "response": "```json\\n{\\"classification\\": \\"NOTIFY_URGENT\\"}\\n```"}',
            "NOTIFY_URGENT",
        ),
        ('```json\n{"classification": "SILENT_ARCHIVE"}\n```', "SILENT_ARCHIVE"),
        ('noise log line\n{"structured_output": {"classification": "NOTIFY_URGENT"}}\n', "NOTIFY_URGENT"),
        ('{"status": "ERROR", "error": "print_timeout", "response": "SILENT_ARCHIVE"}', None),
        (
            '{"status": "SUCCESS", "finished_reason": "print_timeout", "response": "SILENT_ARCHIVE"}',
            None,
        ),
        (
            '{"error": "quota", "structured_output": {"classification": "SILENT_ARCHIVE"}}',
            None,
        ),
        ("", None),
        ("not json", None),
        ('{"structured_output": {"classification": "bogus"}}', None),
    ],
)
def test_stage2_parse_classifier_output_variants(
    raw_stdout: str, expected: str | None
) -> None:
    assert parse_classifier_output(raw_stdout) == expected


def test_stage2_classifier_maps_urgent_normal_and_auto_archive_responses() -> None:
    seen: list[tuple[list[str], str, float]] = []

    def _make_runner(label: str):
        def _run(argv: list[str], cwd: str, timeout: float):
            seen.append((argv, cwd, timeout))
            return (0, json.dumps({"structured_output": {"classification": label}}), "")

        return _run

    ctx = NotificationContext(title="Agent", message="Need your approval to proceed")
    cfg = ClassifierConfig(enabled=True, timeout_secs=3.0)

    res_urgent = classify_with_flash_lite(ctx, cfg, runner=_make_runner("NOTIFY_URGENT"))
    assert res_urgent == IngestionDecision(
        archived=False,
        is_read=False,
        tags=("urgent",),
        decided_by="classifier",
        classification="NOTIFY_URGENT",
    )
    assert seen[-1][1] == tempfile.gettempdir()
    assert seen[-1][2] == 3.0

    res_normal = classify_with_flash_lite(ctx, cfg, runner=_make_runner("NOTIFY_NORMAL"))
    assert res_normal == IngestionDecision(
        archived=False,
        is_read=False,
        tags=(),
        decided_by="classifier",
        classification="NOTIFY_NORMAL",
    )

    res_archive = classify_with_flash_lite(ctx, cfg, runner=_make_runner("SILENT_ARCHIVE"))
    assert res_archive == IngestionDecision(
        archived=True,
        is_read=False,
        tags=(),
        decided_by="classifier",
        classification="SILENT_ARCHIVE",
    )

    # auto_archive_enabled=False downgrades LLM SILENT_ARCHIVE to NOTIFY_NORMAL unread.
    cfg_no_arch = ClassifierConfig(
        enabled=True, timeout_secs=3.0, auto_archive_enabled=False
    )
    res_downgraded = classify_with_flash_lite(
        ctx, cfg_no_arch, runner=_make_runner("SILENT_ARCHIVE")
    )
    assert res_downgraded == IngestionDecision(
        archived=False,
        is_read=False,
        tags=(),
        decided_by="classifier",
        classification="NOTIFY_NORMAL",
    )


def test_stage2_fail_soft_on_timeout_nonzero_bad_json_and_missing_binary(
    capsys: pytest.CaptureFixture[str],
) -> None:
    ctx = NotificationContext(title="Build", message="Finished")
    cfg = ClassifierConfig(enabled=True, timeout_secs=1.5)

    def _timeout_runner(argv, cwd, timeout):
        raise subprocess.TimeoutExpired(argv, timeout)

    res_to = classify_with_flash_lite(ctx, cfg, runner=_timeout_runner)
    assert res_to == IngestionDecision(
        archived=False,
        is_read=False,
        tags=(),
        decided_by="fallback",
        classification="NOTIFY_NORMAL",
    )
    assert "timed out" in capsys.readouterr().err.lower()

    res_rc = classify_with_flash_lite(
        ctx, cfg, runner=lambda *_a: (1, "", "auth failure")
    )
    assert res_rc.decided_by == "fallback" and res_rc.archived is False
    assert "exited with status 1" in capsys.readouterr().err.lower()

    res_bad = classify_with_flash_lite(
        ctx, cfg, runner=lambda *_a: (0, "garbage output", "")
    )
    assert res_bad.decided_by == "fallback" and res_bad.archived is False
    assert "invalid" in capsys.readouterr().err.lower()

    cfg_missing = ClassifierConfig(
        enabled=True, cli_bin="/nonexistent/tmux_notify_missing_cli", timeout_secs=1.0
    )
    res_missing = classify_with_flash_lite(ctx, cfg_missing)
    assert res_missing.decided_by == "fallback" and res_missing.archived is False
    assert "failed to execute" in capsys.readouterr().err.lower()


def test_stage2_real_subprocess_timeout_terminates_process_group_and_fails_soft(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    slow_script = tmp_path / "slow_classifier.sh"
    slow_script.write_text("#!/bin/sh\nsleep 30\n", encoding="utf-8")
    os.chmod(slow_script, stat.S_IRWXU)

    cfg = ClassifierConfig(
        enabled=True,
        cli_bin=str(slow_script),
        model="test-flash",
        timeout_secs=0.25,
    )
    t0 = time.monotonic()
    res = classify_with_flash_lite(
        NotificationContext(title="Slow", message="Check timeout"),
        cfg,
    )
    elapsed = time.monotonic() - t0
    assert res == IngestionDecision(
        archived=False,
        is_read=False,
        tags=(),
        decided_by="fallback",
        classification="NOTIFY_NORMAL",
    )
    assert elapsed < 2.0
    assert "timed out" in capsys.readouterr().err.lower()


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0002 NotificationRouter.classify/provides[2]@b851e045 positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0002 NotificationRouter.classify/provides[3]@7c9cf671 positive
def test_decide_ingestion_short_circuits_stage2_when_stage1_matches(
    tmp_path: Path,
) -> None:
    cfg_path = tmp_path / "config.toml"
    cfg_path.write_text(
        "[classifier]\n"
        "enabled = true\n"
        "[[rules]]\n"
        'name = "gtd"\n'
        'prefix = "gtd-inbox"\n'
        'action = "archive"\n',
        encoding="utf-8",
    )
    cfg = load_config(path=cfg_path, env={"HOME": str(tmp_path)})

    stage2_calls = 0

    def _fake_runner(argv, cwd, timeout):
        nonlocal stage2_calls
        stage2_calls += 1
        return (0, '{"structured_output": {"classification": "NOTIFY_URGENT"}}', "")

    # Stage 1 decisive match -> Stage 2 MUST NOT run.
    dec1 = decide_ingestion(
        NotificationContext(title="gtd-inbox: pulse", message="done"),
        cfg,
        classifier_runner=_fake_runner,
    )
    assert dec1.archived is True
    assert dec1.decided_by == "rule:gtd"
    assert stage2_calls == 0

    # Non-matching notification falls through to Stage 2.
    dec2 = decide_ingestion(
        NotificationContext(title="Agent", message="Need confirmation to deploy"),
        cfg,
        classifier_runner=_fake_runner,
    )
    assert dec2.archived is False
    assert dec2.tags == ("urgent",)
    assert dec2.decided_by == "classifier"
    assert stage2_calls == 1

    # Explicit --tag urgent bypasses Stage 2 so the LLM cannot auto-archive it.
    def _archive_runner(*_args):
        nonlocal stage2_calls
        stage2_calls += 1
        return (0, '{"structured_output": {"classification": "SILENT_ARCHIVE"}}', "")

    dec3 = decide_ingestion(
        NotificationContext(title="Cron", message="Ping check"),
        cfg,
        explicit_tags=("URGENT",),
        classifier_runner=_archive_runner,
    )
    assert dec3 == IngestionDecision(
        archived=False,
        is_read=False,
        tags=(),
        decided_by="explicit_tag",
        classification="NOTIFY_URGENT",
    )
    assert stage2_calls == 1


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0002 NotificationRouter.classify/provides[1]@a7ca6ddc positive
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0002 NotificationRouter.classify/provides[4]@1aca7887 positive
def test_four_tier_classification_prompt_transcript_and_precedence() -> None:
    prompt = build_classifier_prompt(
        NotificationContext(
            title="Jetski Run Completed",
            message="Workspace [ws]: done",
            transcript_excerpt="[MODEL] Waiting for S10 presubmit to finish.",
        )
    )
    assert "SILENT_ARCHIVE" in prompt
    assert "NOTIFY_READ" in prompt
    assert "NOTIFY_NORMAL" in prompt
    assert "NOTIFY_URGENT" in prompt
    assert "<conversation_tail>" in prompt
    assert "Waiting for S10 presubmit to finish." in prompt

    # Stage 1 action="read" maps directly to NOTIFY_READ without invoking model.
    read_rule = (FilterRule(name="ambiguous-read", prefix="sync:", action="read"),)
    hit = evaluate_rules(
        NotificationContext(title="sync: minor update", message="done"), read_rule
    )
    assert hit == IngestionDecision(
        archived=False,
        is_read=True,
        tags=(),
        decided_by="rule:ambiguous-read",
        classification="NOTIFY_READ",
    )

    # Stage 2 returns all four canonical labels cleanly.
    cfg = ClassifierConfig(enabled=True, timeout_secs=3.0)
    for label, exp_arch, exp_read, exp_tags in (
        ("SILENT_ARCHIVE", True, False, ()),
        ("NOTIFY_READ", False, True, ()),
        ("NOTIFY_NORMAL", False, False, ()),
        ("NOTIFY_URGENT", False, False, ("urgent",)),
    ):
        res = classify_with_flash_lite(
            NotificationContext(title="T", message="M"),
            cfg,
            runner=lambda *_a, _lbl=label: (
                0,
                json.dumps({"structured_output": {"classification": _lbl}}),
                "",
            ),
        )
        assert res.classification == label
        assert res.archived is exp_arch
        assert res.is_read is exp_read
        assert res.tags == exp_tags

    # Failure fails soft to NOTIFY_NORMAL.
    fallback = classify_with_flash_lite(
        NotificationContext(title="T", message="M"),
        cfg,
        runner=lambda *_a: (1, "", "boom"),
    )
    assert fallback.classification == "NOTIFY_NORMAL"
    assert fallback.archived is False
    assert fallback.is_read is False


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
# Verifies: docs/openspec/specs/agent-notification-filter/spec.md#req-0003 NotificationRouter.deliver/requires[1]@e0740869 negative
def test_validate_delivery_tier_rejects_unknown_tier() -> None:
    with pytest.raises(ValueError, match="Unsupported notification delivery tier"):
        validate_delivery_tier("INVALID_TIER")
