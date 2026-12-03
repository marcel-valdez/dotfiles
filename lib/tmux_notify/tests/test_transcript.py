"""Unit tests for bounded tail-seeking conversation transcript extraction."""

from __future__ import annotations

import json
from pathlib import Path

import pytest

from tmux_notify.transcript import (
    is_valid_conversation_id,
    load_recent_conversation_context,
    resolve_transcript_path,
)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
def test_valid_conversation_id_accepts_uuid_and_slugs() -> None:
    assert is_valid_conversation_id("9afa9f35-5bfe-4b75-b427-aebd741e15d5") is True
    assert is_valid_conversation_id("conv_2026_12_02") is True


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
@pytest.mark.parametrize(
    "bad_id",
    [
        None,
        "",
        "short",
        "../etc/passwd",
        "9afa9f35/../../secret",
        "conv;rm -rf /",
        "conv with space",
        "a" * 65,
    ],
)
def test_invalid_conversation_id_rejected(bad_id: str | None) -> None:
    assert is_valid_conversation_id(bad_id) is False


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
def test_resolve_transcript_path_rejects_traversal_id(tmp_path: Path) -> None:
    secret = tmp_path / "secret.jsonl"
    secret.write_text('{"type":"USER_INPUT","content":"leak"}\n', encoding="utf-8")
    template = str(tmp_path / "{conversation_id}.jsonl")

    assert (
        resolve_transcript_path(
            conversation_id="../secret",
            path_templates=(template,),
            home_dir=tmp_path,
        )
        is None
    )


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def test_resolve_transcript_path_prefers_explicit_over_template(tmp_path: Path) -> None:
    explicit = tmp_path / "explicit.jsonl"
    explicit.write_text("", encoding="utf-8")
    templated = tmp_path / "9afa9f35-5bfe-4b75-b427-aebd741e15d5.jsonl"
    templated.write_text("", encoding="utf-8")

    found = resolve_transcript_path(
        transcript_path=str(explicit),
        conversation_id="9afa9f35-5bfe-4b75-b427-aebd741e15d5",
        path_templates=(str(tmp_path / "{conversation_id}.jsonl"),),
        home_dir=tmp_path,
    )
    assert found == explicit


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def test_load_recent_context_seeks_tail_filters_noise_and_caps_messages(
    tmp_path: Path,
) -> None:
    transcript = tmp_path / "transcript.jsonl"
    lines: list[str] = []
    # Write >400 KiB of old GENERIC noise at the start so a 64 KiB tail seek
    # lands strictly mid-file and exercises partial leading-line discard.
    filler = "x" * 1024
    for idx in range(420):
        lines.append(
            json.dumps(
                {
                    "step_index": idx,
                    "source": "MODEL",
                    "type": "GENERIC",
                    "status": "DONE",
                    "content": f"old noise {idx} {filler}",
                }
            )
        )
    lines.extend(
        [
            json.dumps(
                {
                    "step_index": 500,
                    "source": "SYSTEM",
                    "type": "SYSTEM_MESSAGE",
                    "status": "DONE",
                    "content": "The following is a <SYSTEM_MESSAGE>\n<memory>noise</memory>",
                }
            ),
            json.dumps(
                {
                    "step_index": 501,
                    "source": "USER",
                    "type": "USER_INPUT",
                    "status": "DONE",
                    "content": "Run the S10 presubmit and wait for it.",
                }
            ),
            json.dumps(
                {
                    "step_index": 502,
                    "source": "MODEL",
                    "type": "PLANNER_RESPONSE",
                    "status": "DONE",
                    "thinking": "secret internal reasoning should be omitted",
                    "tool_calls": [{"name": "run_command"}],
                    "content": "Waiting for S10 Tier 1 presubmit (`task-186`) to complete.",
                }
            ),
            json.dumps(
                {
                    "step_index": 503,
                    "source": "SYSTEM",
                    "type": "ERROR_MESSAGE",
                    "status": "ERROR",
                    "error": "DEADLINE_EXCEEDED contacting presubmit service",
                }
            ),
        ]
    )
    transcript.write_text("\n".join(lines) + "\n", encoding="utf-8")

    excerpt = load_recent_conversation_context(
        transcript_path=str(transcript),
        tail_bytes=65536,
        max_messages=8,
        max_chars=3000,
    )
    assert excerpt is not None
    assert "old noise" not in excerpt
    assert "<memory>" not in excerpt
    assert "secret internal reasoning" not in excerpt
    assert "[USER] Run the S10 presubmit and wait for it." in excerpt
    assert "Waiting for S10 Tier 1 presubmit" in excerpt
    assert "run_command" in excerpt
    assert "[ERROR] DEADLINE_EXCEEDED contacting presubmit service" in excerpt


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def test_load_recent_context_merges_and_deduplicates_final_output(
    tmp_path: Path,
) -> None:
    transcript = tmp_path / "transcript.jsonl"
    transcript.write_text(
        json.dumps(
            {
                "step_index": 1,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "status": "DONE",
                "content": "Done implementing changes. Ready for your review.",
            }
        )
        + "\n",
        encoding="utf-8",
    )

    # Identical final_output_text is not duplicated.
    same = load_recent_conversation_context(
        transcript_path=str(transcript),
        final_output_text="Done implementing changes. Ready for your review.",
    )
    assert same is not None
    assert same.count("Done implementing changes. Ready for your review.") == 1

    # Newer final_output_text (flush lag) is appended.
    newer = load_recent_conversation_context(
        transcript_path=str(transcript),
        final_output_text="Please run gcert in your terminal to continue.",
    )
    assert newer is not None
    assert "Please run gcert in your terminal to continue." in newer


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def test_load_recent_context_respects_max_chars_and_handles_missing_file() -> None:
    only_final = load_recent_conversation_context(
        transcript_path="/nonexistent/path/transcript.jsonl",
        final_output_text="A" * 500,
        max_chars=120,
    )
    assert only_final is not None
    assert len(only_final) <= 120

    empty = load_recent_conversation_context(
        transcript_path="/nonexistent/path/transcript.jsonl",
        final_output_text="   ",
    )
    assert empty is None


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_load_conversation_context_extracts_latest_explicit_user_request_ignoring_stale_turn_zero(
    tmp_path: Path,
) -> None:
    from tmux_notify.transcript import load_conversation_context

    tpath = tmp_path / "multi_topic.jsonl"
    records = [
        {
            "step_index": 0,
            "source": "USER_EXPLICIT",
            "type": "USER_INPUT",
            "content": "<USER_REQUEST>\nFix weird manpage formatting from 5 days ago.\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\ntime\n</ADDITIONAL_METADATA>",
        },
        {
            "step_index": 1,
            "source": "MODEL",
            "type": "PLANNER_RESPONSE",
            "content": "Updated MANPAGER.",
        },
        {
            "step_index": 20,
            "source": "USER_EXPLICIT",
            "type": "USER_INPUT",
            "content": "<USER_REQUEST>\nAdd a 1-sentence notification summarizer with evalin tests.\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\nlocal time\n</ADDITIONAL_METADATA>",
        },
        {
            "step_index": 21,
            "source": "MODEL",
            "type": "PLANNER_RESPONSE",
            "content": "Implemented summarizer and ran all unit tests.",
        },
    ]
    tpath.write_text(
        "\n".join(json.dumps(r) for r in records) + "\n", encoding="utf-8"
    )

    ctx = load_conversation_context(transcript_path=str(tpath))
    assert ctx.latest_user_request is not None
    assert "1-sentence notification summarizer" in ctx.latest_user_request
    assert "manpage" not in ctx.latest_user_request
    assert "<USER_REQUEST>" not in ctx.latest_user_request
    assert "<ADDITIONAL_METADATA>" not in ctx.latest_user_request
    assert ctx.recent_excerpt is not None
    assert "Implemented summarizer" in ctx.recent_excerpt
