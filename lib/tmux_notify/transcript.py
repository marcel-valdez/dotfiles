"""Bounded tail-seeking conversation transcript extractor for Stage 2 classification.

Reads at most a bounded byte window from the end of a JSONL conversation
transcript (avoiding full-file loads on 100+ MB logs), strips low-signal tool
output and ambient memory injections, merges optional final turn text from the
producer, and formats a compact chronological excerpt for prompt-only
classification.

Usage Example:
    >>> from tmux_notify.transcript import is_valid_conversation_id
    >>> is_valid_conversation_id("9afa9f35-5bfe-4b75-b427-aebd741e15d5")
    True
"""

from __future__ import annotations

from collections.abc import Sequence
import json
from pathlib import Path
import re

from tmux_notify.sanitize import sanitize_text

_CONVERSATION_ID_RE = re.compile(r"^[A-Za-z0-9_-]{8,64}$")
_SGR_RE = re.compile(r"\x1b\[[0-9;:]*m")

_DEFAULT_TAIL_BYTES = 262144
_DEFAULT_MAX_MESSAGES = 8
_DEFAULT_MAX_CHARS = 3000
_PER_MESSAGE_CHAR_LIMIT = 600


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
def is_valid_conversation_id(conversation_id: str | None) -> bool:
    """Return True iff *conversation_id* matches the safe identifier pattern.

    Args:
        conversation_id: Candidate conversation identifier string or ``None``.

    Returns:
        ``True`` when the identifier contains only safe slug/UUID characters
        (length 8–64) and cannot traverse paths or inject shell tokens.

    Usage Example:
        >>> is_valid_conversation_id("conv_2026_12_02")
        True
        >>> is_valid_conversation_id("../etc/passwd")
        False
    """
    if not conversation_id or not isinstance(conversation_id, str):
        return False
    return bool(_CONVERSATION_ID_RE.fullmatch(conversation_id))


def _expand_home(raw_path: str, home_dir: Path | None) -> Path:
    base = home_dir if home_dir is not None else Path.home()
    if raw_path == "~":
        return base
    if raw_path.startswith("~/"):
        return base / raw_path[2:]
    return Path(raw_path)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
def resolve_transcript_path(
    *,
    transcript_path: str | None = None,
    conversation_id: str | None = None,
    path_templates: Sequence[str] = (),
    home_dir: Path | None = None,
) -> Path | None:
    """Resolve an existing transcript file path from explicit path or templates.

    Args:
        transcript_path: Explicit transcript file path supplied by the producer.
        conversation_id: Conversation identifier used to expand configured
            ``path_templates`` when *transcript_path* is absent or missing.
        path_templates: Ordered sequence of path templates containing
            ``{conversation_id}`` placeholders.
        home_dir: Optional home directory override for expanding ``~``.

    Returns:
        Existing regular ``Path`` to the transcript file, or ``None`` if not
        found or if *conversation_id* fails safe identifier validation.

    Usage Example:
        >>> resolve_transcript_path(conversation_id="../bad", path_templates=("~/{conversation_id}.jsonl",)) is None
        True
    """
    if transcript_path:
        explicit = _expand_home(transcript_path.strip(), home_dir)
        try:
            if explicit.is_file():
                return explicit
        except OSError:
            pass

    if not is_valid_conversation_id(conversation_id):
        return None

    assert conversation_id is not None
    for template in path_templates:
        if not template or "{conversation_id}" not in template:
            continue
        candidate_raw = template.replace("{conversation_id}", conversation_id)
        candidate = _expand_home(candidate_raw, home_dir)
        try:
            if candidate.is_file():
                return candidate
        except OSError:
            continue
    return None


def _clean_snippet(raw: str, max_len: int) -> str:
    cleaned = _SGR_RE.sub("", sanitize_text(raw)).strip()
    cleaned = re.sub(r"\s+", " ", cleaned)
    if len(cleaned) <= max_len:
        return cleaned
    suffix = "... [truncated]"
    if max_len <= len(suffix):
        return cleaned[:max_len]
    return cleaned[: max_len - len(suffix)].rstrip() + suffix


def _extract_tool_names(raw_tool_calls: object) -> list[str]:
    if not isinstance(raw_tool_calls, list):
        return []
    names: list[str] = []
    for entry in raw_tool_calls:
        if isinstance(entry, dict):
            name = entry.get("name")
            if isinstance(name, str) and name.strip():
                names.append(name.strip())
    return names


def _format_step_record(record: dict[str, object]) -> tuple[str, str] | None:
    """Convert one parsed JSONL transcript step into ``(role, formatted_line)``."""
    step_type = str(record.get("type") or "").upper()
    source = str(record.get("source") or "").upper()
    status = str(record.get("status") or "").upper()
    raw_content = record.get("content")
    content = raw_content if isinstance(raw_content, str) else ""
    raw_error = record.get("error")
    error_text = raw_error if isinstance(raw_error, str) else ""

    if step_type == "GENERIC":
        return None

    if step_type == "SYSTEM_MESSAGE":
        if "<memory>" in content or "The following is a <SYSTEM_MESSAGE>" in content:
            return None
        if not error_text:
            return None

    if step_type == "ERROR_MESSAGE" or status == "ERROR" or error_text.strip():
        body = _clean_snippet(error_text or content, _PER_MESSAGE_CHAR_LIMIT)
        return ("ERROR", f"[ERROR] {body}") if body else None

    if step_type == "USER_INPUT" or source == "USER":
        body = _clean_snippet(content, _PER_MESSAGE_CHAR_LIMIT)
        return ("USER", f"[USER] {body}") if body else None

    if step_type == "PLANNER_RESPONSE" or source == "MODEL":
        body = _clean_snippet(content, _PER_MESSAGE_CHAR_LIMIT)
        tool_names = _extract_tool_names(record.get("tool_calls"))
        tool_suffix = f" [tools: {', '.join(tool_names[:6])}]" if tool_names else ""
        if not body and not tool_suffix:
            return None
        text = f"[MODEL] {body}{tool_suffix}".strip()
        return ("MODEL", text)

    return None


def _read_tail_lines(path: Path, tail_bytes: int) -> list[str]:
    """Read at most *tail_bytes* from EOF, discarding any leading partial line."""
    try:
        size = path.stat().st_size
        if size <= 0:
            return []
        offset = max(0, size - max(1, tail_bytes))
        with path.open("rb") as fh:
            if offset > 0:
                fh.seek(offset)
            raw_bytes = fh.read(tail_bytes)
    except OSError:
        return []

    lines = raw_bytes.decode("utf-8", errors="replace").splitlines()
    if offset > 0 and lines:
        lines = lines[1:]
    return lines


def _truncate_tail_chars(entries: Sequence[str], max_chars: int) -> str:
    """Join *entries* from newest backward so the total fits within *max_chars*."""
    if max_chars <= 0:
        return ""
    kept_reversed: list[str] = []
    remaining = max_chars
    for line in reversed(entries):
        cost = len(line) + (1 if kept_reversed else 0)
        if cost <= remaining:
            kept_reversed.append(line)
            remaining -= cost
        else:
            if not kept_reversed:
                kept_reversed.append(_clean_snippet(line, max_chars))
            break
    kept_reversed.reverse()
    return "\n".join(kept_reversed)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def load_recent_conversation_context(
    *,
    transcript_path: str | None = None,
    conversation_id: str | None = None,
    path_templates: Sequence[str] = (),
    final_output_text: str | None = None,
    tail_bytes: int = _DEFAULT_TAIL_BYTES,
    max_messages: int = _DEFAULT_MAX_MESSAGES,
    max_chars: int = _DEFAULT_MAX_CHARS,
    home_dir: Path | None = None,
) -> str | None:
    """Extract a bounded recent conversation excerpt for notification classification.

    Reads only the trailing *tail_bytes* window of the resolved JSONL transcript
    (never loading an unbounded file into memory), keeps user, model, and error
    turns while skipping raw tool output and ambient memory injections, and
    merges optional *final_output_text* when not already present in the last
    model turn.

    Args:
        transcript_path: Explicit path to a JSONL transcript file.
        conversation_id: Safe conversation identifier for template lookup.
        path_templates: Ordered path templates containing ``{conversation_id}``.
        final_output_text: Optional final turn text provided directly by the
            producer hook to guard against transcript flush lag.
        tail_bytes: Maximum bytes read from the end of the transcript file.
        max_messages: Maximum number of recent turns retained.
        max_chars: Maximum total characters returned.
        home_dir: Optional home directory override for expanding ``~``.

    Returns:
        Compact multi-line excerpt string, or ``None`` if no context exists.

    Usage Example:
        >>> load_recent_conversation_context(final_output_text="Ready for review.")
        '[MODEL (final)] Ready for review.'
    """
    formatted_turns: list[tuple[str, str]] = []
    resolved = resolve_transcript_path(
        transcript_path=transcript_path,
        conversation_id=conversation_id,
        path_templates=path_templates,
        home_dir=home_dir,
    )
    if resolved is not None:
        for raw_line in _read_tail_lines(resolved, tail_bytes):
            stripped = raw_line.strip()
            if not stripped:
                continue
            try:
                parsed = json.loads(stripped)
            except json.JSONDecodeError:
                continue
            if not isinstance(parsed, dict):
                continue
            turn = _format_step_record(parsed)
            if turn is not None:
                formatted_turns.append(turn)

    if max_messages > 0 and len(formatted_turns) > max_messages:
        formatted_turns = formatted_turns[-max_messages:]

    clean_final = (
        _clean_snippet(final_output_text, _PER_MESSAGE_CHAR_LIMIT)
        if final_output_text
        else ""
    )
    if clean_final:
        last_model_line = next(
            (line for role, line in reversed(formatted_turns) if role == "MODEL"),
            "",
        )
        if clean_final not in last_model_line:
            formatted_turns.append(("MODEL", f"[MODEL (final)] {clean_final}"))
            if max_messages > 0 and len(formatted_turns) > max_messages:
                formatted_turns = formatted_turns[-max_messages:]

    if not formatted_turns:
        return None

    return _truncate_tail_chars([line for _, line in formatted_turns], max_chars)
