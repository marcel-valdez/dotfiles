"""Terminal control-sequence sanitizer preserving valid ANSI SGR and UTF-8."""

from __future__ import annotations

import re

# Priority-ordered alternation: valid SGR is captured and preserved; all other
# OSC/DCS/CSI/VT escapes, C1 sequences, and C0/DEL control characters (except \n)
# are stripped cleanly.
_SANITIZE_RE = re.compile(
    "|".join(
        [
            r"(?P<sgr>\x1b\[[0-9;:]*m)",
            r"\x1b(?:\]|[PX^_])[^\x07\x1b\n]*(?:\x07|\x1b\\|\n|$)",
            r"\x1b\[[0-9;:?<=>!\"#$%&'()*+,-./]*[@-~]",
            r"\x1b[()*+./][@-~]",
            r"\x1b[\x20-\x7e]",
            r"\x1b",
            r"\x9b[0-9;:?<=>!\"#$%&'()*+,-./]*[@-~]",
            r"\x9d[^\x07\x1b\x9c\n]*(?:\x07|\x1b\\|\x9c|\n|$)",
            r"[\x00-\x09\x0b-\x1f\x7f\x80-\x9f]",
        ]
    )
)

_WHITESPACE_RE = re.compile(r"\s+")
_SGR_RE = re.compile(r"\x1b\[[0-9;:]*m")


def sanitize_text(raw: str) -> str:
    """Normalize line endings/tabs and strip unsafe control sequences, keeping SGR."""
    normalized = raw.replace("\r\n", "\n").replace("\r", "\n").replace("\t", "    ")
    return _SANITIZE_RE.sub(lambda m: m.group("sgr") or "", normalized)


def sanitize_title(raw: str) -> str:
    """Sanitize a notification title and collapse all whitespace to single spaces."""
    return _WHITESPACE_RE.sub(" ", sanitize_text(raw)).strip()


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def sanitize_plain_text(raw: str) -> str:
    """Strip all terminal escape sequences (including SGR) and collapse whitespace.

    Args:
        raw: Untrusted single- or multi-line plain-text string.

    Returns:
        Clean single-space-normalized plain text without ANSI escapes.

    Usage Example:
        >>> sanitize_plain_text("Filter: done.\\x1b[31m\\n")
        'Filter: done.'
    """
    return _WHITESPACE_RE.sub(" ", _SGR_RE.sub("", sanitize_text(raw))).strip()
