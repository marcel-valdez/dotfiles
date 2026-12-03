"""TOML configuration loader, validation, and XDG path resolution."""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Set
from dataclasses import dataclass
from enum import Enum
import math
import os
from pathlib import Path
import re
import sys
from typing import TYPE_CHECKING, Any

from tmux_notify._compat import DATACLASS_SLOTS, tomllib

if TYPE_CHECKING:
    from typing import TypeGuard  # Python 3.10+; annotations are lazy.

VALID_POSITIONS: frozenset[str] = frozenset(
    {"top-right", "top-left", "bottom-right", "bottom-left", "centre"}
)
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
VALID_RULE_ACTIONS: frozenset[str] = frozenset({"keep", "archive", "read"})

DEFAULT_CLASSIFIER_CLI_BIN = "/google/bin/releases/jetski-devs/tools/cli"
DEFAULT_CLASSIFIER_MODEL = "flash-lite"
DEFAULT_SUMMARIZER_TIMEOUT_SECS = 12.0


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
class SummaryStyle(str, Enum):
    """Configurable verbosity levels for glanceable notification summaries.

    Levels map directly to cognitive reading-time budgets:
        - ``SHORTEST``: ~1.5s telegraphic headline (<=12 words, <=85 chars).
        - ``SHORT``: <=3s 1-sentence schema-first cue (<=16 words, <=110 chars).
        - ``RICH``: <=5-6s 1-sentence cue with counts/IDs (<=26 words, <=170 chars).
        - ``PARAGRAPH``: <=10s 2-3 sentence overview (<=55 words, <=340 chars).

    Usage Example:
        >>> SummaryStyle.SHORT.value
        'SHORT'
    """

    SHORTEST = "SHORTEST"
    SHORT = "SHORT"
    RICH = "RICH"
    PARAGRAPH = "PARAGRAPH"


VALID_SUMMARY_STYLES: frozenset[str] = frozenset(style.value for style in SummaryStyle)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def parse_summary_style(raw: str) -> SummaryStyle:
    """Parse a canonical ``SummaryStyle`` enum value case-insensitively.

    Args:
        raw: Candidate style name (e.g. ``"SHORT"``, ``"rich"``).

    Returns:
        Matching ``SummaryStyle`` member.

    Raises:
        ValueError: When *raw* is not one of the supported style names.

    Usage Example:
        >>> parse_summary_style("shortest")
        <SummaryStyle.SHORTEST: 'SHORTEST'>
    """
    normalized = raw.strip().upper()
    try:
        return SummaryStyle(normalized)
    except ValueError as exc:
        raise ValueError(
            f"Unsupported summary style {raw!r}; expected one of "
            f"{sorted(VALID_SUMMARY_STYLES)}"
        ) from exc

_PERCENT_RE = re.compile(r"^([+-]?(?:\d+(?:\.\d+)?|\.\d+))\s*%$")
_INT_RE = re.compile(r"^[+-]?\d+$")
_TAG_SPLIT_RE = re.compile(r"[\s,]+")


@dataclass(frozen=True, **DATACLASS_SLOTS)
class BehaviorConfig:
    """Behavior toggles for the notification viewer and status badge."""

    steal_focus: bool = False
    follow_window: bool = True
    auto_expand_window_on_page: bool = False
    auto_expand_below_width: int = 120
    show_status_badge: bool = True
    ignore_hidden_sessions: bool = True
    ignore_session_prefixes: tuple[str, ...] = ("_",)


@dataclass(frozen=True, **DATACLASS_SLOTS)
class GeometryConfig:
    """Pane placement and dimension preferences."""

    position: str = "top-right"
    compact_width: int = 56
    compact_height: int = 10
    expanded_width: str | int = "80%"
    expanded_height: str | int = "80%"
    history_width: str | int = "90%"
    history_height: str | int = "85%"


@dataclass(frozen=True, **DATACLASS_SLOTS)
class RetentionConfig:
    """Auto-archiving and hard retention limits."""

    auto_archive_hours: float = 24.0
    max_age_days: float = 90.0
    max_entries: int = 2000


@dataclass(frozen=True, **DATACLASS_SLOTS)
class KeysConfig:
    """Key bindings for the Textual viewer and fzf history browser."""

    next: tuple[str, ...] = ("ctrl+n", "tab")
    prev: tuple[str, ...] = ("ctrl+p", "shift+tab")
    page: tuple[str, ...] = ("ctrl+v", "p")
    expand_window: tuple[str, ...] = ("alt+z",)
    archive: tuple[str, ...] = ("e",)
    archive_read: tuple[str, ...] = ("ctrl+e",)
    archive_older: tuple[str, ...] = ("E", "ctrl+shift+e", "ctrl+E")
    archive_all: tuple[str, ...] = ("alt+E", "alt+shift+e")
    history: tuple[str, ...] = ("ctrl+s",)
    help: tuple[str, ...] = ("?",)
    hide: tuple[str, ...] = ("ctrl+g", "q", "escape")
    history_delete_selected: str = "ctrl-delete"
    history_delete_archived: str = "shift-delete"


@dataclass(frozen=True, **DATACLASS_SLOTS)
class FilterRule:
    """Deterministic Stage 1 ingestion rule loaded from ``[[rules]]`` TOML entries.

    All configured matcher fields on a rule are combined with logical AND.
    When a notification matches, the rule's ``action`` (``"archive"``,
    ``"read"``, or ``"keep"``) and ``tags`` (e.g. ``("urgent",)``) are applied
    immediately without invoking the Stage 2 LLM classifier.

    Usage Example:
        >>> rule = FilterRule(name="gtd-pulse", prefix="gtd-inbox", action="archive")
        >>> rule.action
        'archive'
    """

    name: str = ""
    prefix: str | None = None
    title_prefix: str | None = None
    message_prefix: str | None = None
    regex: str | None = None
    title_regex: str | None = None
    message_regex: str | None = None
    session: str | None = None
    session_regex: str | None = None
    window: str | None = None
    window_regex: str | None = None
    pane: str | None = None
    pane_regex: str | None = None
    case_sensitive: bool = False
    action: str = "keep"
    tags: tuple[str, ...] = ()


@dataclass(frozen=True, **DATACLASS_SLOTS)
class ClassifierConfig:
    """Configuration for the optional Stage 2 Flash-Lite classifier.

    Disabled by default (``enabled=False``) so standard ingestion has zero LLM
    latency. When enabled, notifications not decisively matched by Stage 1
    rules are classified with a strict bounded timeout and fail-soft fallback
    to normal unread.

    Usage Example:
        >>> cfg = ClassifierConfig(enabled=True, timeout_secs=3.0)
        >>> cfg.model
        'flash-lite'
    """

    enabled: bool = False
    cli_bin: str = DEFAULT_CLASSIFIER_CLI_BIN
    model: str = DEFAULT_CLASSIFIER_MODEL
    timeout_secs: float = 4.0
    max_input_chars: int = 1200
    auto_archive_enabled: bool = True
    transcript_tail_bytes: int = 262144
    transcript_max_messages: int = 8
    transcript_max_chars: int = 3000
    transcript_path_templates: tuple[str, ...] = ()


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
@dataclass(frozen=True, **DATACLASS_SLOTS)
class SummarizerConfig:
    """Configuration for the optional parallel Flash overview summarizer.

    Disabled by default (``enabled=False``) so standard ingestion has zero LLM
    latency. When enabled, notifications carrying conversation or transcript
    context generate a domain-anchored glanceable overview concurrently with
    Stage 2 classification (or solo on Stage 1 keep/urgent alerts), failing
    soft to an empty summary whenever endpoints are unreachable or invalid.

    Usage Example:
        >>> cfg = SummarizerConfig(enabled=True, style=SummaryStyle.SHORT)
        >>> cfg.timeout_secs
        12.0
    """

    enabled: bool = False
    cli_bin: str = DEFAULT_CLASSIFIER_CLI_BIN
    model: str = DEFAULT_CLASSIFIER_MODEL
    style: SummaryStyle = SummaryStyle.SHORT
    timeout_secs: float = DEFAULT_SUMMARIZER_TIMEOUT_SECS
    max_input_chars: int = 3000


@dataclass(frozen=True, **DATACLASS_SLOTS)
class NotifyConfig:
    """Top-level resolved configuration and runtime paths."""

    behavior: BehaviorConfig
    geometry: GeometryConfig
    retention: RetentionConfig
    keys: KeysConfig
    db_path: Path
    runtime_dir: Path
    config_path: Path
    rules: tuple[FilterRule, ...] = ()
    classifier: ClassifierConfig = ClassifierConfig()
    summarizer: SummarizerConfig = SummarizerConfig()


def normalize_tags(raw_tags: Iterable[str]) -> tuple[str, ...]:
    """Normalize, split, lowercase, and deduplicate notification tag tokens.

    Args:
        raw_tags: Iterable of tag strings (each may contain comma/whitespace
            separated tokens such as ``"urgent,build"``).

    Returns:
        Deduplicated tuple of canonical lowercase tag strings preserving order.

    Usage Example:
        >>> normalize_tags(["Urgent", "build, urgent", "  "])
        ('urgent', 'build')
    """
    normalized: list[str] = []
    seen: set[str] = set()
    for raw in raw_tags:
        for token in _TAG_SPLIT_RE.split(raw.strip()):
            clean = token.strip().lower()
            if clean and clean not in seen:
                seen.add(clean)
                normalized.append(clean)
    return tuple(normalized)


def _warn(message: str) -> None:
    sys.stderr.write(f"tmux-notify: config warning: {message}\n")


def _is_strict_int(value: object) -> TypeGuard[int]:
    return isinstance(value, int) and not isinstance(value, bool)


def _is_strict_number(value: object) -> bool:
    return (
        isinstance(value, (int, float))
        and not isinstance(value, bool)
        and math.isfinite(float(value))
    )


def _home_dir(env: Mapping[str, str]) -> Path:
    home = env.get("HOME")
    return Path(home) if home else Path.home()


def _expand_env_path(raw: str, env: Mapping[str, str]) -> Path:
    if raw == "~":
        return _home_dir(env)
    if raw.startswith("~/"):
        return _home_dir(env) / raw[2:]
    return Path(raw)


def _resolve_config_path(path: Path | None, env: Mapping[str, str]) -> Path:
    if path is not None:
        return Path(path)
    override = env.get("TMUX_NOTIFY_CONFIG")
    if override:
        return _expand_env_path(override, env)
    xdg_config = env.get("XDG_CONFIG_HOME")
    base = (
        _expand_env_path(xdg_config, env)
        if xdg_config
        else _home_dir(env) / ".config"
    )
    return base / "tmux-notify" / "config.toml"


def _resolve_db_path(env: Mapping[str, str]) -> Path:
    override = env.get("TMUX_NOTIFY_DB")
    if override:
        return _expand_env_path(override, env)
    xdg_data = env.get("XDG_DATA_HOME")
    base = (
        _expand_env_path(xdg_data, env)
        if xdg_data
        else _home_dir(env) / ".local" / "share"
    )
    return base / "tmux-notify" / "notifications.db"


def _resolve_runtime_dir(env: Mapping[str, str]) -> Path:
    override = env.get("TMUX_NOTIFY_RUNTIME_DIR")
    if override:
        return _expand_env_path(override, env)
    xdg_runtime = env.get("XDG_RUNTIME_DIR")
    base = (
        _expand_env_path(xdg_runtime, env)
        if xdg_runtime
        else Path(f"/tmp/runtime-{os.getuid()}")
    )
    return base / "tmux-notify"


def _get_section(data: Mapping[str, Any], name: str) -> Mapping[str, Any]:
    if name not in data:
        return {}
    raw = data[name]
    if not isinstance(raw, dict):
        _warn(f"section [{name}] must be a table; using defaults")
        return {}
    return raw


def _read_bool(section: Mapping[str, Any], key: str, default: bool) -> bool:
    if key not in section:
        return default
    val = section[key]
    if isinstance(val, bool):
        return val
    _warn(f"invalid boolean for '{key}' ({val!r}); using {default!r}")
    return default


def _read_int(
    section: Mapping[str, Any], key: str, default: int, *, minimum: int
) -> int:
    if key not in section:
        return default
    val = section[key]
    if _is_strict_int(val) and val >= minimum:
        return val
    _warn(f"invalid integer for '{key}' ({val!r}, expected >= {minimum}); using {default!r}")
    return default


def _read_float(
    section: Mapping[str, Any],
    key: str,
    default: float,
    *,
    minimum: float,
    inclusive: bool = True,
) -> float:
    if key not in section:
        return default
    val = section[key]
    if _is_strict_number(val):
        num = float(val)
        if (num >= minimum) if inclusive else (num > minimum):
            return num
    cmp_op = ">=" if inclusive else ">"
    _warn(
        f"invalid number for '{key}' ({val!r}, expected {cmp_op} {minimum}); using {default!r}"
    )
    return default


def _read_choice(
    section: Mapping[str, Any], key: str, default: str, *, choices: Set[str]
) -> str:
    if key not in section:
        return default
    val = section[key]
    if isinstance(val, str) and val in choices:
        return val
    _warn(f"invalid choice for '{key}' ({val!r}); using {default!r}")
    return default


def _is_valid_dimension(val: object) -> bool:
    if _is_strict_int(val):
        return val > 0
    if isinstance(val, str):
        s = val.strip()
        if match := _PERCENT_RE.match(s):
            pct = float(match.group(1))
            return math.isfinite(pct) and 0.0 < pct <= 100.0
        if _INT_RE.match(s):
            return int(s) > 0
    return False


def _read_dimension(
    section: Mapping[str, Any], key: str, default: str | int
) -> str | int:
    if key not in section:
        return default
    val = section[key]
    if _is_valid_dimension(val):
        return val.strip() if isinstance(val, str) else val
    _warn(f"invalid dimension for '{key}' ({val!r}); using {default!r}")
    return default


def _read_key_tuple(
    section: Mapping[str, Any], key: str, default: tuple[str, ...]
) -> tuple[str, ...]:
    if key not in section:
        return default
    val = section[key]
    if isinstance(val, str):
        if val:
            return (val,)
        _warn(f"empty key string for '{key}'; using {default!r}")
        return default
    if isinstance(val, list) and val and all(isinstance(k, str) and k for k in val):
        return tuple(val)
    _warn(f"invalid key binding for '{key}' ({val!r}); using {default!r}")
    return default


def _read_nonempty_str(section: Mapping[str, Any], key: str, default: str) -> str:
    if key not in section:
        return default
    val = section[key]
    if isinstance(val, str) and val:
        return val
    _warn(f"invalid string for '{key}' ({val!r}); using {default!r}")
    return default


def _read_prefix_tuple(
    section: Mapping[str, Any], key: str, default: tuple[str, ...]
) -> tuple[str, ...]:
    """Read a tuple of non-empty session prefixes; an empty list disables prefix matching."""
    if key not in section:
        return default
    val = section[key]
    if isinstance(val, str):
        if val:
            return (val,)
        _warn(f"empty prefix string for '{key}'; using {default!r}")
        return default
    if isinstance(val, list) and all(isinstance(prefix, str) and prefix for prefix in val):
        return tuple(val)
    _warn(f"invalid session prefix list for '{key}' ({val!r}); using {default!r}")
    return default


_RULE_EXACT_MATCHER_KEYS: tuple[str, ...] = (
    "prefix",
    "title_prefix",
    "message_prefix",
    "session",
    "window",
    "pane",
)
_RULE_REGEX_MATCHER_KEYS: tuple[str, ...] = (
    "regex",
    "title_regex",
    "message_regex",
    "session_regex",
    "window_regex",
    "pane_regex",
)
_RULE_ALLOWED_KEYS: frozenset[str] = frozenset(
    {
        "name",
        "case_sensitive",
        "action",
        "tag",
        "tags",
        *_RULE_EXACT_MATCHER_KEYS,
        *_RULE_REGEX_MATCHER_KEYS,
    }
)


def _read_rule_tags(entry: Mapping[str, Any], label: str) -> tuple[str, ...] | None:
    """Parse ``tag`` and/or ``tags`` from a single ``[[rules]]`` table."""
    raw_tokens: list[str] = []
    if "tag" in entry:
        tag_val = entry["tag"]
        if not isinstance(tag_val, str) or not tag_val.strip():
            _warn(f"rule {label}: invalid 'tag' ({tag_val!r}); skipping rule")
            return None
        raw_tokens.append(tag_val)
    if "tags" in entry:
        tags_val = entry["tags"]
        if isinstance(tags_val, str):
            if not tags_val.strip():
                _warn(f"rule {label}: empty 'tags' string; skipping rule")
                return None
            raw_tokens.append(tags_val)
        elif isinstance(tags_val, list) and all(
            isinstance(item, str) and item.strip() for item in tags_val
        ):
            raw_tokens.extend(tags_val)
        else:
            _warn(f"rule {label}: invalid 'tags' ({tags_val!r}); skipping rule")
            return None
    if not raw_tokens:
        return ()
    normalized = normalize_tags(raw_tokens)
    if not normalized:
        _warn(f"rule {label}: 'tag'/'tags' contained no valid tokens; skipping rule")
        return None
    return normalized


def _parse_rules(data: Mapping[str, Any]) -> tuple[FilterRule, ...]:
    """Parse and validate Stage 1 declarative ``[[rules]]`` entries."""
    if "rules" not in data:
        return ()
    raw_rules = data["rules"]
    if not isinstance(raw_rules, list):
        _warn("section [[rules]] must be an array of tables; using no rules")
        return ()

    parsed_rules: list[FilterRule] = []
    for idx, entry in enumerate(raw_rules):
        label = f"#{idx + 1}"
        if not isinstance(entry, dict):
            _warn(f"rule {label}: entry must be a table; skipping rule")
            continue

        name = ""
        if "name" in entry:
            raw_name = entry["name"]
            if isinstance(raw_name, str):
                name = raw_name.strip()
                if name:
                    label = f"'{name}'"
            else:
                _warn(f"rule {label}: invalid 'name' ({raw_name!r}); ignoring name")

        unknown_keys = sorted(set(entry.keys()) - _RULE_ALLOWED_KEYS)
        if unknown_keys:
            _warn(
                f"rule {label}: unknown key(s) {', '.join(repr(k) for k in unknown_keys)}; "
                "skipping rule to avoid widening match scope"
            )
            continue

        if "case_sensitive" in entry:
            raw_cs = entry["case_sensitive"]
            if not isinstance(raw_cs, bool):
                _warn(
                    f"rule {label}: invalid boolean for 'case_sensitive' ({raw_cs!r}); "
                    "skipping rule"
                )
                continue
            case_sensitive = raw_cs
        else:
            case_sensitive = False

        # Reject the entire rule if any matcher is malformed so a broken rule
        # can never widen its match scope unexpectedly.
        matcher_values: dict[str, str | None] = {}
        invalid_matcher = False
        for key in (*_RULE_EXACT_MATCHER_KEYS, *_RULE_REGEX_MATCHER_KEYS):
            if key not in entry:
                matcher_values[key] = None
                continue
            val = entry[key]
            if not isinstance(val, str) or not val:
                _warn(
                    f"rule {label}: matcher '{key}' must be a non-empty string "
                    f"({val!r}); skipping rule"
                )
                invalid_matcher = True
                break
            if key in _RULE_REGEX_MATCHER_KEYS:
                flags = 0 if case_sensitive else re.IGNORECASE
                try:
                    re.compile(val, flags)
                except re.error as exc:
                    _warn(
                        f"rule {label}: invalid regex for '{key}' ({val!r}: {exc}); "
                        "skipping rule"
                    )
                    invalid_matcher = True
                    break
            matcher_values[key] = val

        if invalid_matcher:
            continue

        if not any(v is not None for v in matcher_values.values()):
            _warn(f"rule {label}: must specify at least one matcher; skipping rule")
            continue

        has_explicit_action = "action" in entry
        action = "keep"
        if has_explicit_action:
            raw_action = entry["action"]
            if not isinstance(raw_action, str) or raw_action not in VALID_RULE_ACTIONS:
                _warn(
                    f"rule {label}: invalid 'action' ({raw_action!r}, expected one of "
                    f"{sorted(VALID_RULE_ACTIONS)}); skipping rule"
                )
                continue
            action = raw_action

        tags = _read_rule_tags(entry, label)
        if tags is None:
            continue

        if not has_explicit_action and not tags:
            _warn(
                f"rule {label}: must specify 'action' and/or 'tag'/'tags'; skipping rule"
            )
            continue

        parsed_rules.append(
            FilterRule(
                name=name,
                prefix=matcher_values["prefix"],
                title_prefix=matcher_values["title_prefix"],
                message_prefix=matcher_values["message_prefix"],
                regex=matcher_values["regex"],
                title_regex=matcher_values["title_regex"],
                message_regex=matcher_values["message_regex"],
                session=matcher_values["session"],
                session_regex=matcher_values["session_regex"],
                window=matcher_values["window"],
                window_regex=matcher_values["window_regex"],
                pane=matcher_values["pane"],
                pane_regex=matcher_values["pane_regex"],
                case_sensitive=case_sensitive,
                action=action,
                tags=tags,
            )
        )
    return tuple(parsed_rules)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
def _parse_classifier(data: Mapping[str, Any], env: Mapping[str, str]) -> ClassifierConfig:
    """Parse and validate Stage 2 ``[classifier]`` TOML settings."""
    cls_sec = _get_section(data, "classifier")
    cls_def = ClassifierConfig()
    raw_cli_bin = _read_nonempty_str(cls_sec, "cli_bin", cls_def.cli_bin)
    resolved_cli_bin = str(_expand_env_path(raw_cli_bin, env))
    return ClassifierConfig(
        enabled=_read_bool(cls_sec, "enabled", cls_def.enabled),
        cli_bin=resolved_cli_bin,
        model=_read_nonempty_str(cls_sec, "model", cls_def.model),
        timeout_secs=_read_float(
            cls_sec,
            "timeout_secs",
            cls_def.timeout_secs,
            minimum=0.0,
            inclusive=False,
        ),
        max_input_chars=_read_int(
            cls_sec,
            "max_input_chars",
            cls_def.max_input_chars,
            minimum=64,
        ),
        auto_archive_enabled=_read_bool(
            cls_sec,
            "auto_archive_enabled",
            cls_def.auto_archive_enabled,
        ),
        transcript_tail_bytes=_read_int(
            cls_sec,
            "transcript_tail_bytes",
            cls_def.transcript_tail_bytes,
            minimum=1024,
        ),
        transcript_max_messages=_read_int(
            cls_sec,
            "transcript_max_messages",
            cls_def.transcript_max_messages,
            minimum=1,
        ),
        transcript_max_chars=_read_int(
            cls_sec,
            "transcript_max_chars",
            cls_def.transcript_max_chars,
            minimum=128,
        ),
        transcript_path_templates=_read_prefix_tuple(
            cls_sec,
            "transcript_path_templates",
            cls_def.transcript_path_templates,
        ),
    )


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def _parse_summarizer(
    data: Mapping[str, Any], env: Mapping[str, str]
) -> SummarizerConfig:
    """Parse and validate optional ``[summarizer]`` TOML settings."""
    sum_sec = _get_section(data, "summarizer")
    sum_def = SummarizerConfig()
    raw_cli_bin = _read_nonempty_str(sum_sec, "cli_bin", sum_def.cli_bin)
    resolved_cli_bin = str(_expand_env_path(raw_cli_bin, env))

    style = sum_def.style
    if "style" in sum_sec:
        raw_style = sum_sec["style"]
        if isinstance(raw_style, str):
            try:
                style = parse_summary_style(raw_style)
            except ValueError:
                _warn(
                    f"invalid summarizer.style {raw_style!r}; "
                    f"using default {sum_def.style.value!r}"
                )
        else:
            _warn(
                f"invalid summarizer.style {raw_style!r}; "
                f"using default {sum_def.style.value!r}"
            )

    return SummarizerConfig(
        enabled=_read_bool(sum_sec, "enabled", sum_def.enabled),
        cli_bin=resolved_cli_bin,
        model=_read_nonempty_str(sum_sec, "model", sum_def.model),
        style=style,
        timeout_secs=_read_float(
            sum_sec,
            "timeout_secs",
            sum_def.timeout_secs,
            minimum=0.0,
            inclusive=False,
        ),
        max_input_chars=_read_int(
            sum_sec,
            "max_input_chars",
            sum_def.max_input_chars,
            minimum=128,
        ),
    )


def resolve_dimension(value: str | int, total: int, minimum: int = 1) -> int:
    """Resolve an absolute column/row count or percentage string against *total*."""
    computed = minimum
    if _is_strict_int(value):
        computed = value
    elif isinstance(value, str):
        s = value.strip()
        if match := _PERCENT_RE.match(s):
            pct = float(match.group(1))
            if math.isfinite(pct):
                computed = round(total * pct / 100.0)
        elif _INT_RE.match(s):
            computed = int(s)
    return max(minimum, min(total, computed))


def load_config(
    path: Path | None = None, env: Mapping[str, str] | None = None
) -> NotifyConfig:
    """Load TOML config from *path* or XDG/env locations with per-field fallback."""
    env_map = os.environ if env is None else env
    config_path = _resolve_config_path(path, env_map)
    db_path = _resolve_db_path(env_map)
    runtime_dir = _resolve_runtime_dir(env_map)

    data: dict[str, Any] = {}
    if config_path.exists():
        try:
            with config_path.open("rb") as fh:
                parsed = tomllib.load(fh)
            if isinstance(parsed, dict):
                data = parsed
        except (tomllib.TOMLDecodeError, OSError) as exc:
            _warn(f"failed to load {config_path}: {exc}; using defaults")

    beh_sec = _get_section(data, "behavior")
    beh_def = BehaviorConfig()
    behavior = BehaviorConfig(
        steal_focus=_read_bool(beh_sec, "steal_focus", beh_def.steal_focus),
        follow_window=_read_bool(beh_sec, "follow_window", beh_def.follow_window),
        auto_expand_window_on_page=_read_bool(
            beh_sec,
            "auto_expand_window_on_page",
            beh_def.auto_expand_window_on_page,
        ),
        auto_expand_below_width=_read_int(
            beh_sec,
            "auto_expand_below_width",
            beh_def.auto_expand_below_width,
            minimum=0,
        ),
        show_status_badge=_read_bool(
            beh_sec, "show_status_badge", beh_def.show_status_badge
        ),
        ignore_hidden_sessions=_read_bool(
            beh_sec, "ignore_hidden_sessions", beh_def.ignore_hidden_sessions
        ),
        ignore_session_prefixes=_read_prefix_tuple(
            beh_sec, "ignore_session_prefixes", beh_def.ignore_session_prefixes
        ),
    )

    geo_sec = _get_section(data, "geometry")
    geo_def = GeometryConfig()
    geometry = GeometryConfig(
        position=_read_choice(
            geo_sec, "position", geo_def.position, choices=VALID_POSITIONS
        ),
        compact_width=_read_int(
            geo_sec, "compact_width", geo_def.compact_width, minimum=1
        ),
        compact_height=_read_int(
            geo_sec, "compact_height", geo_def.compact_height, minimum=1
        ),
        expanded_width=_read_dimension(
            geo_sec, "expanded_width", geo_def.expanded_width
        ),
        expanded_height=_read_dimension(
            geo_sec, "expanded_height", geo_def.expanded_height
        ),
        history_width=_read_dimension(
            geo_sec, "history_width", geo_def.history_width
        ),
        history_height=_read_dimension(
            geo_sec, "history_height", geo_def.history_height
        ),
    )

    ret_sec = _get_section(data, "retention")
    ret_def = RetentionConfig()
    retention = RetentionConfig(
        auto_archive_hours=_read_float(
            ret_sec,
            "auto_archive_hours",
            ret_def.auto_archive_hours,
            minimum=0.0,
            inclusive=True,
        ),
        max_age_days=_read_float(
            ret_sec,
            "max_age_days",
            ret_def.max_age_days,
            minimum=0.0,
            inclusive=False,
        ),
        max_entries=_read_int(
            ret_sec, "max_entries", ret_def.max_entries, minimum=1
        ),
    )

    keys_sec = _get_section(data, "keys")
    keys_def = KeysConfig()
    keys = KeysConfig(
        next=_read_key_tuple(keys_sec, "next", keys_def.next),
        prev=_read_key_tuple(keys_sec, "prev", keys_def.prev),
        page=_read_key_tuple(keys_sec, "page", keys_def.page),
        expand_window=_read_key_tuple(
            keys_sec, "expand_window", keys_def.expand_window
        ),
        archive=_read_key_tuple(keys_sec, "archive", keys_def.archive),
        archive_read=_read_key_tuple(
            keys_sec, "archive_read", keys_def.archive_read
        ),
        archive_older=_read_key_tuple(
            keys_sec, "archive_older", keys_def.archive_older
        ),
        archive_all=_read_key_tuple(
            keys_sec, "archive_all", keys_def.archive_all
        ),
        history=_read_key_tuple(keys_sec, "history", keys_def.history),
        help=_read_key_tuple(keys_sec, "help", keys_def.help),
        hide=_read_key_tuple(keys_sec, "hide", keys_def.hide),
        history_delete_selected=_read_nonempty_str(
            keys_sec,
            "history_delete_selected",
            keys_def.history_delete_selected,
        ),
        history_delete_archived=_read_nonempty_str(
            keys_sec,
            "history_delete_archived",
            keys_def.history_delete_archived,
        ),
    )

    rules = _parse_rules(data)
    classifier = _parse_classifier(data, env_map)
    summarizer = _parse_summarizer(data, env_map)

    return NotifyConfig(
        behavior=behavior,
        geometry=geometry,
        retention=retention,
        keys=keys,
        db_path=db_path,
        runtime_dir=runtime_dir,
        config_path=config_path,
        rules=rules,
        classifier=classifier,
        summarizer=summarizer,
    )
