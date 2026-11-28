"""TOML configuration loader, validation, and XDG path resolution."""

from __future__ import annotations

from collections.abc import Mapping, Set
from dataclasses import dataclass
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

_PERCENT_RE = re.compile(r"^([+-]?(?:\d+(?:\.\d+)?|\.\d+))\s*%$")
_INT_RE = re.compile(r"^[+-]?\d+$")


@dataclass(frozen=True, **DATACLASS_SLOTS)
class BehaviorConfig:
    """Behavior toggles for the notification viewer and status badge."""

    steal_focus: bool = False
    follow_window: bool = True
    auto_expand_window_on_page: bool = False
    auto_expand_below_width: int = 120
    show_status_badge: bool = True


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
class NotifyConfig:
    """Top-level resolved configuration and runtime paths."""

    behavior: BehaviorConfig
    geometry: GeometryConfig
    retention: RetentionConfig
    keys: KeysConfig
    db_path: Path
    runtime_dir: Path
    config_path: Path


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

    return NotifyConfig(
        behavior=behavior,
        geometry=geometry,
        retention=retention,
        keys=keys,
        db_path=db_path,
        runtime_dir=runtime_dir,
        config_path=config_path,
    )
