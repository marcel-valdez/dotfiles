"""Dynamic cached model-tier resolver for moving LLM model aliases.

Allows configuration to specify stable moving placeholders (``"flash-lite"``,
``"flash_lite"``, or ``"flash"``) instead of version-pinned slugs such as
``"gemini-3.5-flash-lite"``. On cache miss (24-hour TTL) or when the CLI
rejects a retired cached slug, queries ``<cli_bin> models`` once, selects the
newest matching tier slug, and persists the resolved mapping atomically.

When the CLI binary is unavailable or ``<cli_bin> models`` fails because LLM
endpoints cannot be reached, returns ``None`` so ingestion degrades cleanly to
deterministic-only execution.

Usage Example:
    >>> from tmux_notify.model_resolver import pick_model_from_catalog
    >>> pick_model_from_catalog(
    ...     "flash-lite",
    ...     "gemini-flash-next Gemini Flash Next\\ngemini-4.0-flash-lite Gemini 4.0 Flash Lite\\n",
    ... )
    'gemini-4.0-flash-lite'
"""

from __future__ import annotations

from collections.abc import Callable
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
from typing import Any

MOVING_MODEL_ALIASES: frozenset[str] = frozenset({"flash-lite", "flash_lite", "flash"})
DEFAULT_CACHE_TTL_SECS: float = 24.0 * 3600.0
_CATALOG_TIMEOUT_SECS: float = 20.0
_RESOLVE_LOCK = threading.Lock()

_ANSI_RE = re.compile(r"\x1b\[[0-9;:?]*[A-Za-z]")
_SLUG_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{1,80}$")
_VERSION_NUMS_RE = re.compile(r"\d+")
_INVALID_MODEL_PATTERNS: tuple[str, ...] = (
    "not recognized as a known model",
    "invalid model selection",
    "is unavailable",
    "unknown model",
)

CatalogRunner = Callable[[list[str], float], tuple[int, str, str]]


def is_moving_model_alias(model_name: str) -> bool:
    """Return True iff *model_name* is a moving tier placeholder alias.

    Args:
        model_name: Configured model string from ``config.toml``.

    Returns:
        ``True`` for ``"flash-lite"``, ``"flash_lite"``, or ``"flash"``.

    Usage Example:
        >>> is_moving_model_alias("flash-lite")
        True
        >>> is_moving_model_alias("gemini-flash-next")
        False
    """
    return (model_name or "").strip().lower() in MOVING_MODEL_ALIASES


def is_invalid_model_error(stderr: str, stdout: str = "") -> bool:
    """Return True when CLI output indicates a retired or unrecognized model slug.

    Args:
        stderr: Captured stderr text from the LLM CLI subprocess.
        stdout: Captured stdout text (may contain a JSON error envelope).

    Returns:
        ``True`` if output matches a known invalid/unavailable model message.

    Usage Example:
        >>> is_invalid_model_error("model gemini-3.5-flash-lite is not recognized as a known model")
        True
    """
    combined = f"{stderr}\n{stdout}".lower()
    return any(pat in combined for pat in _INVALID_MODEL_PATTERNS)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def is_cli_binary_available(cli_bin: str) -> bool:
    """Return True iff *cli_bin* exists and is executable."""
    candidate = (cli_bin or "").strip()
    if not candidate:
        return False
    if os.path.sep in candidate or (os.path.altsep and os.path.altsep in candidate):
        return os.path.isfile(candidate) and os.access(candidate, os.X_OK)
    return shutil.which(candidate) is not None


def _version_sort_key(slug: str) -> tuple[int, ...]:
    nums = [int(tok) for tok in _VERSION_NUMS_RE.findall(slug)]
    return tuple(nums) if nums else (0,)


def _extract_catalog_slugs(catalog_output: str) -> list[str]:
    """Parse ordered unique model slugs from ``<cli_bin> models`` output."""
    slugs: list[str] = []
    seen: set[str] = set()
    cleaned = _ANSI_RE.sub("", catalog_output)
    for raw_line in cleaned.replace("\r", "\n").splitlines():
        line = raw_line.strip()
        if not line:
            continue
        first_token = line.split()[0]
        if not _SLUG_RE.fullmatch(first_token):
            continue
        lower = first_token.lower()
        # Skip CLI progress/header words if present.
        if lower in ("fetching", "available", "model", "models", "usage", "error:"):
            continue
        if first_token not in seen:
            seen.add(first_token)
            slugs.append(first_token)
    return slugs


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def pick_model_from_catalog(alias: str, catalog_output: str) -> str | None:
    """Select the newest matching concrete model slug for *alias* from catalog output.

    Args:
        alias: Moving tier placeholder (``"flash-lite"``, ``"flash_lite"``, or ``"flash"``).
        catalog_output: Raw stdout captured from ``<cli_bin> models``.

    Returns:
        Concrete model slug string, or ``None`` if no suitable model is present.

    Usage Example:
        >>> pick_model_from_catalog("flash-lite", "gemini-3.5-flash-lite  Gemini 3.5 Flash Lite\\n")
        'gemini-3.5-flash-lite'
    """
    norm_alias = alias.strip().lower()
    slugs = _extract_catalog_slugs(catalog_output)
    if not slugs:
        return None

    flash_lites = [
        s for s in slugs if "flash-lite" in s.lower() or "flash_lite" in s.lower()
    ]
    non_lite_flashes = [
        s
        for s in slugs
        if "flash" in s.lower() and s not in flash_lites
    ]

    if norm_alias in ("flash-lite", "flash_lite"):
        if flash_lites:
            # Prefer highest semantic version number; tie-break by catalog order.
            return max(flash_lites, key=_version_sort_key)
        for s in non_lite_flashes:
            if "next" in s.lower():
                return s
        return max(non_lite_flashes, key=_version_sort_key) if non_lite_flashes else None

    if norm_alias == "flash":
        for s in non_lite_flashes:
            if "next" in s.lower():
                return s
        if non_lite_flashes:
            return max(non_lite_flashes, key=_version_sort_key)
        return max(flash_lites, key=_version_sort_key) if flash_lites else None

    return None


def _default_cache_path() -> Path:
    override = os.environ.get("TMUX_NOTIFY_MODEL_CACHE")
    if override:
        return Path(override)
    xdg_cache = os.environ.get("XDG_CACHE_HOME")
    base = Path(xdg_cache) if xdg_cache else (Path.home() / ".cache")
    return base / "tmux-notify" / "resolved_models.json"


def _read_cache(cache_path: Path) -> dict[str, dict[str, Any]]:
    try:
        if not cache_path.is_file():
            return {}
        data = json.loads(cache_path.read_text(encoding="utf-8"))
        return data if isinstance(data, dict) else {}
    except (OSError, json.JSONDecodeError):
        return {}


def _write_cache(cache_path: Path, data: dict[str, dict[str, Any]]) -> None:
    try:
        cache_path.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
        fd, tmp_name = tempfile.mkstemp(
            dir=str(cache_path.parent), prefix=".models_", suffix=".tmp"
        )
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as fh:
                json.dump(data, fh, indent=2, sort_keys=True)
            os.chmod(tmp_name, 0o600)
            os.replace(tmp_name, cache_path)
        except OSError:
            try:
                os.unlink(tmp_name)
            except OSError:
                pass
    except OSError:
        pass


def _default_catalog_runner(argv: list[str], timeout_secs: float) -> tuple[int, str, str]:
    proc = subprocess.run(
        argv,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=timeout_secs,
        check=False,
    )
    return (int(proc.returncode), proc.stdout or "", proc.stderr or "")


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def resolve_model_name(
    requested_model: str,
    cli_bin: str,
    *,
    force_refresh: bool = False,
    cache_path: Path | None = None,
    cache_ttl_secs: float = DEFAULT_CACHE_TTL_SECS,
    catalog_timeout_secs: float = _CATALOG_TIMEOUT_SECS,
    catalog_runner: CatalogRunner | None = None,
    now: float | None = None,
) -> str | None:
    """Resolve *requested_model* into a concrete CLI model slug.

    Non-alias explicit model names are returned unchanged with zero I/O. Moving
    placeholders (``"flash-lite"``, ``"flash_lite"``, ``"flash"``) are resolved
    from a local JSON cache and refreshed dynamically via ``<cli_bin> models``
    when missing, expired, or invalidated via *force_refresh*.

    Args:
        requested_model: Model slug or moving alias from config.
        cli_bin: Path or command name of the LLM CLI binary.
        force_refresh: When ``True``, bypasses any cached entry and re-queries
            ``<cli_bin> models``.
        cache_path: Optional override path for the JSON cache file.
        cache_ttl_secs: Cache lifetime in seconds (default 24 hours).
        catalog_runner: Optional callable ``(argv, timeout) -> (rc, out, err)``
            for deterministic unit tests.
        now: Optional epoch timestamp override for tests.

    Returns:
        Concrete model slug string, or ``None`` if a moving alias could not be
        resolved (e.g. binary missing or endpoints unreachable).

    Usage Example:
        >>> resolve_model_name("gemini-flash-next", "/nonexistent")
        'gemini-flash-next'
    """
    cleaned = (requested_model or "").strip()
    if not cleaned:
        return None
    if not is_moving_model_alias(cleaned):
        return cleaned

    alias_key = f"{cli_bin}::{cleaned.lower()}"
    target_cache = cache_path if cache_path is not None else _default_cache_path()
    ts = time.time() if now is None else float(now)

    with _RESOLVE_LOCK:
        cached = _read_cache(target_cache)
        stale_slug: str | None = None
        entry = cached.get(alias_key)
        if isinstance(entry, dict):
            slug = entry.get("model")
            cached_at = entry.get("updated_at")
            if isinstance(slug, str) and slug.strip():
                stale_slug = slug.strip()
                if (
                    not force_refresh
                    and isinstance(cached_at, (int, float))
                    and (ts - float(cached_at)) < cache_ttl_secs
                ):
                    return stale_slug

        if catalog_runner is None and not is_cli_binary_available(cli_bin):
            return None

        runner = (
            catalog_runner if catalog_runner is not None else _default_catalog_runner
        )
        effective_timeout = max(0.1, min(_CATALOG_TIMEOUT_SECS, catalog_timeout_secs))
        try:
            rc, stdout, _stderr = runner([cli_bin, "models"], effective_timeout)
        except (OSError, subprocess.SubprocessError) as exc:
            sys.stderr.write(
                f"tmux-notify: model resolver warning: failed to query '{cli_bin} models': {exc}\n"
            )
            return stale_slug if not force_refresh else None

        if rc != 0:
            return stale_slug if not force_refresh else None

        picked = pick_model_from_catalog(cleaned, stdout)
        if not picked:
            return stale_slug if not force_refresh else None

        cached[alias_key] = {"model": picked, "updated_at": ts}
        _write_cache(target_cache, cached)
        return picked
