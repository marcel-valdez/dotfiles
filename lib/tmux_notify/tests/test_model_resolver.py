"""Unit tests for dynamic cached moving model-tier alias resolution."""

from __future__ import annotations

from pathlib import Path

from tmux_notify.model_resolver import (
    is_invalid_model_error,
    is_moving_model_alias,
    pick_model_from_catalog,
    resolve_model_name,
)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_is_moving_model_alias_distinguishes_placeholders_from_pinned_slugs() -> None:
    assert is_moving_model_alias("flash-lite") is True
    assert is_moving_model_alias("flash_lite") is True
    assert is_moving_model_alias("FLASH") is True
    assert is_moving_model_alias("gemini-3.5-flash-lite") is False
    assert is_moving_model_alias("gemini-flash-next") is False


def test_pick_model_from_catalog_picks_newest_version_for_flash_lite_and_flash() -> None:
    catalog = (
        "\r⠋ Fetching available models...\r"
        "auto                    Gemini Pro Next\n"
        "gemini-flash-next       Gemini Flash Next\n"
        "gemini-3.5-flash-lite   Gemini 3.5 Flash Lite\n"
        "gemini-4.0-flash-lite   Gemini 4.0 Flash Lite\n"
    )
    assert pick_model_from_catalog("flash-lite", catalog) == "gemini-4.0-flash-lite"
    assert pick_model_from_catalog("flash_lite", catalog) == "gemini-4.0-flash-lite"
    assert pick_model_from_catalog("flash", catalog) == "gemini-flash-next"

    # Fallback to gemini-flash-next when no flash-lite tier is offered.
    no_lite = "auto  Gemini Pro\ngemini-flash-next  Gemini Flash Next\n"
    assert pick_model_from_catalog("flash-lite", no_lite) == "gemini-flash-next"


def test_resolve_model_name_caches_and_self_heals_on_force_refresh(
    tmp_path: Path,
) -> None:
    cache_path = tmp_path / "models.json"
    calls = 0

    def _runner_v35(argv, timeout):
        nonlocal calls
        calls += 1
        return (0, "gemini-3.5-flash-lite  Gemini 3.5 Flash Lite\n", "")

    # 1. Explicit pinned slug bypasses catalog query completely.
    assert (
        resolve_model_name(
            "gemini-flash-next",
            "/fake/cli",
            cache_path=cache_path,
            catalog_runner=_runner_v35,
            now=1000.0,
        )
        == "gemini-flash-next"
    )
    assert calls == 0

    # 2. Moving alias queries catalog once and writes cache.
    assert (
        resolve_model_name(
            "flash-lite",
            "/fake/cli",
            cache_path=cache_path,
            catalog_runner=_runner_v35,
            now=1000.0,
        )
        == "gemini-3.5-flash-lite"
    )
    assert calls == 1

    # 3. Subsequent call within TTL hits cache (0 subprocess calls).
    assert (
        resolve_model_name(
            "flash-lite",
            "/fake/cli",
            cache_path=cache_path,
            catalog_runner=_runner_v35,
            now=1500.0,
        )
        == "gemini-3.5-flash-lite"
    )
    assert calls == 1

    # 4. Model upgrade + force_refresh moves transparently to 4.0 and updates cache.
    def _runner_v40(argv, timeout):
        nonlocal calls
        calls += 1
        return (0, "gemini-4.0-flash-lite  Gemini 4.0 Flash Lite\n", "")

    assert (
        resolve_model_name(
            "flash-lite",
            "/fake/cli",
            force_refresh=True,
            cache_path=cache_path,
            catalog_runner=_runner_v40,
            now=1600.0,
        )
        == "gemini-4.0-flash-lite"
    )
    assert calls == 2


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_resolve_model_name_returns_none_when_unreachable_or_failed(
    tmp_path: Path,
) -> None:
    cache_path = tmp_path / "models.json"
    assert (
        resolve_model_name(
            "flash-lite",
            str(tmp_path / "missing_cli"),
            cache_path=cache_path,
        )
        is None
    )
    assert (
        resolve_model_name(
            "flash-lite",
            "/fake/cli",
            cache_path=cache_path,
            catalog_runner=lambda *_a: (1, "", "network unreachable"),
        )
        is None
    )
    assert is_invalid_model_error("model gemini-3.5-flash-lite is unavailable") is True
    assert is_invalid_model_error("connection timed out") is False
