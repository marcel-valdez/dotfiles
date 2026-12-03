"""CLI entrypoint for tmux-notify ingest, viewer, history, follow, and maintenance."""

from __future__ import annotations

from collections.abc import Sequence
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import threading

from tmux_notify._compat import DATACLASS_SLOTS
from tmux_notify.classifier import (
    IngestionDecision,
    NotificationContext,
    TIER_NOTIFY_NORMAL,
    TIER_NOTIFY_READ,
    TIER_NOTIFY_URGENT,
    TIER_SILENT_ARCHIVE,
    classify_with_flash_lite,
    evaluate_rules,
    rules_need_origin,
    rules_need_pane,
    rules_need_session,
    rules_need_window,
    validate_delivery_tier,
)
from tmux_notify.config import load_config, normalize_tags
from tmux_notify.store import NotificationStore
from tmux_notify.summarizer import summarize_with_flash_lite
from tmux_notify.tmux_ctl import PaneOrigin, TmuxController
from tmux_notify.transcript import (
    is_valid_conversation_id,
    load_conversation_context,
)

_DEFAULT_PREVIEW_COLS = 80
_CONTROL_MODES: dict[str, str] = {
    "--toggle": "toggle",
    "--history": "history",
    "--viewer": "viewer",
    "--follow": "follow",
    "--list-history": "list_history",
    "--preview": "preview",
    "--delete-ids": "delete_ids",
    "--delete-archived": "delete_archived",
    "--sync-badge": "sync_badge",
    "--setup": "setup",
}


@dataclass(frozen=True, **DATACLASS_SLOTS)
class _ParsedArgs:
    mode: str | None
    popup_mode: bool
    inline: bool
    help_requested: bool
    select_pane: str | None
    session: str | None
    window: str | None
    tags: tuple[str, ...]
    conversation_id: str | None
    root_conversation_id: str | None
    transcript_path: str | None
    context_file: str | None
    emit_decision: bool
    positional: list[str]


def _base_dir() -> Path:
    return Path(__file__).resolve().parents[2]


def _resolve_self_bin() -> str:
    env_bin = os.environ.get("TMUX_NOTIFY_SELF_BIN")
    if env_bin:
        return env_bin
    candidate = _base_dir() / "bin" / "tmux-notify"
    if candidate.exists():
        return str(candidate)
    return str(Path.home() / "bin" / "tmux-notify")


def _resolve_setup_script() -> Path:
    candidate = _base_dir() / "scripts" / "setup_tmux_notify_venv.sh"
    if candidate.exists():
        return candidate
    return Path.home() / "scripts" / "setup_tmux_notify_venv.sh"


def _resolve_preview_cols(raw_cols: str | None) -> int | None:
    if raw_cols is not None and raw_cols.strip():
        try:
            val = int(raw_cols)
        except ValueError:
            return None
        return val if val > 0 else None

    env_cols = os.environ.get("FZF_PREVIEW_COLUMNS", "").strip()
    if env_cols:
        try:
            val = int(env_cols)
        except ValueError:
            val = 0
        if val > 0:
            return val
    return _DEFAULT_PREVIEW_COLS


def _parse_args(argv: Sequence[str]) -> _ParsedArgs | int:
    mode: str | None = None
    popup_mode = False
    inline = False
    help_requested = False
    select_pane: str | None = None
    session: str | None = None
    window: str | None = None
    raw_tags: list[str] = []
    conversation_id: str | None = None
    root_conversation_id: str | None = None
    transcript_path: str | None = None
    context_file: str | None = None
    emit_decision = False
    positional: list[str] = []

    i = 0
    n = len(argv)
    while i < n:
        arg = argv[i]
        if arg == "--":
            positional.extend(argv[i + 1 :])
            break

        if arg in ("-h", "--help"):
            help_requested = True
            i += 1
            continue

        if arg in _CONTROL_MODES:
            new_mode = _CONTROL_MODES[arg]
            if mode is not None and mode != new_mode:
                sys.stderr.write(
                    f"tmux-notify: conflicting control flags '--{mode.replace('_', '-')}' and '{arg}'\n"
                )
                return 2
            mode = new_mode
            i += 1
            continue

        if arg == "--popup-mode":
            popup_mode = True
            i += 1
            continue

        if arg == "--inline":
            inline = True
            i += 1
            continue

        if arg == "--select-pane":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --select-pane requires a pane ID\n")
                return 2
            select_pane = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--select-pane="):
            select_pane = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--session":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --session requires a session name\n")
                return 2
            session = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--session="):
            session = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--window":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --window requires a window ID\n")
                return 2
            window = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--window="):
            window = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--tag":
            if i + 1 >= n or not normalize_tags([argv[i + 1]]):
                sys.stderr.write("tmux-notify: --tag requires a tag name\n")
                return 2
            raw_tags.append(argv[i + 1])
            i += 2
            continue

        if arg.startswith("--tag="):
            tag_val = arg.split("=", 1)[1]
            if not normalize_tags([tag_val]):
                sys.stderr.write("tmux-notify: --tag requires a tag name\n")
                return 2
            raw_tags.append(tag_val)
            i += 1
            continue

        if arg == "--conversation-id":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --conversation-id requires an ID\n")
                return 2
            conversation_id = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--conversation-id="):
            conversation_id = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--root-conversation-id":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --root-conversation-id requires an ID\n")
                return 2
            root_conversation_id = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--root-conversation-id="):
            root_conversation_id = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--transcript-path":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --transcript-path requires a path\n")
                return 2
            transcript_path = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--transcript-path="):
            transcript_path = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--context-file":
            if i + 1 >= n:
                sys.stderr.write("tmux-notify: --context-file requires a path\n")
                return 2
            context_file = argv[i + 1]
            i += 2
            continue

        if arg.startswith("--context-file="):
            context_file = arg.split("=", 1)[1]
            i += 1
            continue

        if arg == "--emit-decision":
            emit_decision = True
            i += 1
            continue

        positional.extend(argv[i:])
        break

    if popup_mode and mode != "viewer":
        sys.stderr.write("tmux-notify: --popup-mode requires --viewer\n")
        return 2
    if inline and mode != "history":
        sys.stderr.write("tmux-notify: --inline requires --history\n")
        return 2
    if window is not None and mode != "follow":
        sys.stderr.write("tmux-notify: --window requires --follow\n")
        return 2
    if raw_tags and mode is not None:
        sys.stderr.write("tmux-notify: --tag cannot be combined with control flags\n")
        return 2

    return _ParsedArgs(
        mode=mode,
        popup_mode=popup_mode,
        inline=inline,
        help_requested=help_requested,
        select_pane=select_pane,
        session=session,
        window=window,
        tags=normalize_tags(raw_tags),
        conversation_id=conversation_id,
        root_conversation_id=root_conversation_id,
        transcript_path=transcript_path,
        context_file=context_file,
        emit_decision=emit_decision,
        positional=positional,
    )


def _print_usage() -> None:
    sys.stdout.write(
        "Usage:\n"
        "  tmux-notify [--select-pane PANE] [--session SESSION] [--tag TAG]... [--] [title] <message...>\n"
        "  tmux-notify [--toggle | --history [--inline] | --viewer [--popup-mode] | --follow [--window WIN] [--session SESSION]]\n"
        "  tmux-notify [--list-history | --preview ID [COLS] | --delete-ids ID... | --delete-archived | --sync-badge | --setup]\n"
    )


def _handle_preview(store: NotificationStore, positional: Sequence[str]) -> int:
    if not positional or len(positional) > 2:
        sys.stderr.write("tmux-notify: --preview requires ID [COLS]\n")
        return 2
    try:
        notif_id = int(positional[0])
    except ValueError:
        sys.stderr.write(f"tmux-notify: invalid notification ID '{positional[0]}'\n")
        return 2

    cols = _resolve_preview_cols(positional[1] if len(positional) > 1 else None)
    if cols is None:
        sys.stderr.write(f"tmux-notify: invalid preview width '{positional[1]}'\n")
        return 2

    notif = store.get(notif_id)
    if notif is None:
        sys.stderr.write(f"tmux-notify: notification #{notif_id} not found\n")
        return 1

    from tmux_notify.history import render_preview

    sys.stdout.write(render_preview(notif, width=cols))
    return 0


def _sync_badges(store: NotificationStore, tmux_ctl: TmuxController) -> None:
    unread_cnt, urgent_cnt = store.badge_counts()
    tmux_ctl.sync_unread_badge(unread_cnt)
    tmux_ctl.sync_urgent_badge(urgent_cnt)


def _handle_delete_ids(
    store: NotificationStore,
    tmux_ctl: TmuxController,
    positional: Sequence[str],
) -> int:
    ids: list[int] = []
    for token in positional:
        for part in re.split(r"[\s,]+", token.strip()):
            if not part:
                continue
            try:
                ids.append(int(part))
            except ValueError:
                sys.stderr.write(f"tmux-notify: invalid notification ID '{part}'\n")
                return 2
    if ids:
        store.delete_ids(ids)
    _sync_badges(store, tmux_ctl)
    tmux_ctl.signal_live_viewers()
    return 0


def _read_context_file(raw_path: str | None, max_chars: int) -> str | None:
    if not raw_path:
        return None
    try:
        path = Path(raw_path)
        if not path.is_file():
            return None
        with path.open("r", encoding="utf-8", errors="replace") as fh:
            text = fh.read(max(1, max_chars * 2))
        stripped = text.strip()
        return stripped or None
    except OSError:
        return None


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
def _resolve_origin_by_conversation(
    tmux_ctl: TmuxController,
    *,
    root_conversation_id: str | None,
    conversation_id: str | None,
) -> PaneOrigin | None:
    """Resolve tmux origin pane preferring root_conversation_id over conversation_id."""
    candidates: list[str] = []
    if is_valid_conversation_id(root_conversation_id):
        assert root_conversation_id is not None
        candidates.append(root_conversation_id)
    if (
        is_valid_conversation_id(conversation_id)
        and conversation_id not in candidates
    ):
        assert conversation_id is not None
        candidates.append(conversation_id)
    for cid in candidates:
        found = tmux_ctl.find_pane_by_conversation_id(cid)
        if isinstance(found, PaneOrigin) and found.pane_id:
            return found
    return None


def _emit_decision_json(
    decision: IngestionDecision,
    *,
    tags: tuple[str, ...],
    source_pane: str | None,
    source_session: str | None,
    summary: str = "",
) -> None:
    payload = {
        "classification": decision.classification,
        "archived": decision.archived,
        "is_read": decision.is_read,
        "external_allowed": decision.external_allowed,
        "tags": list(tags),
        "decided_by": decision.decided_by,
        "source_pane": source_pane,
        "source_session": source_session,
        "summary": summary,
    }
    sys.stdout.write(json.dumps(payload, separators=(",", ":")) + "\n")


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0002
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
def main(argv: list[str] | None = None) -> int:
    """CLI entrypoint for notification ingestion and viewer/history control."""
    raw_argv = list(sys.argv[1:] if argv is None else argv)
    parsed = _parse_args(raw_argv)
    if isinstance(parsed, int):
        return parsed

    if parsed.help_requested:
        _print_usage()
        return 0

    if parsed.mode == "setup":
        setup_script = _resolve_setup_script()
        return subprocess.run(["bash", str(setup_script)], check=False).returncode

    cfg = load_config()
    tmux_ctl = TmuxController(cfg)
    self_bin = _resolve_self_bin()

    if parsed.mode == "follow":
        if parsed.window is not None or parsed.session is not None:
            tmux_ctl.follow_active_window(
                self_bin,
                target_window=parsed.window,
                session=parsed.session,
            )
        else:
            tmux_ctl.follow_active_window(self_bin)
        return 0

    store = NotificationStore(cfg.db_path, cfg.retention)

    if parsed.mode == "toggle":
        active = store.list_active()
        unread = sum(1 for item in active if not item.is_read)
        urgent = sum(1 for item in active if not item.is_read and item.is_urgent)
        tmux_ctl.sync_unread_badge(unread)
        tmux_ctl.sync_urgent_badge(urgent)
        tmux_ctl.toggle_viewer(self_bin, has_active=bool(active))
        return 0

    if parsed.mode == "viewer":
        from tmux_notify.viewer import NotificationViewerApp

        pane_id = None if parsed.popup_mode else (os.environ.get("TMUX_PANE") or None)
        app = NotificationViewerApp(
            store,
            cfg,
            tmux_ctl,
            self_bin,
            popup_mode=parsed.popup_mode,
            pane_id=pane_id,
        )
        app.run()
        return 0

    if parsed.mode == "history":
        if not parsed.inline and tmux_ctl.is_server_running():
            tmux_ctl.open_history_pane(self_bin)
            return 0
        from tmux_notify.history import run_history_browser

        return run_history_browser(store, cfg, tmux_ctl, self_bin)

    if parsed.mode == "list_history":
        from tmux_notify.history import format_history_line

        for notif in store.list_all():
            sys.stdout.write(format_history_line(notif) + "\n")
        return 0

    if parsed.mode == "preview":
        return _handle_preview(store, parsed.positional)

    if parsed.mode == "delete_ids":
        return _handle_delete_ids(store, tmux_ctl, parsed.positional)

    if parsed.mode == "delete_archived":
        store.delete_archived()
        _sync_badges(store, tmux_ctl)
        tmux_ctl.signal_live_viewers()
        return 0

    if parsed.mode == "sync_badge":
        _sync_badges(store, tmux_ctl)
        return 0

    if not parsed.positional:
        title = "NOTIFICATION"
        message = ""
    elif len(parsed.positional) == 1:
        title = "NOTIFICATION"
        message = parsed.positional[0]
    else:
        title = parsed.positional[0]
        message = " ".join(parsed.positional[1:])

    source_pane = parsed.select_pane or None
    source_session = parsed.session or None

    # Strict short-circuit origin-pane resolution:
    # 1. Explicit --select-pane -> keep directly (skip conversation pane scan).
    # 2. Missing --select-pane -> look up root_conversation_id then conversation_id.
    # 3. Fallback -> ambient $TMUX_PANE (when --session is not redirecting elsewhere).
    origin: PaneOrigin | None = None
    if source_pane is None and (parsed.root_conversation_id or parsed.conversation_id):
        origin = _resolve_origin_by_conversation(
            tmux_ctl,
            root_conversation_id=parsed.root_conversation_id,
            conversation_id=parsed.conversation_id,
        )

    pane_hint = (
        source_pane
        if source_pane is not None
        else (
            origin.pane_id
            if origin is not None and origin.pane_id
            else (
                None
                if source_session is not None
                else (os.environ.get("TMUX_PANE") or None)
            )
        )
    )
    has_conv_context = bool(
        parsed.conversation_id
        or parsed.root_conversation_id
        or parsed.transcript_path
        or parsed.context_file
    )
    summarizer_may_run = cfg.summarizer.enabled and has_conv_context
    classifier_may_run = cfg.classifier.enabled and "urgent" not in parsed.tags
    llm_may_run = classifier_may_run or summarizer_may_run
    needs_origin = (bool(cfg.rules) and rules_need_origin(cfg.rules)) or llm_may_run
    if origin is None and needs_origin:
        needs_session = (
            rules_need_session(cfg.rules) or llm_may_run
        ) and source_session is None
        needs_window = rules_need_window(cfg.rules) or llm_may_run
        needs_pane = (
            rules_need_pane(cfg.rules) or llm_may_run
        ) and pane_hint is None
        if needs_session or needs_window or needs_pane:
            resolved = tmux_ctl.get_pane_origin(
                pane_id=pane_hint,
                session=source_session,
            )
            if isinstance(resolved, PaneOrigin):
                origin = resolved

    effective_session = source_session or (origin.session if origin is not None else None)
    effective_pane = source_pane or (origin.pane_id if origin is not None else pane_hint)
    base_ctx = NotificationContext(
        title=title,
        message=message,
        source_pane=effective_pane,
        source_session=effective_session,
        source_window_id=origin.window_id if origin is not None else None,
        source_window_name=origin.window_name if origin is not None else None,
        conversation_id=parsed.conversation_id,
    )

    def _load_enriched_context() -> tuple[NotificationContext, str | None]:
        max_ctx_chars = max(
            cfg.classifier.transcript_max_chars, cfg.summarizer.max_input_chars
        )
        final_text = _read_context_file(parsed.context_file, max_ctx_chars)
        conv_ctx = load_conversation_context(
            transcript_path=parsed.transcript_path,
            conversation_id=parsed.conversation_id or parsed.root_conversation_id,
            path_templates=cfg.classifier.transcript_path_templates,
            final_output_text=final_text,
            tail_bytes=cfg.classifier.transcript_tail_bytes,
            max_messages=cfg.classifier.transcript_max_messages,
            max_chars=max_ctx_chars,
        )
        enriched = NotificationContext(
            title=base_ctx.title,
            message=base_ctx.message,
            source_pane=base_ctx.source_pane,
            source_session=base_ctx.source_session,
            source_window_id=base_ctx.source_window_id,
            source_window_name=base_ctx.source_window_name,
            conversation_id=base_ctx.conversation_id,
            transcript_excerpt=conv_ctx.recent_excerpt,
        )
        return enriched, conv_ctx.latest_user_request

    # Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
    # Evaluate Stage 1 deterministic rules before reading any transcript file.
    summary = ""
    decision = evaluate_rules(base_ctx, cfg.rules)
    if decision is not None:
        # Stage 1 archive skips summarizer completely; keep/urgent/read with
        # conversation context may still generate a solo glanceable summary.
        if not decision.archived and summarizer_may_run:
            enriched_ctx, latest_req = _load_enriched_context()
            summary = summarize_with_flash_lite(
                enriched_ctx,
                cfg.summarizer,
                latest_user_request=latest_req,
            )
    elif "urgent" in parsed.tags:
        decision = IngestionDecision(
            archived=False,
            is_read=False,
            tags=(),
            decided_by="explicit_tag",
            classification=TIER_NOTIFY_URGENT,
        )
        if summarizer_may_run:
            enriched_ctx, latest_req = _load_enriched_context()
            summary = summarize_with_flash_lite(
                enriched_ctx,
                cfg.summarizer,
                latest_user_request=latest_req,
            )
    elif cfg.classifier.enabled and summarizer_may_run:
        # Run Stage 2 classifier and overview summarizer concurrently sharing
        # one bounded EOF-tail transcript read. Cancel summarizer immediately
        # when classification resolves to SILENT_ARCHIVE or endpoint fallback.
        enriched_ctx, latest_req = _load_enriched_context()
        cancel_event = threading.Event()
        executor = ThreadPoolExecutor(max_workers=2)
        cls_future = executor.submit(
            classify_with_flash_lite, enriched_ctx, cfg.classifier
        )
        sum_future = executor.submit(
            summarize_with_flash_lite,
            enriched_ctx,
            cfg.summarizer,
            latest_user_request=latest_req,
            cancel_event=cancel_event,
        )
        try:
            decision = cls_future.result()
            if decision.archived or decision.classification == TIER_SILENT_ARCHIVE:
                cancel_event.set()
                summary = ""
            elif decision.decided_by == "fallback" and not sum_future.done():
                cancel_event.set()
                summary = ""
            else:
                try:
                    summary = sum_future.result(
                        timeout=max(0.5, cfg.summarizer.timeout_secs + 1.0)
                    )
                except Exception:
                    cancel_event.set()
                    summary = ""
        finally:
            cancel_event.set()
            executor.shutdown(wait=False, cancel_futures=True)
    elif cfg.classifier.enabled:
        enriched_ctx, _ = _load_enriched_context()
        decision = classify_with_flash_lite(enriched_ctx, cfg.classifier)
    else:
        decision = IngestionDecision(
            archived=False,
            is_read=False,
            tags=(),
            decided_by="default",
            classification=TIER_NOTIFY_NORMAL,
        )
        if summarizer_may_run:
            enriched_ctx, latest_req = _load_enriched_context()
            summary = summarize_with_flash_lite(
                enriched_ctx,
                cfg.summarizer,
                latest_user_request=latest_req,
            )

    tier = validate_delivery_tier(decision.classification)
    merged_tags = normalize_tags([*parsed.tags, *decision.tags])
    # Reconcile caller-supplied --tag urgent with a Stage 1 keep rule so
    # persisted urgency, badges, and emitted classification never disagree.
    if tier == TIER_NOTIFY_NORMAL and "urgent" in merged_tags:
        tier = TIER_NOTIFY_URGENT
        decision = IngestionDecision(
            archived=False,
            is_read=False,
            tags=decision.tags,
            decided_by=decision.decided_by,
            classification=TIER_NOTIFY_URGENT,
        )

    store.insert(
        title,
        message,
        source_pane=effective_pane,
        source_session=effective_session,
        is_read=decision.is_read,
        is_archived=decision.archived,
        tags=merged_tags,
        summary=summary,
    )
    if tier == TIER_SILENT_ARCHIVE or decision.archived:
        if parsed.emit_decision:
            _emit_decision_json(
                decision,
                tags=merged_tags,
                source_pane=effective_pane,
                source_session=effective_session,
                summary=summary,
            )
        return 0

    if tier == TIER_NOTIFY_READ or decision.is_read:
        # Mark read without incrementing unread badges or popping the floating pane;
        # silently refresh any already-open viewer so the item appears in read history.
        tmux_ctl.signal_live_viewers()
        if parsed.emit_decision:
            _emit_decision_json(
                decision,
                tags=merged_tags,
                source_pane=effective_pane,
                source_session=effective_session,
                summary=summary,
            )
        return 0

    _sync_badges(store, tmux_ctl)
    tmux_ctl.open_or_signal_viewer(self_bin, session=source_session)
    if parsed.emit_decision:
        _emit_decision_json(
            decision,
            tags=merged_tags,
            source_pane=effective_pane,
            source_session=effective_session,
            summary=summary,
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
