"""SQLite WAL-backed notification store with sorting, bulk archive, and retention."""

from __future__ import annotations

from collections.abc import Callable, Sequence
from dataclasses import dataclass
import os
from pathlib import Path
import sqlite3
import time
from typing import TypeVar

from tmux_notify._compat import DATACLASS_SLOTS
from tmux_notify.config import RetentionConfig, normalize_tags
from tmux_notify.sanitize import sanitize_plain_text, sanitize_text, sanitize_title

_T = TypeVar("_T")

_URGENT_SQL_EXPR = "((',' || tags || ',') LIKE '%,urgent,%')"

_SCHEMA_STATEMENTS = (
    """
    CREATE TABLE IF NOT EXISTS notifications (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        created_at REAL NOT NULL,
        title TEXT NOT NULL,
        message TEXT NOT NULL,
        source_pane TEXT,
        source_session TEXT,
        is_read INTEGER NOT NULL DEFAULT 0,
        is_archived INTEGER NOT NULL DEFAULT 0,
        read_at REAL,
        archived_at REAL,
        tags TEXT NOT NULL DEFAULT '',
        summary TEXT NOT NULL DEFAULT ''
    )
    """,
    """
    CREATE INDEX IF NOT EXISTS idx_notifications_active
        ON notifications (is_archived, is_read, created_at DESC, id DESC)
    """,
    """
    CREATE INDEX IF NOT EXISTS idx_notifications_created
        ON notifications (created_at DESC, id DESC)
    """,
)

_LOCK_RETRY_ATTEMPTS = 20
_SQLITE_TIMEOUT_SEC = 5.0
_SQLITE_BUSY_TIMEOUT_MS = 5000
_DELETE_CHUNK_SIZE = 500


@dataclass(frozen=True, **DATACLASS_SLOTS)
class Notification:
    """Stored notification record."""

    id: int
    created_at: float
    title: str
    message: str
    source_pane: str | None
    source_session: str | None
    is_read: bool
    is_archived: bool
    read_at: float | None
    archived_at: float | None
    tags: tuple[str, ...] = ()
    summary: str = ""

    @property
    def is_urgent(self) -> bool:
        """Return True when this notification carries the ``urgent`` tag."""
        return "urgent" in self.tags


def _resolve_now(now: float | None) -> float:
    return time.time() if now is None else float(now)


def _serialize_tags(tags: Sequence[str]) -> str:
    return ",".join(normalize_tags(tags))


def _deserialize_tags(raw: str | None) -> tuple[str, ...]:
    if not raw:
        return ()
    return normalize_tags([raw])


def _row_to_notification(row: sqlite3.Row) -> Notification:
    cols = row.keys()
    raw_tags = row["tags"] if "tags" in cols else ""
    raw_summary = row["summary"] if "summary" in cols else ""
    return Notification(
        id=int(row["id"]),
        created_at=float(row["created_at"]),
        title=str(row["title"]),
        message=str(row["message"]),
        source_pane=row["source_pane"],
        source_session=row["source_session"],
        is_read=bool(row["is_read"]),
        is_archived=bool(row["is_archived"]),
        read_at=float(row["read_at"]) if row["read_at"] is not None else None,
        archived_at=(
            float(row["archived_at"]) if row["archived_at"] is not None else None
        ),
        tags=_deserialize_tags(raw_tags),
        summary=str(raw_summary or ""),
    )


def _is_lock_error(exc: sqlite3.OperationalError) -> bool:
    msg = str(exc).lower()
    return "locked" in msg or "busy" in msg


class NotificationStore:
    """Thread- and process-safe SQLite WAL notification store."""

    def __init__(self, db_path: Path, retention: RetentionConfig) -> None:
        self.db_path = Path(db_path)
        self.retention = retention

        parent = self.db_path.parent
        existed = parent.exists()
        parent.mkdir(parents=True, exist_ok=True, mode=0o700)
        if not existed:
            os.chmod(parent, 0o700)

        self._init_schema()

    def _connect(self) -> sqlite3.Connection:
        conn = sqlite3.connect(
            self.db_path,
            timeout=_SQLITE_TIMEOUT_SEC,
            isolation_level=None,
        )
        conn.row_factory = sqlite3.Row
        conn.execute(f"PRAGMA busy_timeout={_SQLITE_BUSY_TIMEOUT_MS};")
        return conn

    def _execute_with_retry(
        self,
        fn: Callable[[sqlite3.Connection], _T],
        *,
        write: bool,
        init_wal: bool = False,
    ) -> _T:
        for attempt in range(_LOCK_RETRY_ATTEMPTS):
            conn = self._connect()
            try:
                if init_wal:
                    conn.execute("PRAGMA journal_mode=WAL;")
                    conn.execute("PRAGMA synchronous=NORMAL;")
                if not write:
                    return fn(conn)
                conn.execute("BEGIN IMMEDIATE")
                try:
                    result = fn(conn)
                    conn.execute("COMMIT")
                    return result
                except Exception:
                    if conn.in_transaction:
                        conn.execute("ROLLBACK")
                    raise
            except sqlite3.OperationalError as exc:
                if _is_lock_error(exc) and attempt + 1 < _LOCK_RETRY_ATTEMPTS:
                    time.sleep(0.005 * (attempt + 1))
                    continue
                raise
            finally:
                conn.close()
        raise RuntimeError("Exceeded SQLite lock retry attempts")

    def _init_schema(self) -> None:
        def _apply(conn: sqlite3.Connection) -> None:
            for stmt in _SCHEMA_STATEMENTS:
                conn.execute(stmt)
            # Backward-compatible schema migration for pre-tag notification DBs.
            existing_cols = {
                str(row["name"])
                for row in conn.execute("PRAGMA table_info(notifications)").fetchall()
            }
            if "tags" not in existing_cols:
                conn.execute(
                    "ALTER TABLE notifications ADD COLUMN tags TEXT NOT NULL DEFAULT ''"
                )
            if "summary" not in existing_cols:
                conn.execute(
                    "ALTER TABLE notifications ADD COLUMN summary TEXT NOT NULL DEFAULT ''"
                )

        self._execute_with_retry(_apply, write=True, init_wal=True)

    def _run_write(self, fn: Callable[[sqlite3.Connection], _T]) -> _T:
        return self._execute_with_retry(fn, write=True)

    def _run_read(self, fn: Callable[[sqlite3.Connection], _T]) -> _T:
        return self._execute_with_retry(fn, write=False)

    def _apply_retention_in_tx(
        self, conn: sqlite3.Connection, ts: float
    ) -> tuple[int, int]:
        archived_cnt = 0
        if self.retention.auto_archive_hours > 0:
            archive_cutoff = ts - self.retention.auto_archive_hours * 3600.0
            cur = conn.execute(
                """
                UPDATE notifications
                SET is_archived = 1, archived_at = ?
                WHERE is_archived = 0 AND created_at <= ?
                """,
                (ts, archive_cutoff),
            )
            archived_cnt = cur.rowcount

        pruned_cnt = 0
        if self.retention.max_age_days > 0:
            age_cutoff = ts - self.retention.max_age_days * 86400.0
            cur = conn.execute(
                "DELETE FROM notifications WHERE created_at < ?",
                (age_cutoff,),
            )
            pruned_cnt += cur.rowcount

        if self.retention.max_entries >= 0:
            cur = conn.execute(
                """
                DELETE FROM notifications
                WHERE id NOT IN (
                    SELECT id FROM notifications
                    ORDER BY created_at DESC, id DESC
                    LIMIT ?
                )
                """,
                (self.retention.max_entries,),
            )
            pruned_cnt += cur.rowcount

        return archived_cnt, pruned_cnt

    # Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
    # Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
    def insert(
        self,
        title: str,
        message: str,
        source_pane: str | None = None,
        source_session: str | None = None,
        now: float | None = None,
        *,
        is_read: bool = False,
        is_archived: bool = False,
        tags: Sequence[str] = (),
        summary: str = "",
    ) -> Notification:
        """Sanitize and insert a notification, enforcing retention atomically.

        Args:
            title: Notification title (defaults to ``"NOTIFICATION"`` if blank).
            message: Notification body text.
            source_pane: Optional originating tmux pane ID (e.g. ``"%12"``).
            source_session: Optional originating tmux session name.
            now: Optional epoch timestamp override for deterministic tests.
            is_read: When ``True``, inserts the notification already marked
                read (``is_read=1``, ``read_at=now``) so it appears in active
                history without incrementing unread badges.
            is_archived: When ``True``, inserts the notification already
                archived (``is_archived=1``, ``archived_at=now``) so it stays
                in history without incrementing unread counts.
            tags: Optional sequence of tag tokens (e.g. ``("urgent",)``).
            summary: Optional plain-text glanceable overview summary stored
                separately from the raw notification message body.

        Returns:
            The persisted ``Notification`` record.

        Usage Example:
            >>> notif = store.insert("gtd-inbox", "Synced", is_archived=True)
            >>> notif.is_archived
            True
        """
        ts = _resolve_now(now)
        clean_title = sanitize_title(title) or "NOTIFICATION"
        clean_message = sanitize_text(message)
        clean_summary = sanitize_plain_text(summary) if summary else ""
        read_int = 1 if is_read else 0
        read_at = ts if is_read else None
        archived_int = 1 if is_archived else 0
        archived_at = ts if is_archived else None
        tags_str = _serialize_tags(tags)

        def _tx(conn: sqlite3.Connection) -> Notification:
            cur = conn.execute(
                """
                INSERT INTO notifications (
                    created_at, title, message, source_pane, source_session,
                    is_read, read_at, is_archived, archived_at, tags, summary
                )
                VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                (
                    ts,
                    clean_title,
                    clean_message,
                    source_pane,
                    source_session,
                    read_int,
                    read_at,
                    archived_int,
                    archived_at,
                    tags_str,
                    clean_summary,
                ),
            )
            notif_id = cur.lastrowid
            row = conn.execute(
                "SELECT * FROM notifications WHERE id = ?",
                (notif_id,),
            ).fetchone()
            assert row is not None
            notif = _row_to_notification(row)
            self._apply_retention_in_tx(conn, ts)
            return notif

        return self._run_write(_tx)

    def apply_retention(self, now: float | None = None) -> tuple[int, int]:
        """Auto-archive aged active entries and prune expired or excess rows."""
        ts = _resolve_now(now)
        return self._run_write(lambda conn: self._apply_retention_in_tx(conn, ts))

    def list_active(self, now: float | None = None) -> list[Notification]:
        """Return unarchived notifications ordered urgent-first within unread then read."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> list[Notification]:
            self._apply_retention_in_tx(conn, ts)
            rows = conn.execute(
                f"""
                SELECT * FROM notifications
                WHERE is_archived = 0
                ORDER BY
                    is_read ASC,
                    CASE WHEN {_URGENT_SQL_EXPR} THEN 0 ELSE 1 END ASC,
                    created_at DESC,
                    id DESC
                """
            ).fetchall()
            return [_row_to_notification(row) for row in rows]

        return self._run_write(_tx)

    def list_all(self, now: float | None = None) -> list[Notification]:
        """Return all notifications (active and archived) ordered newest-first."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> list[Notification]:
            self._apply_retention_in_tx(conn, ts)
            rows = conn.execute(
                """
                SELECT * FROM notifications
                ORDER BY created_at DESC, id DESC
                """
            ).fetchall()
            return [_row_to_notification(row) for row in rows]

        return self._run_write(_tx)

    def get(self, notif_id: int) -> Notification | None:
        """Fetch a single notification by id, or None if missing."""

        def _tx(conn: sqlite3.Connection) -> Notification | None:
            row = conn.execute(
                "SELECT * FROM notifications WHERE id = ?",
                (notif_id,),
            ).fetchone()
            return _row_to_notification(row) if row is not None else None

        return self._run_read(_tx)

    def unread_count(self, now: float | None = None) -> int:
        """Return count of active unread notifications after applying retention."""
        return self.badge_counts(now=now)[0]

    def urgent_count(self, now: float | None = None) -> int:
        """Return count of active unread urgent notifications after applying retention."""
        return self.badge_counts(now=now)[1]

    def badge_counts(self, now: float | None = None) -> tuple[int, int]:
        """Return ``(unread_count, urgent_unread_count)`` atomically after retention.

        Args:
            now: Optional epoch timestamp override for deterministic tests.

        Returns:
            Tuple ``(total_unread, urgent_unread)`` for active notifications.

        Usage Example:
            >>> unread, urgent = store.badge_counts()
            >>> urgent <= unread
            True
        """
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> tuple[int, int]:
            self._apply_retention_in_tx(conn, ts)
            row = conn.execute(
                f"""
                SELECT
                    COUNT(*) AS unread_cnt,
                    COALESCE(
                        SUM(CASE WHEN {_URGENT_SQL_EXPR} THEN 1 ELSE 0 END),
                        0
                    ) AS urgent_cnt
                FROM notifications
                WHERE is_archived = 0 AND is_read = 0
                """
            ).fetchone()
            if row is None:
                return (0, 0)
            return (int(row["unread_cnt"]), int(row["urgent_cnt"]))

        return self._run_write(_tx)

    def mark_read(self, notif_id: int, now: float | None = None) -> bool:
        """Mark notification as read; return True if state changed."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> bool:
            cur = conn.execute(
                """
                UPDATE notifications
                SET is_read = 1, read_at = ?
                WHERE id = ? AND is_read = 0
                """,
                (ts, notif_id),
            )
            return cur.rowcount > 0

        return self._run_write(_tx)

    def archive(self, notif_id: int, now: float | None = None) -> bool:
        """Archive notification; return True if state changed."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> bool:
            cur = conn.execute(
                """
                UPDATE notifications
                SET is_archived = 1, archived_at = ?
                WHERE id = ? AND is_archived = 0
                """,
                (ts, notif_id),
            )
            return cur.rowcount > 0

        return self._run_write(_tx)

    def archive_all_read(self, now: float | None = None) -> int:
        """Archive all unarchived notifications that are already read."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> int:
            cur = conn.execute(
                """
                UPDATE notifications
                SET is_archived = 1, archived_at = ?
                WHERE is_archived = 0 AND is_read = 1
                """,
                (ts,),
            )
            return cur.rowcount

        return self._run_write(_tx)

    def archive_this_and_older(
        self, notif_id: int, now: float | None = None
    ) -> int:
        """Archive notif_id and all active notifications at or older than it."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> int:
            target = conn.execute(
                "SELECT created_at, id FROM notifications WHERE id = ?",
                (notif_id,),
            ).fetchone()
            if target is None:
                return 0
            cur = conn.execute(
                """
                UPDATE notifications
                SET is_archived = 1, archived_at = ?
                WHERE is_archived = 0
                  AND (created_at < ? OR (created_at = ? AND id <= ?))
                """,
                (ts, float(target["created_at"]), float(target["created_at"]), int(target["id"])),
            )
            return cur.rowcount

        return self._run_write(_tx)

    def archive_all(self, now: float | None = None) -> int:
        """Archive all currently active notifications."""
        ts = _resolve_now(now)

        def _tx(conn: sqlite3.Connection) -> int:
            cur = conn.execute(
                """
                UPDATE notifications
                SET is_archived = 1, archived_at = ?
                WHERE is_archived = 0
                """,
                (ts,),
            )
            return cur.rowcount

        return self._run_write(_tx)

    def delete_ids(self, ids: Sequence[int]) -> int:
        """Permanently delete notifications matching the given ids."""
        unique_ids = list(dict.fromkeys(int(notif_id) for notif_id in ids))
        if not unique_ids:
            return 0

        def _tx(conn: sqlite3.Connection) -> int:
            deleted = 0
            for start in range(0, len(unique_ids), _DELETE_CHUNK_SIZE):
                chunk = unique_ids[start : start + _DELETE_CHUNK_SIZE]
                placeholders = ",".join("?" for _ in chunk)
                cur = conn.execute(
                    f"DELETE FROM notifications WHERE id IN ({placeholders})",
                    chunk,
                )
                deleted += cur.rowcount
            return deleted

        return self._run_write(_tx)

    def delete_archived(self) -> int:
        """Permanently delete all archived notifications."""

        def _tx(conn: sqlite3.Connection) -> int:
            cur = conn.execute("DELETE FROM notifications WHERE is_archived = 1")
            return cur.rowcount

        return self._run_write(_tx)
