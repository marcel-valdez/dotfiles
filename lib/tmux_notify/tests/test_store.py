from __future__ import annotations

from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import sqlite3
import stat

from tmux_notify.config import RetentionConfig
from tmux_notify.store import Notification, NotificationStore


def test_active_sort_order_unread_newest_then_read_newest(tmp_path: Path) -> None:
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    n1 = store.insert("T1", "m1", now=1000.0)
    n2 = store.insert("T2", "m2", now=1010.0)
    n3 = store.insert("T3", "m3", now=1020.0)
    assert store.mark_read(n3.id, now=1025.0) is True
    assert store.mark_read(n1.id, now=1026.0) is True
    assert store.mark_read(n1.id, now=1027.0) is False
    assert store.mark_read(999999, now=1027.0) is False

    assert [n.id for n in store.list_active(now=1030.0)] == [n2.id, n3.id, n1.id]
    assert store.unread_count(now=1030.0) == 1

    got_n3 = store.get(n3.id)
    assert got_n3 is not None
    assert got_n3.is_read is True
    assert got_n3.read_at == 1025.0
    assert store.get(999999) is None


def test_single_and_bulk_archiving(tmp_path: Path) -> None:
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    n1 = store.insert("T1", "m1", now=1000.0)
    n2 = store.insert("T2", "m2", now=1000.0)  # identical timestamp tie-break by id
    n3 = store.insert("T3", "m3", now=1010.0)
    n4 = store.insert("T4", "m4", now=1020.0)
    store.mark_read(n4.id, now=1021.0)
    assert store.archive_all_read(now=1022.0) == 1
    assert [n.id for n in store.list_active(now=1022.0)] == [n3.id, n2.id, n1.id]
    # archive_this_and_older on n2 archives n2 and n1 (<= created_at, id <= n2.id), leaves n3
    assert store.archive_this_and_older(n2.id, now=1023.0) == 2
    assert [n.id for n in store.list_active(now=1023.0)] == [n3.id]
    assert store.archive_this_and_older(999999, now=1023.0) == 0
    assert store.archive_all(now=1024.0) == 1
    assert store.list_active(now=1024.0) == []


def test_auto_archive_24h_and_hard_retention_90d_and_max_entries(tmp_path: Path) -> None:
    store = NotificationStore(
        tmp_path / "n.db",
        RetentionConfig(auto_archive_hours=24, max_age_days=90, max_entries=5),
    )
    base = 10_000_000.0
    expired = store.insert("old91d", "x", now=base - 91 * 86400)
    aged_25h = store.insert("old25h", "x", now=base - 25 * 3600)
    fresh = [store.insert(f"f{i}", "x", now=base - 10 + i) for i in range(6)]
    archived_cnt, pruned_cnt = store.apply_retention(now=base)
    all_ids = [n.id for n in store.list_all(now=base)]
    assert expired.id not in all_ids
    assert aged_25h.id not in all_ids  # also evicted by max_entries=5 cap
    assert len(all_ids) == 5
    assert all_ids == [n.id for n in reversed(fresh[1:])]
    assert archived_cnt == 0  # fresh items already pruned/aged out during inserts
    assert pruned_cnt == 0

    # Verify auto-archive alone without hitting max_entries:
    store2 = NotificationStore(
        tmp_path / "n2.db",
        RetentionConfig(auto_archive_hours=24, max_age_days=90, max_entries=100),
    )
    old = store2.insert("25h", "x", now=base - 25 * 3600)
    cur = store2.insert("1h", "x", now=base - 3600)
    arch2, pruned2 = store2.apply_retention(now=base)
    assert arch2 == 0  # already archived at cur's insert when old hit exactly 24h
    assert pruned2 == 0
    assert [n.id for n in store2.list_active(now=base)] == [cur.id]
    old_loaded = store2.get(old.id)
    assert old_loaded is not None
    assert old_loaded.is_archived is True
    assert old_loaded.archived_at == base - 3600

    # Verify age pruning count after 90 days:
    arch3, pruned3 = store2.apply_retention(now=base + 91 * 86400)
    assert arch3 == 1  # cur auto-archived then both deleted by age
    assert pruned3 == 2
    assert store2.list_all(now=base + 91 * 86400) == []


def test_auto_archive_disabled_when_zero(tmp_path: Path) -> None:
    store = NotificationStore(
        tmp_path / "n.db",
        RetentionConfig(auto_archive_hours=0.0, max_age_days=90, max_entries=100),
    )
    base = 10_000_000.0
    old = store.insert("48h", "x", now=base - 48 * 3600)
    archived_cnt, pruned_cnt = store.apply_retention(now=base)
    assert (archived_cnt, pruned_cnt) == (0, 0)
    assert [n.id for n in store.list_active(now=base)] == [old.id]


def test_retention_exact_boundaries(tmp_path: Path) -> None:
    store = NotificationStore(
        tmp_path / "bounds.db",
        RetentionConfig(auto_archive_hours=24, max_age_days=90, max_entries=100),
    )
    base = 10_000_000.0
    just_over_90d = store.insert("over90d", "x", now=base - 90 * 86400 - 1.0)
    exact_90d = store.insert("exact90d", "x", now=base - 90 * 86400)
    exact_24h = store.insert("exact24h", "x", now=base - 24 * 3600)
    under_24h = store.insert("under24h", "x", now=base - 24 * 3600 + 1.0)

    archived_cnt, pruned_cnt = store.apply_retention(now=base)
    assert archived_cnt == 1  # exact_24h newly archived (older 90d items archived on earlier inserts)
    assert pruned_cnt == 1  # just_over_90d

    assert store.get(just_over_90d.id) is None
    exact_90d_row = store.get(exact_90d.id)
    exact_24h_row = store.get(exact_24h.id)
    under_24h_row = store.get(under_24h.id)
    assert exact_90d_row is not None and exact_90d_row.is_archived is True
    assert exact_24h_row is not None and exact_24h_row.is_archived is True
    assert exact_24h_row.archived_at == base
    assert under_24h_row is not None and under_24h_row.is_archived is False


def test_list_all_sort_tiebreak_across_states_and_query_paths_apply_retention(
    tmp_path: Path,
) -> None:
    base = 10_000_000.0

    # list_all sorts strictly by created_at DESC, id DESC regardless of read/archived state.
    sort_store = NotificationStore(
        tmp_path / "sort.db", RetentionConfig(24, 90, 2000)
    )
    a = sort_store.insert("A", "m", now=base)
    b = sort_store.insert("B", "m", now=base)
    c = sort_store.insert("C", "m", now=base)
    d = sort_store.insert("D", "m", now=base + 10.0)
    sort_store.mark_read(a.id, now=base + 20.0)
    sort_store.archive(b.id, now=base + 20.0)
    sort_store.mark_read(d.id, now=base + 20.0)
    sort_store.archive(d.id, now=base + 20.0)
    assert [n.id for n in sort_store.list_all(now=base + 30.0)] == [
        d.id,
        c.id,
        b.id,
        a.id,
    ]

    # list_active(now) applies retention without calling apply_retention(now) first.
    s_active = NotificationStore(
        tmp_path / "q_active.db", RetentionConfig(24, 90, 100)
    )
    s_active.insert("old", "x", now=base - 24 * 3600)
    fresh_a = s_active.insert("fresh", "x", now=base - 60)
    assert [n.id for n in s_active.list_active(now=base)] == [fresh_a.id]

    # list_all(now) applies retention without calling apply_retention(now) first.
    s_all = NotificationStore(
        tmp_path / "q_all.db", RetentionConfig(24, 90, 100)
    )
    s_all.insert("expired", "x", now=base - 90 * 86400 - 1.0)
    exact_24 = s_all.insert("exact24", "x", now=base - 24 * 3600)
    all_rows = s_all.list_all(now=base)
    assert [n.id for n in all_rows] == [exact_24.id]
    assert all_rows[0].is_archived is True

    # unread_count(now) applies retention without calling apply_retention(now) first.
    s_unread = NotificationStore(
        tmp_path / "q_unread.db", RetentionConfig(24, 90, 100)
    )
    s_unread.insert("aged", "x", now=base - 24 * 3600)
    s_unread.insert("fresh_unread", "x", now=base - 60)
    assert s_unread.unread_count(now=base) == 1


def test_delete_ids_any_state_and_delete_archived_only(tmp_path: Path) -> None:
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    u = store.insert("unread", "m", now=1000.0)
    a1 = store.insert("arch1", "m", now=1001.0)
    a2 = store.insert("arch2", "m", now=1002.0)
    assert store.archive(a1.id, now=1003.0) is True
    assert store.archive(a1.id, now=1003.5) is False
    assert store.archive(a2.id, now=1003.0) is True
    assert store.archive(999999, now=1003.0) is False

    assert store.delete_ids([]) == 0
    assert store.delete_ids([u.id, a1.id]) == 2  # deletes both unarchived and archived
    assert [n.id for n in store.list_all(now=1004.0)] == [a2.id]
    u2 = store.insert("keep_unread", "m", now=1005.0)
    assert store.delete_archived() == 1
    assert [n.id for n in store.list_all(now=1006.0)] == [u2.id]


def test_delete_ids_handles_large_batches(tmp_path: Path) -> None:
    store = NotificationStore(tmp_path / "n.db", RetentionConfig(24, 90, 2000))
    created = [store.insert(f"T{i}", "m", now=1000.0 + i) for i in range(600)]
    deleted = store.delete_ids([n.id for n in created[:550]])
    assert deleted == 550
    assert len(store.list_all(now=2000.0)) == 50


def test_insert_sanitizes_and_creates_secure_dir_and_wal(tmp_path: Path) -> None:
    db_path = tmp_path / "nested" / "notifications.db"
    store = NotificationStore(db_path, RetentionConfig(24, 90, 2000))

    mode = stat.S_IMODE(db_path.parent.stat().st_mode)
    assert mode == 0o700

    with sqlite3.connect(db_path) as conn:
        journal = conn.execute("PRAGMA journal_mode;").fetchone()[0]
    assert journal.lower() == "wal"

    n = store.insert(
        title="\x1b]0;evil\x07\n\t",
        message="hello\x1b[2J\x1b[31mred\x1b[0m\r\n\tworld",
        source_pane="%12",
        source_session="dev",
        now=5000.0,
    )
    assert isinstance(n, Notification)
    assert n.title == "NOTIFICATION"
    assert n.message == "hello\x1b[31mred\x1b[0m\n    world"
    assert n.source_pane == "%12"
    assert n.source_session == "dev"
    assert n.is_read is False
    assert n.is_archived is False
    assert n.read_at is None
    assert n.archived_at is None


def test_concurrent_wal_write_storm_respects_max_entries(tmp_path: Path) -> None:
    db_path = tmp_path / "storm.db"
    store = NotificationStore(
        db_path,
        RetentionConfig(auto_archive_hours=24, max_age_days=90, max_entries=15),
    )

    def _worker(idx: int) -> Notification:
        return store.insert(f"Title {idx}", f"Body {idx}")

    with ThreadPoolExecutor(max_workers=20) as pool:
        futures = [pool.submit(_worker, i) for i in range(20)]
        results = [fut.result() for fut in futures]

    assert len(results) == 20
    all_rows = store.list_all()
    assert len(all_rows) == 15


def test_backward_compatible_schema_migration_adds_tags_column(tmp_path: Path) -> None:
    db_path = tmp_path / "legacy.db"
    # Create a legacy pre-Task-07 database without the tags column.
    with sqlite3.connect(db_path) as conn:
        conn.execute(
            """
            CREATE TABLE notifications (
                id INTEGER PRIMARY KEY AUTOINCREMENT,
                created_at REAL NOT NULL,
                title TEXT NOT NULL,
                message TEXT NOT NULL,
                source_pane TEXT,
                source_session TEXT,
                is_read INTEGER NOT NULL DEFAULT 0,
                is_archived INTEGER NOT NULL DEFAULT 0,
                read_at REAL,
                archived_at REAL
            )
            """
        )
        conn.execute(
            """
            INSERT INTO notifications (
                created_at, title, message, source_pane, source_session
            ) VALUES (1000.0, 'LegacyTitle', 'LegacyBody', '%1', 'main')
            """
        )
        conn.commit()

    store = NotificationStore(db_path, RetentionConfig(24, 90, 2000))
    legacy_rows = store.list_active(now=1010.0)
    assert len(legacy_rows) == 1
    assert legacy_rows[0].title == "LegacyTitle"
    assert legacy_rows[0].tags == ()
    assert legacy_rows[0].is_urgent is False

    # Re-opening migrated DB is idempotent and supports tags cleanly.
    store2 = NotificationStore(db_path, RetentionConfig(24, 90, 2000))
    urgent_row = store2.insert(
        "NeedInput", "Approve?", tags=("Urgent", "ops"), now=1020.0
    )
    assert urgent_row.tags == ("urgent", "ops")
    assert urgent_row.is_urgent is True
    assert store2.badge_counts(now=1030.0) == (2, 1)


def test_insert_archived_directly_preserves_history_without_unread_increment(
    tmp_path: Path,
) -> None:
    store = NotificationStore(tmp_path / "arch.db", RetentionConfig(24, 90, 2000))
    n_arch = store.insert(
        "gtd-inbox",
        "Synced 3 tasks",
        source_session="gtd",
        now=1000.0,
        is_archived=True,
        tags=("gtd",),
    )
    assert n_arch.is_archived is True
    assert n_arch.archived_at == 1000.0
    assert n_arch.is_read is False
    assert n_arch.tags == ("gtd",)
    assert store.list_active(now=1005.0) == []
    assert store.unread_count(now=1005.0) == 0
    assert store.urgent_count(now=1005.0) == 0
    assert [n.id for n in store.list_all(now=1005.0)] == [n_arch.id]


def test_urgent_sort_priority_and_exact_urgent_badge_counts(tmp_path: Path) -> None:
    store = NotificationStore(tmp_path / "urgent.db", RetentionConfig(24, 90, 2000))
    # Older urgent unread, newer normal unread, nonurgent substring tag, read urgent, read normal.
    u_urgent = store.insert("UrgentOlder", "Need input", tags=("urgent",), now=1000.0)
    u_normal = store.insert("NormalNewer", "Done", tags=("nonurgent",), now=1010.0)
    r_urgent = store.insert("ReadUrgent", "Approved", tags=("urgent",), now=1020.0)
    r_normal = store.insert("ReadNormal", "Info", now=1030.0)
    arch_urgent = store.insert(
        "ArchivedUrgent", "Old alert", tags=("urgent",), now=1040.0, is_archived=True
    )

    store.mark_read(r_urgent.id, now=1035.0)
    store.mark_read(r_normal.id, now=1036.0)

    active = store.list_active(now=1050.0)
    # Order: unread urgent -> unread normal -> read urgent -> read normal.
    assert [n.id for n in active] == [u_urgent.id, u_normal.id, r_urgent.id, r_normal.id]
    assert arch_urgent.id not in [n.id for n in active]

    # Exact tag matching: 'nonurgent' and read/archived urgent rows must not inflate urgent_count.
    assert store.badge_counts(now=1050.0) == (2, 1)
    assert store.unread_count(now=1050.0) == 2
    assert store.urgent_count(now=1050.0) == 1

    # Marking the unread urgent item read drops urgent_count to 0 immediately.
    store.mark_read(u_urgent.id, now=1055.0)
    assert store.badge_counts(now=1060.0) == (1, 0)


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
def test_insert_pre_read_keeps_active_without_incrementing_unread_badges(
    tmp_path: Path,
) -> None:
    store = NotificationStore(tmp_path / "preread.db", RetentionConfig(24, 90, 2000))
    unread = store.insert("Unread", "Needs review", now=1000.0)
    preread = store.insert(
        "Ambiguous",
        "Uncertain step",
        source_pane="%9",
        now=1010.0,
        is_read=True,
    )

    assert preread.is_read is True
    assert preread.read_at == 1010.0
    assert preread.is_archived is False
    assert preread.source_pane == "%9"
    assert store.badge_counts(now=1020.0) == (1, 0)
    active = store.list_active(now=1020.0)
    assert [n.id for n in active] == [unread.id, preread.id]


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_insert_persists_sanitized_summary_separately_from_message(
    tmp_path: Path,
) -> None:
    store = NotificationStore(tmp_path / "summary.db", RetentionConfig(24, 90, 2000))
    notif = store.insert(
        "Jetski Run Completed",
        "Workspace [ws]: Agent finished in 84s",
        summary="Notification filter: passed 251 tests, ready to commit.\x1b[31m",
        now=1000.0,
    )
    assert notif.summary == "Notification filter: passed 251 tests, ready to commit."
    assert notif.message == "Workspace [ws]: Agent finished in 84s"
    reloaded = store.get(notif.id)
    assert reloaded is not None
    assert reloaded.summary == "Notification filter: passed 251 tests, ready to commit."


# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
def test_legacy_db_without_summary_column_migrates_cleanly(tmp_path: Path) -> None:
    import sqlite3

    db_path = tmp_path / "legacy_no_summary.db"
    conn = sqlite3.connect(db_path)
    conn.execute(
        """
        CREATE TABLE notifications (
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
            tags TEXT NOT NULL DEFAULT ''
        )
        """
    )
    conn.execute(
        """
        INSERT INTO notifications (created_at, title, message, is_read, is_archived, tags)
        VALUES (1000.0, 'Old', 'Legacy row', 0, 0, '')
        """
    )
    conn.commit()
    conn.close()

    store = NotificationStore(db_path, RetentionConfig(24, 90, 2000))
    rows = store.list_all(now=1010.0)
    assert len(rows) == 1
    assert rows[0].title == "Old"
    assert rows[0].summary == ""

    new_row = store.insert("New", "Raw body", summary="ASRF: rollout ready.", now=1020.0)
    assert new_row.summary == "ASRF: rollout ready."
