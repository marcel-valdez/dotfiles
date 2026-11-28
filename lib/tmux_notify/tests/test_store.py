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
    assert arch2 == 1
    assert pruned2 == 0
    assert [n.id for n in store2.list_active(now=base)] == [cur.id]
    old_loaded = store2.get(old.id)
    assert old_loaded is not None
    assert old_loaded.is_archived is True
    assert old_loaded.archived_at == base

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
