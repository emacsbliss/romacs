//! An old index has display text where the original mail distinguished names from mailboxes.

use romacs_mail::db::index::index_maildir;
use romacs_mail::db::schema::{open_writer, open_writer_telling};
use romacs_mail::model::MailConfig;
use rusqlite::Connection;
use std::path::{Path, PathBuf};

fn delivered(tmp: &Path, raw: &str) -> (PathBuf, PathBuf, MailConfig) {
    let db = tmp.join("index.sqlite");
    let root = tmp.join("Mail");
    let cur = root.join("Inbox/cur");
    std::fs::create_dir_all(&cur).expect("maildir");
    let config = MailConfig { root: root.to_string_lossy().into_owned(), ..MailConfig::default() };
    let path = cur.join("one:2,S");
    std::fs::write(&path, raw).expect("write");
    (db, path, config)
}

fn indexed(tmp: &Path, raw: &str) -> (PathBuf, PathBuf, MailConfig, Connection) {
    let (db, path, config) = delivered(tmp, raw);
    let mut conn = open_writer(&db).expect("open");
    index_maildir(&mut conn, &config, |_, _| {}).expect("bulk");
    (db, path, config, conn)
}

fn postings(conn: &Connection) -> Vec<String> {
    let mut rows = conn.prepare(
        "SELECT role || ' ' || address || ' ' || original || ' ' || name
         FROM mailboxes ORDER BY role, address",
    ).expect("mailboxes");
    rows.query_map([], |r| r.get(0)).expect("query").collect::<Result<_, _>>().expect("rows")
}

fn upgrade(db: &Path, conn: Connection) -> Connection {
    conn.execute_batch(
        "DROP TRIGGER queue_mailboxes; DROP TRIGGER forget_mailboxes; DROP TRIGGER queue_removed_copy;
         DROP TABLE mailboxes; DROP TABLE mailbox_pending; DROP TABLE removed_copies;",
    ).expect("old index");
    drop(conn);
    let mut upgrading = false;
    let conn = open_writer_telling(db, || upgrading = true).expect("upgrade");
    assert!(upgrading);
    conn
}

#[test]
fn upgrade_distinguishes_display_names_from_recipients() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: Ann <Ann@X>, Second <s@x>\n\
               To: \"Nobody <fake@x>\"\nTo: Team: \"Doe, Jo\" <Jo@x>, B <b@x>;\nCc: jo@x, c@x, Nobody\n\nBody";
    let (db, _, _, conn) = indexed(tmp.path(), raw);
    let fresh = postings(&conn);
    assert_eq!(fresh, [
        "0 ann@x Ann@X Ann", "0 s@x s@x Second", "1 b@x b@x B", "1 c@x c@x ", "1 jo@x Jo@x Doe, Jo",
    ]);
    let conn = upgrade(&db, conn);
    assert_eq!(postings(&conn), fresh);
    conn.execute("DELETE FROM messages", []).expect("older build forgets mail");
    assert!(postings(&conn).is_empty());
}

#[test]
fn upgrade_matches_the_copy_that_supplied_the_row() {
    let repeated = "Message-ID: <one@x>\nFrom: a@x\nTo: team@x\n\nBody";
    let quoted = "Message-ID: <one@x>\nFrom: a@x\nTo: \"Nobody <fake@x>\"\n\nBody";
    for (original, copy, ambiguous) in [
        (repeated, repeated.replace("To: team@x", "To: other@x\nTo: team@x"), false),
        (quoted, quoted.replace('"', "").replace("Body", "BodyXX"), true),
        (quoted, quoted.to_owned(), false),
    ] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let (db, _, config, mut conn) = indexed(tmp.path(), original);
        let earlier = tmp.path().join("Mail/A/cur");
        std::fs::create_dir_all(&earlier).expect("maildir");
        std::fs::write(earlier.join("two:2,S"), &copy).expect("write copy");
        let stats = index_maildir(&mut conn, &config, |_, _| {}).expect("copy");
        assert_eq!((stats.files_scanned, stats.messages_added), (1, 0));
        let fresh = postings(&conn);
        let conn = upgrade(&db, conn);
        if ambiguous {
            assert_eq!(original.len(), copy.len());
            assert!(postings(&conn).is_empty());
            assert!(conn.prepare("SELECT 1 FROM mailbox_pending").expect("pending").exists([]).expect("query"));
        } else {
            assert_eq!(postings(&conn), fresh);
        }
    }
}

#[test]
fn older_writer_and_an_unavailable_header_are_repaired() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: b@x\n\nBody";
    let (db, path, config, conn) = indexed(tmp.path(), raw);
    let fresh = postings(&conn);
    conn.execute_batch(
        "CREATE TEMP TABLE saved AS SELECT * FROM messages;
         DELETE FROM messages; INSERT INTO messages SELECT * FROM saved;",
    ).expect("older build replaces row");
    drop(conn);

    std::fs::remove_file(&path).expect("temporarily absent");
    let conn = open_writer(&db).expect("upgrade");
    assert!(postings(&conn).is_empty());
    drop(conn);
    let mut conn = open_writer_telling(&db, || panic!("upgrade again")).expect("reopen");
    for changed in [raw.replace("b@x", "c@x"), raw.replace("To: b@x", "To: other@x\nTo: b@x")] {
        std::fs::write(&path, changed).expect("different recipients");
        index_maildir(&mut conn, &config, |_, _| {}).expect("rescan");
        assert!(postings(&conn).is_empty());
    }
    std::fs::write(&path, raw).expect("restored");
    let stats = index_maildir(&mut conn, &config, |_, _| {}).expect("retry");
    assert!(!stats.changed_threads.is_empty());
    assert!(stats.contacts_changed());
    assert_eq!(postings(&conn), fresh);
}

#[test]
fn an_index_without_a_saved_root_recovers_on_reopen() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: b@x\n\nBody";
    let (db, path, _, conn) = indexed(tmp.path(), raw);
    let fresh = postings(&conn);
    std::fs::remove_file(&path).expect("temporarily absent");
    let conn = upgrade(&db, conn);
    assert!(postings(&conn).is_empty());
    drop(conn);
    std::fs::write(&path, raw).expect("restored");
    let conn = open_writer_telling(&db, || panic!("upgrade again")).expect("reopen");
    assert_eq!(postings(&conn), fresh);
}

#[test]
fn a_flag_rename_changes_the_thread_without_reloading_contacts() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: b@x\n\nBody";
    let (_, path, config, mut conn) = indexed(tmp.path(), raw);
    let renamed = path.with_file_name("one:2,");
    std::fs::rename(&path, &renamed).expect("mark unread");
    let dir = std::fs::File::open(path.parent().expect("cur")).expect("open cur");
    dir.set_modified(std::time::SystemTime::UNIX_EPOCH).expect("distinct directory mtime");
    let flags = index_maildir(&mut conn, &config, |_, _| {}).expect("flags");
    assert!(!flags.changed_threads.is_empty());
    assert!(!flags.contacts_changed());

    std::fs::remove_file(renamed).expect("remove last copy");
    let removed = index_maildir(&mut conn, &config, |_, _| {}).expect("remove");
    assert!(removed.contacts_changed());
    assert!(postings(&conn).is_empty());
}

fn remove(path: &Path) {
    std::fs::remove_file(path).expect("remove copy");
    let dir = std::fs::File::open(path.parent().expect("cur")).expect("open cur");
    dir.set_modified(std::time::SystemTime::UNIX_EPOCH).expect("distinct directory mtime");
}

#[test]
fn an_existing_copy_with_the_same_size_and_mtime_is_not_a_rename() {
    for extra in ["", "To: team@host.org\n"] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let raw = format!("Message-ID: <one@x>\nFrom: a@x\nTo: bob@host.org\n{extra}\nBody");
        let (_, first, config, mut conn) = indexed(tmp.path(), &raw);
        let fresh = postings(&conn);
        let time = first.metadata().expect("metadata").modified().expect("mtime");
        let copy = |folder: &str, to: &str| {
            let path = tmp.path().join(format!("Mail/{folder}/cur/one:2,S"));
            std::fs::create_dir_all(path.parent().expect("cur")).expect("maildir");
            std::fs::write(&path, raw.replace("bob", to)).expect("copy");
            std::fs::File::open(&path).expect("open copy").set_modified(time).expect("same mtime");
            path
        };
        copy("A", "ann");
        let third = copy("Z", "bob");
        let added = index_maildir(&mut conn, &config, |_, _| {}).expect("copy");
        assert_eq!((added.files_scanned, added.messages_added), (2, 0));
        assert!(!added.contacts_changed());

        remove(&third);
        let kept = index_maildir(&mut conn, &config, |_, _| {}).expect("remove duplicate");
        assert_eq!(kept.files_removed, 1);
        assert_eq!(postings(&conn), fresh);
        assert!(!kept.contacts_changed());

        remove(&first);
        let stats = index_maildir(&mut conn, &config, |_, _| {}).expect("reread");
        assert!(stats.contacts_changed());
        assert_eq!(postings(&conn), fresh.iter().map(|value| value.replace("bob", "ann")).collect::<Vec<_>>());
    }
}

#[test]
fn the_surviving_copy_supplies_the_searchable_body() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: bob@host.org\n\nred";
    let (_, first, config, mut conn) = indexed(tmp.path(), raw);
    let second = tmp.path().join("Mail/Other/cur/two:2,S");
    std::fs::create_dir_all(second.parent().expect("cur")).expect("maildir");
    std::fs::write(&second, raw.replace("red", "tan")).expect("other body");
    std::fs::File::open(&second).expect("open copy").set_modified(std::time::SystemTime::UNIX_EPOCH).expect("different mtime");
    let added = index_maildir(&mut conn, &config, |_, _| {}).expect("copy");
    assert_eq!((added.files_scanned, added.messages_added), (1, 0));

    assert_eq!(count(&conn, "to:bob@host.org red"), 1);
    remove(&first);
    let stats = index_maildir(&mut conn, &config, |_, _| {}).expect("remove original");
    assert_eq!(stats.files_removed, 1);
    assert_eq!(count(&conn, "to:bob@host.org red"), 0);
    assert_eq!(count(&conn, "to:bob@host.org tan"), 1);
}

fn count(conn: &Connection, query: &str) -> i64 {
    let clock = romacs_mail::db::eval::Clock { now: 0, utc_offset: 0 };
    romacs_mail::db::search::execute_count(conn, &crate::support::loaded(conn), query, clock).expect("count")
}

#[test]
fn an_unavailable_survivor_waits_for_a_full_reread() {
    for reopen in [false, true] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: bob@host.org\n\nred";
        let (db, first, config, mut conn) = indexed(tmp.path(), raw);
        let other = tmp.path().join("Mail/Other");
        let offline = tmp.path().join("Offline");
        std::fs::create_dir_all(other.join("cur")).expect("maildir");
        let copy = raw.replace("bob", "anne").replace("red", "tan");
        std::fs::write(other.join("cur/two:2,S"), copy).expect("copy");
        index_maildir(&mut conn, &config, |_, _| {}).expect("copy");
        crate::support::apply_tags(&mut conn, "to:bob@host.org", &["mine".into()], &[], 0, 0, true).expect("tag");
        let id = |conn: &Connection| conn.query_row("SELECT id FROM messages", [], |r| r.get::<_, i64>(0)).expect("id");
        let before = id(&conn);

        std::fs::rename(&other, &offline).expect("offline");
        remove(&first);
        let gone = index_maildir(&mut conn, &config, |_, _| {}).expect("unreadable");
        assert!(gone.contacts_changed());
        assert_eq!(count(&conn, "to:bob@host.org"), 0);
        assert_eq!(count(&conn, "not to:anne@host.org"), 0);
        assert_eq!(count(&conn, "red"), 0);

        std::fs::rename(&offline, &other).expect("restore unchanged directory");
        if reopen {
            drop(conn);
            conn = open_writer_telling(&db, || panic!("upgrade again")).expect("reopen");
        } else {
            let retry = index_maildir(&mut conn, &config, |_, _| {}).expect("retry");
            assert!(retry.contacts_changed());
            assert!(!retry.changed_threads.is_empty());
        }
        assert_eq!(id(&conn), before);
        assert_eq!(count(&conn, "tag:mine to:anne@host.org tan"), 1);
        assert_eq!(count(&conn, "not to:bob@host.org"), 1);
    }
}

#[test]
fn deleting_all_copies_in_one_scan_leaves_no_retry() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: bob@host.org\n\nred";
    let (_, first, config, mut conn) = indexed(tmp.path(), raw);
    let second = tmp.path().join("Mail/Other/cur/two:2,S");
    std::fs::create_dir_all(second.parent().expect("cur")).expect("maildir");
    std::fs::write(&second, raw).expect("copy");
    index_maildir(&mut conn, &config, |_, _| {}).expect("copy");
    remove(&first);
    remove(&second);
    let gone = index_maildir(&mut conn, &config, |_, _| {}).expect("remove all");
    assert_eq!(gone.files_removed, 2);
    assert!(!conn.prepare("SELECT 1 FROM messages UNION ALL SELECT 1 FROM mailbox_pending").expect("rows").exists([]).expect("query"));
}

#[test]
fn the_next_delivery_can_have_the_same_directory_timestamp() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: bob@host.org\n\nred";
    let (db, first, config) = delivered(tmp.path(), raw);
    let cur = first.parent().expect("cur");
    let dir = std::fs::File::open(cur).expect("open directory");
    // Ahead of the clock, so a slow test never outlives the tick.
    let tick = std::time::SystemTime::now() + std::time::Duration::from_hours(1);
    dir.set_modified(tick).expect("tick");
    let mut conn = open_writer(&db).expect("open");
    index_maildir(&mut conn, &config, |_, _| {}).expect("bulk");
    std::fs::write(cur.join("two:2,S"), raw.replace("one", "two")).expect("deliver");
    dir.set_modified(tick).expect("same tick");
    index_maildir(&mut conn, &config, |_, _| {}).expect("delivery");
    assert_eq!(count(&conn, "to:bob@host.org"), 2);
    std::fs::remove_file(first).expect("remove original");
    dir.set_modified(tick).expect("same tick");
    index_maildir(&mut conn, &config, |_, _| {}).expect("removal");
    assert_eq!(count(&conn, "to:bob@host.org"), 1);
}

#[test]
fn an_older_writer_can_mistake_another_copy_for_a_rename() {
    for first_indexed_by_old_writer in [false, true] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let raw = "Message-ID: <one@x>\nFrom: a@x\nTo: bob@host.org\n\nred";
        let (db, first, config, mut conn) = indexed(tmp.path(), raw);
        let other = tmp.path().join("Mail/Other/cur/two:2,S");
        std::fs::create_dir_all(other.parent().expect("cur")).expect("maildir");
        std::fs::write(&other, raw.replace("bob", "ann").replace("red", "tan")).expect("copy");
        let mtime = first.metadata().expect("stat").modified().expect("mtime");
        std::fs::File::open(&other).expect("copy").set_modified(mtime).expect("mtime");
        index_maildir(&mut conn, &config, |_, _| {}).expect("copy");
        assert_eq!(count(&conn, "to:bob@host.org red"), 1);
        if first_indexed_by_old_writer {
            conn.execute_batch(
                "CREATE TEMP TABLE saved AS SELECT * FROM messages;
                 DELETE FROM messages; INSERT INTO messages SELECT * FROM saved;",
            ).expect("older build adds original");
        }
        // The old writer deletes the file row alone for a same-size, same-time survivor.
        remove(&first);
        conn.execute("DELETE FROM files WHERE path = ?1", [first.to_string_lossy()]).expect("old scan");
        drop(conn);
        let conn = open_writer(&db).expect("reopen");
        assert_eq!(count(&conn, "to:ann@host.org tan"), 1);
        assert_eq!(count(&conn, "not to:ann@host.org"), 0);
        assert_eq!(count(&conn, "to:bob@host.org or red"), 0);
    }
}
