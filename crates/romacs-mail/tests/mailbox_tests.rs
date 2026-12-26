//! An old index has display text where the original mail distinguished names from mailboxes.

use romacs_mail::db::index::index_maildir;
use romacs_mail::db::schema::{open_writer, open_writer_telling};
use romacs_mail::model::MailConfig;
use rusqlite::Connection;
use std::path::{Path, PathBuf};

fn indexed(tmp: &Path, raw: &str) -> (PathBuf, PathBuf, MailConfig, Connection) {
    let db = tmp.join("index.sqlite");
    let root = tmp.join("Mail");
    let cur = root.join("Inbox/cur");
    std::fs::create_dir_all(&cur).expect("maildir");
    let config = MailConfig { root: root.to_string_lossy().into_owned(), ..MailConfig::default() };
    let path = cur.join("one:2,S");
    std::fs::write(&path, raw).expect("write");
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
    conn.execute_batch(
        "DROP TRIGGER queue_mailboxes; DROP TRIGGER forget_mailboxes;
         DROP TABLE mailboxes; DROP TABLE mailbox_pending;",
    ).expect("old index");
    drop(conn);
    let mut upgrading = false;
    let conn = open_writer_telling(&db, || upgrading = true).expect("upgrade");
    assert!(upgrading);
    assert_eq!(postings(&conn), fresh);
    conn.execute("DELETE FROM messages", []).expect("older build forgets mail");
    assert!(postings(&conn).is_empty());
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
    std::fs::write(&path, raw.replace("b@x", "other@x")).expect("different recipients");
    index_maildir(&mut conn, &config, |_, _| {}).expect("rescan");
    assert!(postings(&conn).is_empty());
    std::fs::write(&path, raw).expect("restored");
    let stats = index_maildir(&mut conn, &config, |_, _| {}).expect("retry");
    assert!(!stats.changed_threads.is_empty());
    assert_eq!(postings(&conn), fresh);
}
