//! An index pass that was cut short, or could not read a file, leaves
//! nothing missing for good.

use romacs_mail::db::index::index_maildir;
use romacs_mail::db::schema::open_writer;
use romacs_mail::db::threads::rebuild_thread_rollups;
use romacs_mail::model::MailConfig;
use rusqlite::Connection;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// Messages 0..COUNT in `Inbox/cur`, each odd one a reply to the one before.
fn write_mail(root: &Path, count: usize) -> MailConfig {
    let cur = root.join("Inbox/cur");
    std::fs::create_dir_all(&cur).expect("mkdir");
    for n in 0..count {
        let reply = if n % 2 == 1 { format!("In-Reply-To: <m{}@example.org>\n", n - 1) } else { String::new() };
        let text = format!("Message-ID: <m{n}@example.org>\nFrom: a@example.org\nSubject: s{n}\n{reply}\nbody\n");
        std::fs::write(cur.join(format!("{n}:2,")), text).expect("write");
    }
    MailConfig { root: root.to_string_lossy().into_owned(), ..MailConfig::default() }
}

fn index(dir: &Path, name: &str) -> Connection {
    open_writer(&dir.join(name)).expect("open")
}

/// Each message with its thread's first message and rollup, by name: what a
/// search that joins `threads` can show.
fn threaded(conn: &Connection) -> Vec<(String, String, i64, i64, String)> {
    let mut stmt = conn
        .prepare(
            "SELECT m.message_id, (SELECT MIN(x.message_id) FROM messages x WHERE x.thread_id = m.thread_id),
                    t.total, t.unread, t.tags
             FROM messages m JOIN threads t ON t.id = m.thread_id ORDER BY m.message_id",
        )
        .expect("sql");
    let rows = stmt.query_map([], |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?, r.get(3)?, r.get(4)?)));
    rows.expect("rows").collect::<Result<_, _>>().expect("row")
}

/// Index COUNT messages, cut short where TRIGGER raises, then again.
fn recovers(count: usize, trigger: &str, committed: i64) {
    let tmp = TempDir::new().expect("tempdir");
    let config = write_mail(&tmp.path().join("Mail"), count);
    let mut whole = index(tmp.path(), "whole.sqlite");
    index_maildir(&mut whole, &config, |_, _| {}).expect("whole");
    assert_eq!(threaded(&whole).len(), count);

    let mut cut = index(tmp.path(), "cut.sqlite");
    cut.execute_batch(&format!("CREATE TRIGGER cut BEFORE INSERT ON {trigger} BEGIN SELECT RAISE(ABORT, 'cut'); END;"))
        .expect("trigger");
    index_maildir(&mut cut, &config, |_, _| {}).expect_err("cut short");
    let kept: i64 = cut.query_row("SELECT COUNT(*) FROM messages", [], |r| r.get(0)).expect("count");
    assert_eq!(kept, committed);
    cut.execute_batch("DROP TRIGGER cut; INSERT INTO tags (message_id, tag) VALUES (1, 'mine');").expect("drop");
    drop(cut);

    let mut cut = index(tmp.path(), "cut.sqlite");
    assert!(index_maildir(&mut cut, &config, |_, _| {}).expect("again").rebuilt);
    // The same tag on the same message of the whole index: only that one's
    // rollups are made here.
    let mine: String = cut
        .query_row("SELECT m.message_id FROM messages m JOIN tags t ON t.message_id = m.id WHERE t.tag = 'mine'", [], |r| r.get(0))
        .expect("a tag given in between stays");
    whole
        .execute("INSERT INTO tags (message_id, tag) SELECT id, 'mine' FROM messages WHERE message_id = ?1", [mine])
        .expect("tag");
    rebuild_thread_rollups(&mut whole).expect("rollups");
    assert!(threaded(&cut) == threaded(&whole), "the recovered index differs from the whole one");
    assert!(!index_maildir(&mut cut, &config, |_, _| {}).expect("third").rebuilt);
}

#[test]
fn a_first_pass_cut_after_a_batch_is_finished() {
    recovers(4099, "messages WHEN NEW.id > 4096", 4096);
}

#[test]
fn a_first_pass_cut_before_its_threads_is_finished() {
    recovers(3, "threads", 3);
}

#[test]
fn a_file_the_first_pass_could_not_read_is_found_later() {
    let tmp = TempDir::new().expect("tempdir");
    let root = tmp.path().join("Mail");
    let config = write_mail(&root, 3);
    let locked: PathBuf = root.join("Inbox/cur/2:2,");
    let mode = |bits| std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(bits)).expect("chmod");
    let mut conn = index(tmp.path(), "index.sqlite");
    mode(0o000);
    index_maildir(&mut conn, &config, |_, _| {}).expect("first");
    assert_eq!(threaded(&conn).len(), 2);
    // Its directory's time stays as it was.
    mode(0o644);
    index_maildir(&mut conn, &config, |_, _| {}).expect("second");
    assert_eq!(threaded(&conn).len(), 3);
}

#[test]
fn failed_notmuch_dump_leaves_the_index_intact() {
    let tmp = TempDir::new().expect("tempdir");
    let config = write_mail(&tmp.path().join("Mail"), 1);
    let mut conn = index(tmp.path(), "index.sqlite");
    index_maildir(&mut conn, &config, |_, _| {}).expect("index");
    let before = threaded(&conn);
    let dump = tmp.path().join("notmuch");
    std::fs::write(&dump, "#!/bin/sh\necho '+partial -- id:m0@example.org'\nexit 17\n").expect("dump");
    std::fs::set_permissions(&dump, std::fs::Permissions::from_mode(0o700)).expect("chmod");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_romacs-mail"))
        .env("HOME", tmp.path()).env("PATH", tmp.path())
        .args(["import-notmuch", "--index"]).arg(tmp.path().join("index.sqlite"))
        .output().expect("import");
    assert!(String::from_utf8_lossy(&output.stderr).contains("17"), "{output:?}");
    assert_eq!(threaded(&conn), before);
    let partial: i64 = conn.query_row("SELECT COUNT(*) FROM tags WHERE tag='partial'", [], |r| r.get(0)).expect("tags");
    assert_eq!(partial, 0);
}

#[test]
fn a_move_then_a_flag_change_during_rescan_preserves_tags() {
    let tmp = TempDir::new().expect("tempdir");
    let root = tmp.path().join("Mail");
    let config = write_mail(&root, 1);
    let mut conn = index(tmp.path(), "index.sqlite");
    index_maildir(&mut conn, &config, |_, _| {}).expect("index");
    conn.execute("INSERT INTO tags SELECT id, 'mine' FROM messages", []).expect("tag");
    let cur = root.join("Archive/cur");
    std::fs::create_dir_all(&cur).expect("mkdir");
    let moved = cur.join("0:2,S");
    std::fs::rename(root.join("Inbox/cur/0:2,"), &moved).expect("move");
    conn.execute("UPDATE dirs SET mtime_sec = 0", []).expect("rescan");
    let flagged = cur.join("0:2,FS");
    index_maildir(&mut conn, &config, |done, total| {
        if done == 0 && total > 0 {
            std::fs::rename(&moved, &flagged).expect("flag");
        }
    }).expect("rescan");
    index_maildir(&mut conn, &config, |_, _| {}).expect("retry");
    let path: String = conn.query_row("SELECT path FROM files JOIN tags USING(message_id) WHERE tag = 'mine'", [], |r| r.get(0))
        .expect("moved message kept its tag");
    assert_eq!(Path::new(&path), flagged);
}

#[test]
fn same_tick_delivery_cannot_hide_a_move_from_new_to_cur() {
    let tmp = TempDir::new().expect("tempdir");
    let root = tmp.path().join("Mail");
    let config = write_mail(&root, 1);
    let mut conn = index(tmp.path(), "index.sqlite");
    let cur = root.join("Inbox/cur");
    let new = root.join("Inbox/new");
    std::fs::create_dir(&new).expect("mkdir");
    std::fs::rename(cur.join("0:2,"), new.join("0")).expect("new");
    // A tick no wall-clock boundary in this test can end.
    let tick = std::time::SystemTime::now() + std::time::Duration::from_mins(1);
    let stamp = |dir: &Path| std::fs::File::open(dir).expect("directory").set_modified(tick).expect("stamp");
    stamp(&cur);
    index_maildir(&mut conn, &config, |_, _| {}).expect("index");
    conn.execute("INSERT INTO tags SELECT id, 'mine' FROM messages", []).expect("tag");
    let read = cur.join("0:2,S");
    // The scan observed the source after removal and the destination before delivery.
    let moving = tmp.path().join("moving");
    std::fs::rename(new.join("0"), &moving).expect("move");
    stamp(&new);
    let deliver = std::sync::Once::new();
    index_maildir(&mut conn, &config, |_, _| deliver.call_once(|| {
        std::fs::rename(&moving, &read).expect("deliver");
        stamp(&cur);
    })).expect("rescan");
    assert!(read.exists());
    index_maildir(&mut conn, &config, |_, _| {}).expect("retry");
    let path: String = conn.query_row("SELECT path FROM files JOIN tags USING(message_id) WHERE tag = 'mine'", [], |r| r.get(0))
        .expect("same tick move kept its tag");
    assert_eq!(Path::new(&path), read);

    std::fs::remove_file(read).expect("delete");
    stamp(&cur);
    let pass = index_maildir(&mut conn, &config, |_, _| {}).expect("deletion");
    assert_eq!(pass.files_removed, 1);
    assert!(threaded(&conn).is_empty());
}

#[test]
fn an_old_unreadable_directory_does_not_hold_up_a_later_deletion() {
    let tmp = TempDir::new().expect("tempdir");
    let root = tmp.path().join("Mail");
    let config = write_mail(&root, 1);
    let mut conn = index(tmp.path(), "index.sqlite");
    let blocked = root.join("Blocked/cur");
    std::fs::create_dir_all(&blocked).expect("mkdir");
    let stamp = |path: &Path, secs| {
        std::fs::File::open(path).unwrap()
            .set_modified(std::time::UNIX_EPOCH + std::time::Duration::from_secs(secs)).unwrap();
    };
    stamp(&blocked, 10);
    let cur = root.join("Inbox/cur");
    stamp(&cur, 20);
    std::fs::set_permissions(&blocked, std::fs::Permissions::from_mode(0o111)).unwrap();
    assert!(std::fs::read_dir(&blocked).is_err());
    index_maildir(&mut conn, &config, |_, _| {}).expect("index");
    std::fs::remove_file(cur.join("0:2,")).unwrap();
    let pass = index_maildir(&mut conn, &config, |_, _| {}).expect("rescan");
    std::fs::set_permissions(&blocked, std::fs::Permissions::from_mode(0o755)).unwrap();
    assert_eq!(pass.files_removed, 1);
    assert!(threaded(&conn).is_empty());
}

#[test]
fn an_extra_copy_keeps_the_read_mark_but_a_flag_rename_changes_it() {
    let tmp = TempDir::new().expect("tempdir");
    let root = tmp.path().join("Mail");
    let config = write_mail(&root, 1);
    let mut conn = index(tmp.path(), "index.sqlite");
    let unread = root.join("Inbox/cur/0:2,");
    let read = root.join("Inbox/cur/0:2,S");
    std::fs::rename(&unread, &read).expect("read");
    index_maildir(&mut conn, &config, |_, _| {}).expect("index");
    let copy = root.join("All/new/1:2,");
    std::fs::create_dir_all(root.join("All/new")).expect("mkdir");
    std::fs::copy(&read, &copy).expect("deliver another copy");
    index_maildir(&mut conn, &config, |_, _| {}).expect("rescan");
    assert_eq!(conn.query_row("SELECT COUNT(*) FROM files", [], |row| row.get::<_, i64>(0)).expect("files"), 2);
    assert_eq!(threaded(&conn)[0].3, 0, "another delivery marked the mail unread");
    assert!(read.exists() && copy.exists());
    std::fs::rename(&read, &unread).expect("mark unread elsewhere");
    index_maildir(&mut conn, &config, |_, _| {}).expect("flag change");
    assert_eq!(threaded(&conn)[0].3, 1);
}

#[test]
fn a_flag_rename_across_two_scans_still_marks_the_message_read() {
    let tmp = TempDir::new().expect("tempdir");
    let root = tmp.path().join("Mail");
    let config = write_mail(&root, 1);
    let mut conn = index(tmp.path(), "index.sqlite");
    let new = root.join("Inbox/new/0");
    let read = root.join("Inbox/cur/0:2,S");
    std::fs::create_dir_all(root.join("Inbox/new")).expect("mkdir");
    std::fs::rename(root.join("Inbox/cur/0:2,"), &new).expect("delivery");
    index_maildir(&mut conn, &config, |_, _| {}).expect("index");
    assert_eq!(threaded(&conn)[0].3, 1);
    std::fs::hard_link(&new, &read).expect("link");
    index_maildir(&mut conn, &config, |_, _| {}).expect("during rename");
    std::fs::remove_file(new).expect("unlink");
    let pass = index_maildir(&mut conn, &config, |_, _| {}).expect("after rename");
    assert_eq!(pass.files_removed, 1);
    assert_eq!(threaded(&conn)[0].3, 0, "the flag rename was mistaken for a second delivery");
}
