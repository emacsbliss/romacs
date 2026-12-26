//! An address occurs once per role and message, independent of how it is displayed.
//! A writer from before mailboxes leaves its new messages queued for the next upgrade.

use crate::db::files::{par_map, paths, read_headers};
use crate::db::index::{ParsedFile, parse_one_file, read_again};
use crate::db::name::name;
use crate::db::threads::{refresh_one_thread, regroup_threads};
use crate::mime::{Mailboxes, ParsedForIndex, headers_for_index};
use crate::model::MailError;
use rusqlite::{Connection, TransactionBehavior, params};
use rustc_hash::FxHashMap;
use std::path::Path;

pub(crate) const FROM: i64 = 0;
pub(crate) const TO: i64 = 1;

/// Pending states 0 and 1 need only headers. Losing a copy can also
/// change full text and thread links, so it requires the complete file.
const REREAD: i64 = 2;
/// A pre-mailbox writer can remove a copy without touching the message.
const REMOVED_COPY: i64 = 3;

pub(crate) const SCHEMA: &str = "
CREATE TABLE mailboxes (
    address    TEXT NOT NULL,
    role       INTEGER NOT NULL,
    message_id INTEGER NOT NULL,
    name       TEXT NOT NULL,
    original   TEXT NOT NULL,
    PRIMARY KEY (address, role, message_id)
) WITHOUT ROWID;
CREATE INDEX idx_mailboxes_message ON mailboxes (message_id);

CREATE TABLE removed_copies (message_id INTEGER PRIMARY KEY);
CREATE TABLE mailbox_pending (
    message_id INTEGER PRIMARY KEY,
    unreadable INTEGER NOT NULL DEFAULT 0
);
";

const TRACK: &str = "
CREATE TRIGGER queue_mailboxes AFTER INSERT ON messages BEGIN
    INSERT INTO mailbox_pending (message_id) VALUES (NEW.id);
END;
CREATE TRIGGER queue_removed_copy AFTER DELETE ON files
WHEN EXISTS (SELECT 1 FROM files WHERE message_id = OLD.message_id)
 AND OLD.size = (SELECT size FROM messages WHERE id = OLD.message_id)
BEGIN
    INSERT OR IGNORE INTO removed_copies (message_id) VALUES (OLD.message_id);
END;
CREATE TRIGGER forget_mailboxes AFTER DELETE ON messages BEGIN
    DELETE FROM mailboxes WHERE message_id = OLD.id;
    DELETE FROM mailbox_pending WHERE message_id = OLD.id;
    DELETE FROM removed_copies WHERE message_id = OLD.id;
END;
INSERT INTO mailbox_pending (message_id) SELECT id FROM messages;
";

/// This writer already checks the remaining copies in the removal transaction.
/// Only an earlier writer leaves the trigger's mark for the next open.
pub(super) fn remove_file(tx: &Connection, path: &str, id: Option<i64>) -> Result<(), MailError> {
    tx.prepare_cached("DELETE FROM files WHERE path = ?1")?.execute([path])?;
    tx.prepare_cached("DELETE FROM removed_copies WHERE message_id = ?1")?.execute([id])?;
    Ok(())
}

fn installed(conn: &Connection) -> Result<bool, MailError> {
    Ok(conn.prepare("SELECT 1 FROM sqlite_schema WHERE name = 'mailboxes'")?.exists([])?)
}

pub(super) fn install(conn: &mut Connection) -> Result<(), MailError> {
    if !installed(conn)? {
        let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if !installed(&tx)? {
            tx.execute_batch(SCHEMA)?;
            tx.execute_batch(TRACK)?;
        }
        tx.commit()?;
    }
    Ok(())
}

fn entries(boxes: &Mailboxes) -> impl Iterator<Item = (i64, &str, &str)> {
    [(FROM, &boxes.from), (TO, &boxes.to)].into_iter().flat_map(|(role, list)| {
        list.iter().filter_map(move |entry| {
            let original = entry.address()?.trim();
            original.contains('@').then(|| (role, original, entry.name().unwrap_or_default().trim()))
        })
    })
}

pub(super) fn store(conn: &Connection, id: i64, boxes: &Mailboxes) -> Result<(), MailError> {
    let mut insert = conn.prepare_cached(
        "INSERT INTO mailboxes (address, role, message_id, name, original) VALUES (?1, ?2, ?3, ?4, ?5)
         ON CONFLICT(address, role, message_id) DO UPDATE SET name = excluded.name WHERE mailboxes.name = ''",
    )?;
    for (role, original, name) in entries(boxes) {
        insert.execute(params![original.to_lowercase(), role, id, name, original])?;
    }
    conn.prepare_cached("DELETE FROM mailbox_pending WHERE message_id = ?1")?.execute([id])?;
    Ok(())
}

/// Only announce upgrades for new rows from an older writer. A retry of
/// previously missing files does not mean another upgrade.
pub(super) fn needs_upgrade(conn: &Connection) -> Result<bool, MailError> {
    Ok(!installed(conn)? || conn.prepare("SELECT 1 FROM mailbox_pending WHERE unreadable = 0")?.exists([])?)
}

struct Indexed {
    id: i64,
    thread: i64,
    name: String,
    from: String,
    to: String,
    cc: String,
    subject: String,
    size: i64,
    paths: Vec<String>,
    pending: Option<i64>,
}

const COLUMNS: &str = "m.id, m.thread_id, m.name, m.from_addr, m.to_addr, m.cc_addr, m.subject, m.size,
    (SELECT json_group_array(f.path) FROM files f WHERE f.message_id = m.id AND f.size = m.size), p.unreadable";

impl Indexed {
    fn row(r: &rusqlite::Row<'_>) -> rusqlite::Result<Self> {
        Ok(Self {
            id: r.get(0)?, thread: r.get(1)?, name: r.get(2)?, from: r.get(3)?,
            to: r.get(4)?, cc: r.get(5)?, subject: r.get(6)?, size: r.get(7)?, paths: paths(&r.get::<_, String>(8)?),
            pending: r.get(9)?,
        })
    }

    fn header(&self, path: &str) -> Option<(String, ParsedForIndex)> {
        if i64::try_from(std::fs::metadata(path).ok()?.len()).ok()? != self.size {
            return None;
        }
        let parsed = headers_for_index(&read_headers(path)?);
        if parsed.message_id.is_empty() {
            // A message without an ID is identified by its complete file.
            let file = parse_one_file("", Path::new(path))?;
            return Some((file.name, file.parsed));
        }
        Some((name(&parsed.message_id, &parsed.senders, parsed.date), parsed))
    }

    fn matches(&self, identity: &str, parsed: &ParsedForIndex) -> bool {
        identity == self.name && parsed.subject == self.subject && parsed.from_addr == self.from
            && parsed.to_addr == self.to && parsed.cc_addr == self.cc
    }

    /// The indexed size narrows down which copy made the row. Display text
    /// alone can hide a repeated header or a quoted name that looks like a
    /// mailbox. Where possible originals disagree, leave the row pending.
    fn read(&self) -> Option<Mailboxes> {
        if matches!(self.pending, Some(REREAD | REMOVED_COPY)) {
            return None;
        }
        let mut matched = None;
        for path in &self.paths {
            let (identity, parsed) = self.header(path)?;
            if !self.matches(&identity, &parsed) {
                continue;
            }
            if matched.as_ref().is_some_and(|boxes| boxes != &parsed.mailboxes) {
                return None;
            }
            matched = Some(parsed.mailboxes);
        }
        matched
    }

    /// Prefer the indexed envelope and mailboxes even if another copy
    /// sorts first. A matching copy can still have a different body.
    fn survivor(&self, conn: &Connection) -> Result<Option<(ParsedFile, bool)>, MailError> {
        let mut stmt = conn.prepare_cached("SELECT folder, path FROM files WHERE message_id = ?1 ORDER BY path")?;
        let mut files = stmt.query([self.id])?;
        let mut fallback = None;
        while let Some(row) = files.next()? {
            let folder: String = row.get(0)?;
            let path: String = row.get(1)?;
            let Some(file) = parse_one_file(&folder, Path::new(&path)) else { continue };
            if file.name != self.name {
                continue;
            }
            if file.size == self.size && self.matches(&file.name, &file.parsed)
                && (self.pending.is_some_and(|state| state != REMOVED_COPY) || same_mailboxes(conn, self.id, &file.parsed.mailboxes)?) {
                return Ok(Some((file, self.pending.is_some())));
            }
            fallback.get_or_insert((file, true));
        }
        Ok(fallback)
    }

    /// Keep the id and user tags when no copy can be read. Until one can,
    /// neither the old body nor the presence or absence of an address is known.
    fn replace(&self, tx: &Connection, regroup: &mut Vec<i64>) -> Result<bool, MailError> {
        if let Some((mut file, changed)) = self.survivor(tx)? {
            regroup.push(self.thread);
            regroup.extend(read_again(tx, self.id, &mut file)?);
            return Ok(changed);
        }
        if self.pending == Some(REREAD) {
            return Ok(false);
        }
        tx.prepare_cached("DELETE FROM fts WHERE rowid = ?1")?.execute([self.id])?;
        tx.prepare_cached("DELETE FROM mailboxes WHERE message_id = ?1")?.execute([self.id])?;
        tx.prepare_cached("INSERT OR REPLACE INTO mailbox_pending (message_id, unreadable) VALUES (?1, ?2)")?
            .execute([self.id, REREAD])?;
        Ok(true)
    }
}

/// Read the best remaining copy after all missing paths have been removed.
pub(super) fn replace_copy(tx: &Connection, id: i64, regroup: &mut Vec<i64>) -> Result<bool, MailError> {
    let mut stmt = tx.prepare_cached(&format!(
        "SELECT {COLUMNS} FROM messages m LEFT JOIN mailbox_pending p ON p.message_id = m.id WHERE m.id = ?1"
    ))?;
    stmt.query_row([id], Indexed::row)?.replace(tx, regroup)
}

/// Compare the first spelling and first nonempty name for each address,
/// including addresses hidden by the single displayed To or Cc field.
fn same_mailboxes(conn: &Connection, id: i64, boxes: &Mailboxes) -> Result<bool, MailError> {
    let mut expected = FxHashMap::default();
    for (role, original, name) in entries(boxes) {
        let slot = expected.entry((role, original.to_lowercase())).or_insert((original, name));
        if slot.1.is_empty() {
            slot.1 = name;
        }
    }
    let mut stmt = conn.prepare_cached("SELECT role, address, original, name FROM mailboxes WHERE message_id = ?1")?;
    let mut rows = stmt.query([id])?;
    while let Some(row) = rows.next()? {
        let key: (i64, String) = (row.get(0)?, row.get(1)?);
        let original: String = row.get(2)?;
        let name: String = row.get(3)?;
        if expected.remove(&key) != Some((original.as_str(), name.as_str())) {
            return Ok(false);
        }
    }
    Ok(expected.is_empty())
}

/// A bounded set of messages and paths. Never hold the entire Maildir in memory.
fn batch(conn: &Connection, after: i64) -> Result<Vec<Indexed>, MailError> {
    let mut stmt = conn.prepare_cached(&format!(
        "SELECT {COLUMNS} FROM mailbox_pending p JOIN messages m ON m.id = p.message_id
         WHERE p.message_id > ?1 ORDER BY p.message_id LIMIT 4096"
    ))?;
    Ok(stmt.query_map([after], Indexed::row)?.collect::<Result<_, _>>()?)
}

/// Retry on writer open even without a configured root. Only a running
/// client's explicit scan needs the threads that became searchable.
pub(super) fn backfill(conn: &mut Connection, report_threads: bool) -> Result<Vec<i64>, MailError> {
    if !conn.prepare("SELECT 1 FROM mailbox_pending UNION ALL SELECT 1 FROM removed_copies")?.exists([])? {
        return Ok(Vec::new());
    }
    let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
    // Only a legacy removal survives its transaction. A full reread
    // supersedes any queued header repair, even on mail the old writer added.
    tx.execute("INSERT OR REPLACE INTO mailbox_pending (message_id, unreadable)
                SELECT message_id, ?1 FROM removed_copies", [REMOVED_COPY])?;
    tx.execute("DELETE FROM removed_copies", [])?;
    let mut changed = Vec::new();
    let mut after = 0;
    loop {
        let rows = batch(&tx, after)?;
        let Some(last) = rows.last() else { break };
        after = last.id;
        let mut regroup = Vec::new();
        for (row, boxes) in rows.iter().zip(par_map(&rows, Indexed::read)) {
            if matches!(row.pending, Some(REREAD | REMOVED_COPY)) {
                row.replace(&tx, &mut regroup)?;
            } else if let Some(boxes) = boxes {
                store(&tx, row.id, &boxes)?;
                if report_threads {
                    changed.push(row.thread);
                }
            }
        }
        for thread in regroup_threads(&tx, regroup)? {
            refresh_one_thread(&tx, thread)?;
            if report_threads {
                changed.push(thread);
            }
        }
    }
    tx.execute("UPDATE mailbox_pending SET unreadable = 1 WHERE unreadable = 0", [])?;
    tx.commit()?;
    Ok(changed)
}
