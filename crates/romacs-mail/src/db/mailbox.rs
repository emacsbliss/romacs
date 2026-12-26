//! An address occurs once per role and message, independent of how it is displayed.
//! A writer from before mailboxes leaves its new messages queued for the next upgrade.

use crate::db::files::{par_map, paths, read_headers};
use crate::db::index::parse_one_file;
use crate::db::name::name;
use crate::mime::{Mailboxes, headers_for_index};
use crate::model::MailError;
use rusqlite::{Connection, TransactionBehavior, params};
use std::path::Path;

pub(crate) const FROM: i64 = 0;
pub(crate) const TO: i64 = 1;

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

CREATE TABLE mailbox_pending (
    message_id INTEGER PRIMARY KEY,
    unreadable INTEGER NOT NULL DEFAULT 0
);
";

const TRACK: &str = "
CREATE TRIGGER queue_mailboxes AFTER INSERT ON messages BEGIN
    INSERT INTO mailbox_pending (message_id) VALUES (NEW.id);
END;
CREATE TRIGGER forget_mailboxes AFTER DELETE ON messages BEGIN
    DELETE FROM mailboxes WHERE message_id = OLD.id;
    DELETE FROM mailbox_pending WHERE message_id = OLD.id;
END;
INSERT INTO mailbox_pending (message_id) SELECT id FROM messages;
";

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

pub(super) fn store(conn: &Connection, id: i64, boxes: &Mailboxes) -> Result<(), MailError> {
    let mut insert = conn.prepare_cached(
        "INSERT INTO mailboxes (address, role, message_id, name, original) VALUES (?1, ?2, ?3, ?4, ?5)
         ON CONFLICT(address, role, message_id) DO UPDATE SET name = excluded.name WHERE mailboxes.name = ''",
    )?;
    for (role, entries) in [(FROM, &boxes.from), (TO, &boxes.to)] {
        for entry in entries {
            let Some(original) = entry.address().map(str::trim).filter(|a| a.contains('@')) else { continue };
            insert.execute(params![original.to_lowercase(), role, id, entry.name().unwrap_or_default().trim(), original])?;
        }
    }
    conn.prepare_cached("DELETE FROM mailbox_pending WHERE message_id = ?1")?.execute([id])?;
    Ok(())
}

/// Only rows left by an older writer need upgrading. Missing files get another
/// chance at a rescan, without announcing an upgrade on every start.
pub(super) fn needs_upgrade(conn: &Connection) -> Result<bool, MailError> {
    Ok(!installed(conn)? || conn.prepare("SELECT 1 FROM mailbox_pending WHERE unreadable = 0")?.exists([])?)
}

struct Pending {
    id: i64,
    thread: i64,
    name: String,
    from: String,
    to: String,
    cc: String,
    size: u64,
    paths: Vec<String>,
}

impl Pending {
    /// The indexed size narrows down which copy made the row. Display text
    /// alone can hide a repeated header or a quoted name that looks like a
    /// mailbox. Where possible originals disagree, leave the row pending.
    fn read(&self) -> Option<Mailboxes> {
        let mut matched = None;
        for path in &self.paths {
            if std::fs::metadata(path).ok()?.len() != self.size {
                return None;
            }
            let mut parsed = headers_for_index(&read_headers(path)?);
            let identity = if parsed.message_id.is_empty() {
                // A message without an ID is identified by its complete file.
                let file = parse_one_file("", Path::new(path))?;
                parsed = file.parsed;
                file.name
            } else {
                name(&parsed.message_id, &parsed.senders, parsed.date)
            };
            if identity != self.name || parsed.from_addr != self.from || parsed.to_addr != self.to || parsed.cc_addr != self.cc {
                continue;
            }
            if matched.as_ref().is_some_and(|boxes| boxes != &parsed.mailboxes) {
                return None;
            }
            matched = Some(parsed.mailboxes);
        }
        matched
    }
}

/// A bounded set of messages and paths. Never hold the entire Maildir in memory.
fn batch(conn: &Connection, after: i64, retry: bool) -> Result<Vec<Pending>, MailError> {
    let mut stmt = conn.prepare_cached(
        "SELECT m.id, m.thread_id, m.name, m.from_addr, m.to_addr, m.cc_addr, m.size,
                (SELECT json_group_array(f.path) FROM files f WHERE f.message_id = m.id AND f.size = m.size)
         FROM mailbox_pending p JOIN messages m ON m.id = p.message_id
         WHERE p.message_id > ?1 AND (p.unreadable = 0 OR ?2)
         ORDER BY p.message_id LIMIT 4096",
    )?;
    let rows = stmt.query_map(params![after, retry], |r| {
        Ok(Pending {
            id: r.get(0)?, thread: r.get(1)?, name: r.get(2)?, from: r.get(3)?,
            to: r.get(4)?, cc: r.get(5)?, size: r.get(6)?, paths: paths(&r.get::<_, String>(7)?),
        })
    })?;
    Ok(rows.collect::<Result<_, _>>()?)
}

/// At startup, index what older builds wrote. A rescan also retries unreadable
/// files and reports the threads whose mailboxes have become searchable.
pub(super) fn backfill(conn: &mut Connection, retry: bool) -> Result<Vec<i64>, MailError> {
    if !conn.prepare("SELECT 1 FROM mailbox_pending WHERE unreadable = 0 OR ?1")?.exists([retry])? {
        return Ok(Vec::new());
    }
    let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let mut changed = Vec::new();
    let mut after = 0;
    loop {
        let rows = batch(&tx, after, retry)?;
        let Some(last) = rows.last() else { break };
        after = last.id;
        for (row, boxes) in rows.iter().zip(par_map(&rows, Pending::read)) {
            if let Some(boxes) = boxes {
                store(&tx, row.id, &boxes)?;
                if retry {
                    changed.push(row.thread);
                }
            } else if !retry {
                tx.prepare_cached("UPDATE mailbox_pending SET unreadable = 1 WHERE message_id = ?1")?.execute([row.id])?;
            }
        }
    }
    tx.commit()?;
    Ok(changed)
}
