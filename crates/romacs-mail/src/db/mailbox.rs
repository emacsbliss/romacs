//! An address occurs once per role and message, independent of how it is displayed.
//! A writer from before mailboxes leaves its new messages queued for the next upgrade.

use crate::mime::Mailboxes;
use crate::model::MailError;
use rusqlite::{Connection, TransactionBehavior, params};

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

pub(super) fn installed(conn: &Connection) -> Result<bool, MailError> {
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
