//! Ranked, folded names and addresses for compose and field completion.
//! Only search offers people seen solely on incoming To or Cc lines.

use super::mailbox::FROM;
use crate::model::MailError;
use romacs_core::search_fold::fold;
use rusqlite::Connection;
use rustc_hash::FxHashSet;
use std::collections::BTreeMap;
use serde::Serialize;

/// A person: their address, the name it goes by most, and how many messages.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Address {
    /// Display name, or empty.
    pub name: String,
    /// The address.
    pub address: String,
    /// Messages from this person plus sent mail to them. For other
    /// recipients, messages on whose To or Cc line they appear.
    pub count: i64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Role {
    Sender,
    SentTo,
    Both,
    IncomingOnly,
}

#[derive(Debug)]
struct Person {
    entry: Address,
    role: Role,
    folded: String,
}

impl Person {
    fn new(entry: Address, role: Role) -> Self {
        let folded = fold(&format!("{}\n{}", entry.name, entry.address)).into_iter().collect();
        Self { entry, role, folded }
    }
}

/// Correspondents first, then other recipients, most used first in each group.
#[derive(Debug, Default)]
pub struct Book {
    people: Vec<Person>,
}

fn display_name(name: &str) -> &str {
    // A relay's "Ann via Bug reports" identifies the poster, not the list.
    if name.contains(" via") { "" } else { name.trim_matches('"') }
}

#[derive(Default)]
struct Contact {
    senders: BTreeMap<(String, String), i64>,
    sent: Option<Address>,
    received: Option<Address>,
}

impl Contact {
    fn recipient(&mut self, sent: bool, name: String, address: String) {
        let slot = if sent { &mut self.sent } else { &mut self.received };
        let Some(entry) = slot else {
            *slot = Some(Address { name, address, count: 1 });
            return;
        };
        entry.count += 1;
        if sent && display_name(&entry.name).is_empty() {
            entry.name = name;
        } else if !sent && display_name(&name) > display_name(&entry.name) {
            entry.address = address;
            entry.name = name;
        }
    }

    fn finish(self) -> Option<Person> {
        let Some(((_, address), _)) = self.senders.first_key_value() else {
            let role = if self.sent.is_some() { Role::SentTo } else { Role::IncomingOnly };
            let mut entry = self.sent.or(self.received)?;
            let name = display_name(&entry.name);
            if name.len() != entry.name.len() {
                let cleaned = name.to_owned();
                entry.name = cleaned;
            }
            return Some(Person::new(entry, role));
        };
        let mut entry = Address { name: String::new(), address: address.clone(), count: 0 };
        let mut best = 0;
        for ((name, _), count) in self.senders {
            entry.count += count;
            let name = display_name(&name);
            if count > best && !name.is_empty() {
                name.clone_into(&mut entry.name);
                best = count;
            }
        }
        let recipient = self.sent.is_some() || self.received.is_some();
        if let Some(sent) = self.sent {
            entry.count += sent.count;
            if entry.name.is_empty() {
                display_name(&sent.name).clone_into(&mut entry.name);
            }
        }
        Some(Person::new(entry, if recipient { Role::Both } else { Role::Sender }))
    }
}

impl Book {
    /// Read mailboxes in key order so only one person's aliases are held
    /// at a time. Names on incoming To or Cc lines cannot rename contacts.
    ///
    /// # Errors
    /// Returns `MailError::Db` on a failed read.
    pub fn load(conn: &Connection) -> Result<Self, MailError> {
        let sent: FxHashSet<i64> = conn.prepare("SELECT message_id FROM tags WHERE tag='sent'")?
            .query_map([], |row| row.get(0))?.collect::<Result<_, _>>()?;
        let mut stmt = conn.prepare(
            "SELECT address, role, message_id, name, original FROM mailboxes ORDER BY address, role, message_id",
        )?;
        let mut rows = stmt.query([])?;
        let mut last = String::new();
        let mut group = Contact::default();
        let mut people = Vec::new();
        while let Some(row) = rows.next()? {
            let key: String = row.get(0)?;
            if key != last {
                people.extend(std::mem::take(&mut group).finish());
                last = key;
            }
            if row.get::<_, i64>(1)? == FROM {
                *group.senders.entry((row.get(3)?, row.get(4)?)).or_default() += 1;
            } else {
                group.recipient(sent.contains(&row.get::<_, i64>(2)?), row.get(3)?, row.get(4)?);
            }
        }
        people.extend(group.finish());
        people.sort_unstable_by(|a, b| {
            (a.role == Role::IncomingOnly).cmp(&(b.role == Role::IncomingOnly))
                .then_with(|| b.entry.count.cmp(&a.entry.count))
                .then_with(|| a.entry.address.cmp(&b.entry.address))
        });
        Ok(Self { people })
    }

    /// The `limit` most used correspondents whose name or address holds `text`.
    #[must_use]
    pub fn lookup(&self, text: &str, limit: usize) -> Vec<Address> {
        self.lookup_field(None, text, limit)
    }

    pub(crate) fn lookup_field(&self, field: Option<&str>, text: &str, limit: usize) -> Vec<Address> {
        let needle: String = fold(text.trim()).into_iter().collect();
        self.people
            .iter()
            .filter(|person| match field {
                Some("from") => matches!(person.role, Role::Sender | Role::Both),
                Some("to") => person.role != Role::Sender,
                _ => person.role != Role::IncomingOnly,
            })
            .filter(|person| person.folded.contains(&needle))
            .take(limit)
            .map(|person| person.entry.clone())
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::mailbox::SCHEMA;

    #[test]
    fn lookup_matches_name_or_address_most_used_first() {
        let person = |name: &str, address: &str, count| {
            let a = Address { name: name.into(), address: address.into(), count };
            Person::new(a, Role::Sender)
        };
        let book = Book { people: vec![person("Kamen Ex", "kx@example.org", 9), person("José Kamens", "jk@example.org", 3), person("Ann", "ann@example.org", 1)] };
        let names: Vec<String> = book.lookup("kamen", 10).into_iter().map(|a| a.name).collect();
        assert_eq!(names, ["Kamen Ex", "José Kamens"]);
        assert_eq!(book.lookup("jose", 10)[0].address, "jk@example.org");
        assert_eq!(book.lookup("", 2).len(), 2);
    }

    #[test]
    fn lookup_finds_a_greek_name_without_accents_or_case() {
        let conn = Connection::open_in_memory().unwrap();
        conn.execute_batch(SCHEMA).unwrap();
        conn.execute_batch(
            "CREATE TABLE tags (message_id INTEGER, tag TEXT);
             INSERT INTO mailboxes VALUES ('a@example.org', 0, 1, 'Αντώνης Δοκιμή', 'a@example.org'),
             ('bugs@example.org', 0, 2, 'Ann via Bug reports', 'bugs@example.org'),
             ('list@example.org', 1, 1, 'Alice Doe', 'list@example.org'),
             ('list@example.org', 1, 2, 'Zoe via List', 'list@example.org');",
        )
        .unwrap();
        let book = Book::load(&conn).unwrap();
        assert_eq!(book.lookup("bugs", 1)[0].name, "");
        assert_eq!(book.lookup_field(Some("to"), "alice", 1)[0].address, "list@example.org");
        for typed in ["Αντωνης", "ΑΝΤΩΝΗΣ", "αντώνης δοκ", "Αντω\u{301}νης"] {
            assert_eq!(book.lookup(typed, 10).len(), 1, "{typed}");
        }
    }
}
