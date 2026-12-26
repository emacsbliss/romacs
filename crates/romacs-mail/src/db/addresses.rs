//! Ranked, folded names and addresses for compose and field completion.
//! Only search offers people seen solely on incoming To or Cc lines.

use super::mailbox::{FROM, TO};
use crate::model::MailError;
use romacs_core::search_fold::fold;
use rusqlite::Connection;
use rustc_hash::FxHashMap;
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

struct Contact {
    entry: Address,
    best: i64,
    sender: bool,
}

/// Preserve compose ranking. Count grouped senders first, then each
/// recipient of sent mail. A received Cc must never rename a contact.
fn contacts(conn: &Connection) -> Result<FxHashMap<String, Contact>, MailError> {
    let mut contacts = FxHashMap::default();
    let mut query = conn.prepare(
        "SELECT address, original, name, COUNT(*), role FROM mailboxes
         WHERE role = ?1 GROUP BY name, original
         UNION ALL
         SELECT address, original, name, 1, role FROM mailboxes
         JOIN tags USING (message_id) WHERE role = ?2 AND tag = 'sent'",
    )?;
    let mut rows = query.query([FROM, TO])?;
    while let Some(row) = rows.next()? {
        let address: String = row.get(1)?;
        let name: String = row.get(2)?;
        let count = row.get::<_, i64>(3)?;
        let sender = row.get::<_, i64>(4)? == FROM;
        let contact = contacts.entry(row.get(0)?).or_insert_with(|| Contact {
            entry: Address { name: String::new(), address, count: 0 },
            best: 0,
            sender,
        });
        contact.entry.count += count;
        let name = display_name(&name);
        if !name.is_empty() && count > contact.best {
            name.clone_into(&mut contact.entry.name);
            contact.best = count;
        }
    }
    Ok(contacts)
}

impl Book {
    /// Read every sender and recipient, folding each mailbox once.
    ///
    /// # Errors
    /// Returns `MailError::Db`.
    pub fn load(conn: &Connection) -> Result<Self, MailError> {
        let mut known = contacts(conn)?;
        let mut people = Vec::with_capacity(known.len());
        let mut recipients = conn.prepare(
            "SELECT address, original, MAX(name), COUNT(*) FROM mailboxes
             WHERE role = ?1 GROUP BY address",
        )?;
        let mut rows = recipients.query([TO])?;
        while let Some(row) = rows.next()? {
            let person = if let Some(contact) = known.remove(&row.get::<_, String>(0)?) {
                Person::new(contact.entry, if contact.sender { Role::Both } else { Role::SentTo })
            } else {
                let name: String = row.get(2)?;
                let entry = Address {
                    name: display_name(&name).to_owned(),
                    address: row.get(1)?,
                    count: row.get(3)?,
                };
                Person::new(entry, Role::IncomingOnly)
            };
            people.push(person);
        }
        people.extend(known.into_values().map(|contact| Person::new(contact.entry, Role::Sender)));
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
             ('bugs@example.org', 0, 2, 'Ann via Bug reports', 'bugs@example.org');",
        )
        .unwrap();
        let book = Book::load(&conn).unwrap();
        assert_eq!(book.lookup("bugs", 1)[0].name, "");
        for typed in ["Αντωνης", "ΑΝΤΩΝΗΣ", "αντώνης δοκ", "Αντω\u{301}νης"] {
            assert_eq!(book.lookup(typed, 10).len(), 1, "{typed}");
        }
    }
}
