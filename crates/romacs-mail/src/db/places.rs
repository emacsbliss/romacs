//! The mails that have words in a row, each in one of many spellings, by where
//! every word stands. That costs what reading the words' places does, however
//! many spellings each has, and is stopped as any reading is.

use crate::db::bitset::Bitset;
use crate::model::MailError;
use rusqlite::Connection;
use std::ops::Range;

/// This many places are held at once, in 36 MB. Where the first word stands at
/// more, the mails are gone through in parts, and each reads all again.
pub(super) const HELD: usize = 1 << 22;

/// A word as the index has it.
pub(super) struct Word {
    pub(super) spellings: Vec<String>,
    /// Whether the words that begin with those count.
    pub(super) prefix: bool,
}

/// Where a word stands: the mail, 2 bits for the column, 30 for the words
/// before it there. So places are in the order of the mails.
type Place = u64;

const COLUMN: u32 = 30;
const MAIL: u32 = 32;
const OFFSET: Place = (1 << COLUMN) - 1;

/// The mails with `words` in a row in `column`, or in any one. `held` is
/// `HELD`, no less than a mail has words.
pub(super) fn mails(conn: &Connection, column: Option<&str>, words: &[Word], held: usize) -> Result<Bitset, MailError> {
    let mut mails = Bitset::default();
    let Some((first, rest)) = words.split_first() else { return Ok(mails) };
    let (mut from, mut all) = (0, false);
    while !all {
        let mut part = Part { places: Vec::new(), end: Place::MAX, held };
        read(conn, column, first, from..Place::MAX, |place| part.add(place))?;
        part.places.sort_unstable();
        for (word, before) in rest.iter().zip(1..) {
            if part.places.is_empty() {
                break;
            }
            let mut followed = vec![false; part.places.len()];
            read(conn, column, word, from..part.end, |place| {
                if place & OFFSET >= before && let Ok(at) = part.places.binary_search(&(place - before)) {
                    followed[at] = true;
                }
            })?;
            let mut followed = followed.iter();
            part.places.retain(|_| followed.next() == Some(&true));
        }
        for place in &part.places {
            mails.insert(usize::try_from(place >> MAIL).unwrap_or(0));
        }
        (from, all) = (part.end, part.end == Place::MAX);
    }
    Ok(mails)
}

/// The first word's places in the mails until `end`.
struct Part {
    places: Vec<Place>,
    end: Place,
    held: usize,
}

impl Part {
    /// Add `place` if it is of these mails, which are fewer once it is full.
    fn add(&mut self, place: Place) {
        if place >= self.end {
            return;
        }
        if self.places.len() == self.held {
            let (_, &mut middle, _) = self.places.select_nth_unstable(self.held / 2);
            let mail = (middle >> MAIL) << MAIL;
            // A mail that fills half of it is still a part.
            let end = if self.places.iter().any(|&place| place < mail) { mail } else { mail + (1 << MAIL) };
            self.end = end;
            self.places.retain(|&place| place < end);
            if place >= end {
                return;
            }
        }
        self.places.push(place);
    }
}

/// Every place of `word` in `column`, or in any, in the mails of `part`.
fn read(conn: &Connection, column: Option<&str>, word: &Word, part: Range<Place>, mut each: impl FnMut(Place)) -> Result<(), MailError> {
    let mut stmt = conn.prepare_cached(if word.prefix {
        "SELECT doc, col, offset FROM temp.words WHERE term >= ?1 AND term < ?1 || char(0x10ffff)"
    } else {
        "SELECT doc, col, offset FROM temp.words WHERE term = ?1"
    })?;
    for spelling in &word.spellings {
        let mut rows = stmt.query([spelling])?;
        while let Some(row) = rows.next()? {
            let mail = Place::from(row.get::<_, u32>(0)?) << MAIL;
            if !part.contains(&mail) {
                continue;
            }
            let name = row.get_ref(1)?.as_str().map_err(rusqlite::Error::from)?;
            if column.is_none_or(|column| column == name) {
                each(mail | number(name) << COLUMN | Place::from(row.get::<_, u32>(2)?));
            }
        }
    }
    Ok(())
}

fn number(column: &str) -> Place {
    match column {
        "subject" => 0,
        "from_addr" => 1,
        "to_addr" => 2,
        _ => 3,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::schema::open_writer;

    /// Mails gone through in parts are the same, none that is gone from the
    /// index among them, and reading can be stopped.
    #[test]
    fn a_common_word_is_read_in_parts() {
        let dir = tempfile::tempdir().unwrap();
        let conn = open_writer(&dir.path().join("index.sqlite")).unwrap();
        let mut put = conn.prepare("INSERT INTO fts (rowid, subject, from_addr, to_addr, body) VALUES (?1, ?2, '', '', ?3)").unwrap();
        for id in 1..=50_u32 {
            let last = if id % 7 == 0 { "ένα δυο" } else { "ενα" };
            put.execute((id, if id == 20 { "και δύο" } else { "" }, format!("{}{last}", if id % 5 > 1 { "δύο ένα δύο ένα " } else { "ένα " }))).unwrap();
        }
        conn.execute("DELETE FROM fts WHERE rowid = 14", []).unwrap();
        let words = [["ένα", "ενα"], ["δύο", "δυο"]].map(|word| Word { spellings: word.map(String::from).to_vec(), prefix: false });
        let wanted: Bitset = (1..=50).filter(|id| *id != 14 && (id % 7 == 0 || id % 5 > 1)).collect();
        for held in [6, 9, HELD] {
            assert_eq!(mails(&conn, None, &words, held).unwrap(), wanted, "{held} held");
        }
        conn.progress_handler(1, Some(|| true)).unwrap();
        assert!(mails(&conn, None, &words, HELD).is_err());
    }
}
