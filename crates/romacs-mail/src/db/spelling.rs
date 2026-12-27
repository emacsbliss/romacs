//! Full text as the index spells it. The index keeps a word as its mails
//! have it, less only Latin accents, so a word typed without them asks for
//! every spelling there that folds to the same letters
//! (`romacs_core::search_fold`). Which there are is read from the index's own
//! list of words: nothing is stored for it, and what is found as typed stays
//! found.

use crate::db::bitset::Bitset;
use crate::db::places::{self, Word};
use crate::model::MailError;
use crate::query::compiler::{FullText, full_text};
use crate::query::parser::{Expr, Term, is_searchable};
use romacs_core::search_fold::fold_char;
use rusqlite::{Connection, OptionalExtension};
use rustc_hash::FxHashMap;
use std::sync::LazyLock;

/// The index's words, in order, for one connection: a view of `fts`.
pub(crate) const WORDS: &str = "CREATE VIRTUAL TABLE IF NOT EXISTS temp.words USING fts5vocab(main, 'fts', 'instance')";

/// Up to this many spellings of one word are asked for in one `MATCH`, whose
/// every step looks at each.
const FEW: usize = 16;

/// `expr` with each full-text term in all its spellings, as a `MATCH` or as
/// the mails found, so that evaluation, which may ask per message, looks none
/// up again.
pub(crate) fn spelled(conn: &Connection, expr: &Expr) -> Result<Expr, MailError> {
    Ok(match expr {
        Expr::Term(term) => Expr::Term(match full_text(term) {
            Some(text) => found(conn, &text)?,
            None => term.clone(),
        }),
        Expr::And(items) => together(conn, items, true)?,
        Expr::Or(items) => together(conn, items, false)?,
        Expr::Not(item) => Expr::Not(Box::new(spelled(conn, item)?)),
        Expr::All => Expr::All,
    })
}

/// The `and` of `items`, or else their `or`. What they found becomes one set
/// as it is found: many terms hold no more than one does.
fn together(conn: &Connection, items: &[Expr], and: bool) -> Result<Expr, MailError> {
    let mut all: Vec<Expr> = Vec::new();
    for item in items {
        let mut item = spelled(conn, item)?;
        if let Some((not, more)) = mails_of(&mut item)
            && let Some((_, mails)) = all.iter_mut().filter_map(mails_of).find(|(other, _)| *other == not)
        {
            if and == not { mails.or(more) } else { mails.and(more) }
        } else {
            all.push(item);
        }
    }
    Ok(match all.len() {
        1 => all.remove(0),
        _ if and => Expr::And(all),
        _ => Expr::Or(all),
    })
}

/// The mails `expr` is, and whether it is all but them, if they were found.
fn mails_of(expr: &mut Expr) -> Option<(bool, &mut Bitset)> {
    match expr {
        Expr::Term(Term::Found(mails)) => Some((false, mails)),
        Expr::Not(expr) => mails_of(expr).map(|(not, mails)| (!not, mails)),
        _ => None,
    }
}

/// What finds `text` as typed or in any spelling the index has. Of a phrase
/// no spellings are put together: `places` has where each word's stand.
fn found(conn: &Connection, text: &FullText) -> Result<Term, MailError> {
    let typed = words(conn, text.text)?;
    let mut words = Vec::with_capacity(typed.len());
    for (at, word) in typed.iter().enumerate() {
        let prefix = text.prefix && at + 1 == typed.len();
        let spellings = spellings(conn, word, prefix)?;
        if spellings.is_empty() {
            return Ok(Term::Match(matching(text, &[])));
        }
        words.push(Word { spellings, prefix });
    }
    Ok(match &words[..] {
        [word] if word.spellings.len() <= FEW => Term::Match(matching(text, &word.spellings)),
        words if words.iter().all(|word| word.spellings.len() == 1) => {
            let phrase: Vec<&str> = words.iter().map(|word| word.spellings[0].as_str()).collect();
            Term::Match(matching(text, &[phrase.join(" ")]))
        }
        words => Term::Found(places::mails(conn, text.column, words, places::HELD)?),
    })
}

/// The `MATCH` for `text` as typed or for one of `phrases`.
fn matching(text: &FullText, phrases: &[String]) -> String {
    let typed = text.text.to_lowercase();
    let mut any = quoted(text.text, text.prefix);
    for phrase in phrases.iter().filter(|&phrase| !phrase.is_empty() && *phrase != typed) {
        any.push_str(" OR ");
        any.push_str(&quoted(phrase, text.prefix));
    }
    text.column.map_or_else(|| any.clone(), |column| format!("{column} : ({any})"))
}

fn quoted(phrase: &str, prefix: bool) -> String {
    format!("\"{}\"{}", phrase.replace('"', "\"\""), if prefix { "*" } else { "" })
}

/// The words of `text` as the index would have them, folded. Its tables are
/// older than ours: they keep a newer emoji in the word beside it, and take a
/// few letters for others, as `µ` for `μ`. For what both have alike it need
/// not be asked.
fn words(conn: &Connection, text: &str) -> Result<Vec<Vec<char>>, MailError> {
    if text.chars().all(alike) {
        return Ok(text.split(|c| !is_searchable(c)).filter(|word| !word.is_empty()).map(folded_word).collect());
    }
    words_by_index(conn, text)
}

fn words_by_index(conn: &Connection, text: &str) -> Result<Vec<Vec<char>>, MailError> {
    let index: String = conn.query_row("SELECT sql FROM main.sqlite_schema WHERE name = 'fts'", [], |row| row.get(0))?;
    let typed = Connection::open_in_memory()?;
    typed.execute_batch(&index)?;
    typed.execute_batch(WORDS)?;
    typed.execute("INSERT INTO fts (rowid, body) VALUES (1, ?1)", [text])?;
    let mut stmt = typed.prepare("SELECT term FROM temp.words ORDER BY offset")?;
    let words = stmt.query_map([], |row| Ok(folded_word(row.get_ref(0)?.as_str()?)))?;
    Ok(words.collect::<Result<_, _>>()?)
}

/// Whether `c` is of what the index has as we do: ASCII, and the everyday
/// Latin, Greek and Cyrillic letters.
fn alike(c: char) -> bool {
    c.is_ascii() || matches!(c, 'À'..='ž' | 'Ά'..='ώ' | 'Ѐ'..='ҁ' | 'Ҋ'..='ӿ') && is_searchable(c)
}

fn folded_word(word: &str) -> Vec<char> {
    word.chars().flat_map(|c| folded(c).unwrap_or_else(|| vec![c])).collect()
}

/// What `c` folds to, never empty, or `None` where `c` stands for itself: that
/// has a mark, which tells words apart, or is nothing, as the index has some
/// accents newer than its tables in its words.
fn folded(c: char) -> Option<Vec<char>> {
    let mut folded = Vec::new();
    fold_char(c, &mut |c| folded.push(c));
    (!folded.is_empty() && folded.iter().all(|&c| is_searchable(c))).then_some(folded)
}

/// A letter and what it folds to.
type Letter = (char, Vec<char>);

/// Every letter that folds to others, by the first of them. The planes from
/// U+30000 on have none.
static LETTERS: LazyLock<FxHashMap<char, Vec<Letter>>> = LazyLock::new(|| {
    let mut letters: FxHashMap<char, Vec<Letter>> = FxHashMap::default();
    for c in ('\u{80}'..'\u{30000}').filter(|&c| is_searchable(c)) {
        if let Some(folded) = folded(c)
            && let Some(&first) = folded.first()
            && folded != [c]
        {
            letters.entry(first).or_default().push((c, folded));
        }
    }
    letters
});

/// The letters that can be next in a spelling of what begins with `rest`, in
/// order, each with how much of `rest` it is. A prefix can end within one.
fn next_letters(rest: &[char], prefix: bool) -> Vec<(char, usize)> {
    let Some(first) = rest.first() else { return Vec::new() };
    let mut next = vec![(*first, 1)];
    for (letter, folded) in LETTERS.get(first).into_iter().flatten() {
        if rest.starts_with(folded) || prefix && folded.starts_with(rest) {
            next.push((*letter, folded.len().min(rest.len())));
        }
    }
    next.sort_unstable();
    next
}

/// The words of the index that fold to `word`, or with `prefix` what words
/// there begin with that does. Letter by letter, it goes on only from what
/// some word begins with, so it reads the list at a few places a letter.
fn spellings(conn: &Connection, word: &[char], prefix: bool) -> Result<Vec<String>, MailError> {
    let mut found = Vec::new();
    // What a word begins with, how much of `word` that is, and the first
    // word of the list from there on, as far as known.
    let mut begun = vec![(String::new(), 0, String::new())];
    while let Some((start, done, mut at)) = begun.pop() {
        for (letter, length) in next_letters(&word[done..], prefix) {
            let longer = format!("{start}{letter}");
            if at < longer {
                let Some(word) = first_from(conn, &longer)? else { break };
                at = word;
            }
            if !at.starts_with(&longer) {
                continue;
            }
            if done + length < word.len() {
                begun.push((longer, done + length, at.clone()));
            } else if prefix || at == longer {
                found.push(longer);
            }
        }
    }
    Ok(found)
}

/// The first word of the index that is `word` or after it.
fn first_from(conn: &Connection, word: &str) -> Result<Option<String>, MailError> {
    let mut stmt = conn.prepare_cached("SELECT term FROM temp.words WHERE term >= ?1 LIMIT 1")?;
    Ok(stmt.query_row([word], |row| row.get(0)).optional()?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn what_the_index_is_not_asked_for_is_alike() {
        let conn = Connection::open_in_memory().unwrap();
        conn.execute_batch(crate::db::schema::BASE_SCHEMA).unwrap();
        let text: String = ('\0'..=char::MAX).filter(|&c| alike(c)).flat_map(|c| ['a', c, 'b', ' ', c, ' ']).collect();
        assert_eq!(words(&conn, &text).unwrap(), words_by_index(&conn, &text).unwrap());
    }
}
