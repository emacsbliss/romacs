//! Full text as the index spells it. The index keeps a word as its mails
//! have it, less only Latin accents, so a word typed without them asks for
//! every spelling there that folds to the same letters
//! (`romacs_core::search_fold`). Which there are is read from the index's own
//! list of words: nothing is stored for it, and what is found as typed stays
//! found.

use crate::model::MailError;
use crate::query::compiler::{FullText, full_text};
use crate::query::parser::{Expr, Term};
use romacs_core::search_fold::fold_char;
use rusqlite::{Connection, OptionalExtension};
use rustc_hash::FxHashMap;
use std::sync::LazyLock;
use unicode_properties::{GeneralCategory, GeneralCategoryGroup, UnicodeGeneralCategory};

/// The index's words, in order, for one connection: a view of `fts`.
pub(crate) const WORDS: &str = "CREATE VIRTUAL TABLE IF NOT EXISTS temp.words USING fts5vocab(main, 'fts', 'instance')";

/// Up to this many spellings of a phrase are asked for unseen. Of more, only
/// those that some mail has.
const UNSEEN: usize = 32;

/// And of those this many. A phrase of many words that mails have in more
/// spellings than that, all at one place of it, is not found in every one.
const MOST: usize = 256;

/// `expr` with each full-text term as the `MATCH` for all its spellings, so
/// that evaluation, which may ask per message, looks none up again.
pub(crate) fn spelled(conn: &Connection, expr: &Expr) -> Result<Expr, MailError> {
    let all = |items: &[Expr]| items.iter().map(|item| spelled(conn, item)).collect::<Result<_, _>>();
    Ok(match expr {
        Expr::Term(term) => Expr::Term(match full_text(term) {
            Some(text) => Term::Match(matching(conn, &text)?),
            None => term.clone(),
        }),
        Expr::And(items) => Expr::And(all(items)?),
        Expr::Or(items) => Expr::Or(all(items)?),
        Expr::Not(item) => Expr::Not(Box::new(spelled(conn, item)?)),
        Expr::All => Expr::All,
    })
}

/// The `MATCH` for `text` as typed or in any spelling the index has.
fn matching(conn: &Connection, text: &FullText) -> Result<String, MailError> {
    let words = words(text.text);
    let mut phrases = vec![String::new()];
    for (at, word) in words.iter().enumerate() {
        if phrases.is_empty() {
            break;
        }
        let prefix = text.prefix && at + 1 == words.len();
        let spellings = spellings(conn, word, prefix)?;
        phrases = phrases.iter().flat_map(|start| spellings.iter().map(move |word| format!("{start} {word}"))).collect();
        if phrases.len() > UNSEEN {
            phrases = some_mail_has(conn, text.column, phrases, prefix)?;
        }
    }
    let typed = text.text.to_lowercase();
    let mut any = quoted(text.text, text.prefix);
    for phrase in phrases.iter().map(|phrase| phrase.trim_start()).filter(|&phrase| !phrase.is_empty() && phrase != typed) {
        any.push_str(" OR ");
        any.push_str(&quoted(phrase, text.prefix));
    }
    Ok(in_column(text.column, &any))
}

fn some_mail_has(conn: &Connection, column: Option<&str>, phrases: Vec<String>, prefix: bool) -> Result<Vec<String>, MailError> {
    let mut stmt = conn.prepare_cached("SELECT 1 FROM fts WHERE fts MATCH ?1 LIMIT 1")?;
    let mut had = Vec::new();
    for phrase in phrases {
        if stmt.exists([in_column(column, &quoted(&phrase, prefix))])? {
            had.push(phrase);
            if had.len() == MOST {
                break;
            }
        }
    }
    Ok(had)
}

fn in_column(column: Option<&str>, any: &str) -> String {
    column.map_or_else(|| any.to_owned(), |column| format!("{column} : ({any})"))
}

fn quoted(phrase: &str, prefix: bool) -> String {
    format!("\"{}\"{}", phrase.replace('"', "\"\""), if prefix { "*" } else { "" })
}

/// The words of `text`, folded, split where the index splits them.
fn words(text: &str) -> Vec<Vec<char>> {
    let folded: Vec<char> = text.chars().flat_map(|c| folded(c).unwrap_or_else(|| vec![c])).collect();
    folded.split(|&c| !in_word(c)).filter(|word| !word.is_empty()).map(<[char]>::to_vec).collect()
}

/// What `c` folds to, or nothing where that has a mark, at which the index
/// would split a word: `c` stands for itself then.
fn folded(c: char) -> Option<Vec<char>> {
    let mut folded = Vec::new();
    fold_char(c, &mut |c| folded.push(c));
    folded.iter().all(|&c| in_word(c)).then_some(folded)
}

/// Whether the index has `c` in its words.
fn in_word(c: char) -> bool {
    matches!(c.general_category_group(), GeneralCategoryGroup::Letter | GeneralCategoryGroup::Number)
        || c.general_category() == GeneralCategory::PrivateUse
}

/// A letter and what it folds to.
type Letter = (char, Vec<char>);

/// Every letter that folds to others, by the first of them. The planes from
/// U+30000 on have none.
static LETTERS: LazyLock<FxHashMap<char, Vec<Letter>>> = LazyLock::new(|| {
    let mut letters: FxHashMap<char, Vec<Letter>> = FxHashMap::default();
    for c in ('\u{80}'..'\u{30000}').filter(|&c| in_word(c)) {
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
    let mut next = vec![(rest[0], 1)];
    for (letter, folded) in LETTERS.get(&rest[0]).into_iter().flatten() {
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
