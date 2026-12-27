//! SQL for a query (`Expr`): a relation that already lists its threads,
//! a mailbox lookup or an FTS5 `MATCH` expression. `db::eval` combines them.

use crate::db::mailbox;
use crate::model::{EXCLUDED_TAGS, SearchReply, excluded_tag_bit};
use crate::query::parser::{Expr, Term};
use rustc_hash::FxHashSet;
use std::fmt::Write as _;

/// The column of the relation `from` that names a thread: the name of its
/// first message.
pub(crate) fn first_message_of(from: &str) -> String {
    format!("(SELECT m.name FROM messages m WHERE m.thread_id = {from}.id ORDER BY m.date, m.id LIMIT 1)")
}

/// The column of the relation `from` that names all messages of a thread.
pub(crate) fn messages_of(from: &str) -> String {
    format!("(SELECT json_group_array(m.name) FROM messages m WHERE m.thread_id = {from}.id)")
}

/// SQL that, given a mail's name, selects the thread it is in, the `id` of
/// every relation `from` can be.
pub(crate) const THREAD_OF: &str = "SELECT thread_id FROM messages WHERE name = ?";

/// The relation with the threads of `expr`, if one is kept: all mail, or a tag
/// that hides none.
#[must_use]
pub fn direct_search(expr: &Expr) -> Option<SearchReply> {
    match expr {
        Expr::All => Some(SearchReply {
            mail: first_message_of("threads"),
            mails: messages_of("threads"),
            thread: THREAD_OF.into(),
            from: "threads".into(),
            where_clause: "visible = 1".into(),
            args: Vec::new(),
            search: None,
            total: None,
            seen: None,
            terms: Vec::new(),
        }),
        Expr::Term(Term::Tag(tag)) if !EXCLUDED_TAGS.contains(&tag.as_str()) => Some(SearchReply {
            mail: first_message_of("thread_tag_rows"),
            mails: messages_of("thread_tag_rows"),
            thread: THREAD_OF.into(),
            from: "thread_tag_rows".into(),
            where_clause: "_tag = ? AND _visible = 1".into(),
            args: vec![serde_json::Value::from(tag.as_str())],
            search: None,
            total: None,
            seen: None,
            terms: Vec::new(),
        }),
        _ => None,
    }
}

/// No `MATCH` made of several is longer than this, in bytes: FTS5 reads one in
/// time quadratic to its length and cannot be stopped meanwhile.
const LONGEST: usize = 1 << 14;

/// The one FTS5 `MATCH` expression `expr` is, when it is only full text,
/// already spelled (`db::spelling`), and not too long for one.
pub(crate) fn try_pure_fts_match(expr: &Expr) -> Option<String> {
    let (items, joint) = match expr {
        Expr::Term(Term::Match(text)) => return Some(text.clone()),
        Expr::And(items) => (items, " AND "),
        Expr::Or(items) => (items, " OR "),
        Expr::All | Expr::Not(_) | Expr::Term(_) => return None,
    };
    let mut joined = String::new();
    for item in items {
        // FTS5's AND binds tighter than OR: an OR among the children
        // must stay one child.
        let clause = try_pure_fts_match(item)?;
        if joined.len() + clause.len() > LONGEST {
            return None;
        }
        let joint = if joined.is_empty() { "" } else { joint };
        let _ = write!(joined, "{joint}({clause})");
    }
    Some(joined)
}

/// As few `MATCH` expressions as may be for the full text among `items`, all of
/// which are to match.
pub(crate) fn fts_matches(items: &[Expr]) -> Vec<String> {
    let mut matches: Vec<String> = Vec::new();
    for clause in items.iter().filter_map(try_pure_fts_match) {
        match matches.last_mut() {
            Some(last) if last.len() + clause.len() <= LONGEST => {
                let _ = write!(last, " AND ({clause})");
            }
            _ => matches.push(format!("({clause})")),
        }
    }
    matches
}

/// The excluded tags (`spam`, `deleted`, `muted`) `expr` does not name, as a mask.
pub(crate) fn compute_excl_mask(expr: &Expr) -> u8 {
    let mut named_tags = FxHashSet::default();
    collect_named_tags(expr, &mut named_tags);
    EXCLUDED_TAGS
        .iter()
        .filter(|&&t| !named_tags.contains(t))
        .fold(0u8, |acc, &t| acc | excluded_tag_bit(t))
}

/// Shortest `from:`/`to:` value matched as a prefix: shorter ones would
/// expand to most of the index's words (`"m"*` reads 176K documents).
const ADDRESS_PREFIX_MIN: usize = 3;

/// The mailbox at the end of `Name <address>`. A quoted local part
/// can itself contain an opening angle bracket.
fn terminal_mailbox(value: &str) -> Option<&str> {
    let body = value.strip_suffix('>')?;
    let (left, _) = body.rsplit_once('@')?;
    let open = match left.strip_suffix('"') {
        Some(local) => local.rfind("<\"")?,
        None => left.rfind('<')?,
    };
    Some(body[open + 1..].trim())
}

/// A complete address selects one mailbox. A domain without a dot still
/// finds prefixes while typing. Brackets force a match on a local host.
pub(crate) fn exact_mailbox(term: &Term) -> Option<(&str, i64)> {
    let (value, role) = match term {
        Term::From(value) => (value.trim(), mailbox::FROM),
        Term::To(value) => (value.trim(), mailbox::TO),
        _ => return None,
    };
    let bracketed = terminal_mailbox(value);
    let address = bracketed.unwrap_or(value);
    let (local, domain) = address.rsplit_once('@')?;
    if local.is_empty() || domain.is_empty() || value.ends_with('*') {
        return None;
    }
    if bracketed.is_none() {
        // The index preserves local-part quotes, including any spaces or @ inside.
        let quoted = local.starts_with('"') && local.ends_with('"');
        if !quoted && (local.contains(['@', '<', '>']) || local.contains(char::is_whitespace)) {
            return None;
        }
        if domain.contains(['<', '>']) || domain.contains(char::is_whitespace)
            || !domain.contains('.') || domain.split('.').any(str::is_empty)
        {
            return None;
        }
    }
    Some((address, role))
}

/// What a term finds by full text.
pub(crate) struct FullText<'a> {
    /// The one column it is about.
    pub(crate) column: Option<&'static str>,
    /// The words typed.
    pub(crate) text: &'a str,
    /// Whether words beginning with the last one count.
    pub(crate) prefix: bool,
}

/// The full text `term` asks for, if it does and has a word in it.
pub(crate) fn full_text(term: &Term) -> Option<FullText<'_>> {
    if exact_mailbox(term).is_some() {
        return None;
    }
    let (column, raw) = match term {
        Term::From(v) => (Some("from_addr"), v),
        Term::To(v) => (Some("to_addr"), v),
        Term::Subject(v) => (Some("subject"), v),
        Term::Text(v) | Term::Phrase(v) => (None, v),
        Term::Match(_) | Term::Found(_) | Term::Tag(_) | Term::Date(_) | Term::Folder(_) | Term::Id(_) | Term::Thread(_) | Term::ThreadOf(_) => return None,
    };
    let starred = !matches!(term, Term::Phrase(_)) && raw.ends_with('*');
    let text = if starred { raw.trim_end_matches('*') } else { raw };
    let letters = text.chars().filter(|c| c.is_alphanumeric()).count();
    // A partial name or address finds the people it starts (`from:kamen`
    // finds Kamens), as one types it.
    let person = matches!(term, Term::From(_) | Term::To(_));
    (letters > 0).then_some(FullText { column, text, prefix: starred || person && letters >= ADDRESS_PREFIX_MIN })
}

fn collect_named_tags<'a>(expr: &'a Expr, out: &mut FxHashSet<&'a str>) {
    match expr {
        Expr::Term(Term::Tag(t)) => {
            out.insert(t.as_str());
        }
        Expr::And(items) | Expr::Or(items) => {
            for item in items {
                collect_named_tags(item, out);
            }
        }
        Expr::Not(inner) => collect_named_tags(inner, out),
        Expr::All | Expr::Term(_) => {}
    }
}
