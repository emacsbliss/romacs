//! SQL for a query (`Expr`): a relation that already lists its threads,
//! a mailbox lookup or an FTS5 `MATCH` expression. `db::eval` combines them.

use crate::db::mailbox;
use crate::model::{EXCLUDED_TAGS, SearchReply, excluded_tag_bit};
use crate::query::parser::{Expr, Term};
use rustc_hash::FxHashSet;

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

/// The one FTS5 `MATCH` expression `expr` is, when it is only text terms.
pub(crate) fn try_pure_fts_match(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Term(t) => term_to_fts(t),
        Expr::And(items) => {
            let mut clauses = Vec::with_capacity(items.len());
            // FTS5's AND binds tighter than OR: an OR among the children
            // must stay one child.
            for item in items {
                clauses.push(format!("({})", try_pure_fts_match(item)?));
            }
            Some(clauses.join(" AND "))
        }
        Expr::Or(items) => {
            let mut clauses = Vec::with_capacity(items.len());
            for item in items {
                clauses.push(format!("({})", try_pure_fts_match(item)?));
            }
            Some(clauses.join(" OR "))
        }
        Expr::All | Expr::Not(_) => None,
    }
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

fn term_to_fts(term: &Term) -> Option<String> {
    if exact_mailbox(term).is_some() {
        return None;
    }
    match term {
        Term::From(v) => format_fts_column("from_addr", &address_prefix(v)),
        Term::To(v) => format_fts_column("to_addr", &address_prefix(v)),
        Term::Subject(v) => format_fts_column("subject", v),
        Term::Text(v) => format_fts_text(v),
        Term::Phrase(v) => format_fts_phrase(v),
        Term::Tag(_) | Term::Date(_) | Term::Folder(_) | Term::Id(_) | Term::Thread(_) | Term::ThreadOf(_) => None,
    }
}

/// A `from:`/`to:` value as a prefix: a partial name or address finds
/// the people it starts (`from:kamen` finds Kamens), as one types it.
fn address_prefix(raw: &str) -> String {
    let alnum = raw.chars().filter(|c| c.is_alphanumeric()).count();
    if raw.ends_with('*') || alnum < ADDRESS_PREFIX_MIN {
        raw.to_owned()
    } else {
        format!("{raw}*")
    }
}

fn format_fts_column(col: &str, raw: &str) -> Option<String> {
    let inner = format_fts_text(raw)?;
    Some(format!("{col} : {inner}"))
}

fn format_fts_text(raw: &str) -> Option<String> {
    let prefix_star = raw.ends_with('*');
    let stripped = raw.trim_end_matches('*');
    if !stripped.chars().any(char::is_alphanumeric) {
        return None;
    }
    let escaped = stripped.replace('"', "\"\"");
    if prefix_star {
        Some(format!("\"{escaped}\"*"))
    } else {
        Some(format!("\"{escaped}\""))
    }
}

fn format_fts_phrase(raw: &str) -> Option<String> {
    if !raw.chars().any(char::is_alphanumeric) {
        return None;
    }
    let escaped = raw.replace('"', "\"\"");
    Some(format!("\"{escaped}\""))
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
