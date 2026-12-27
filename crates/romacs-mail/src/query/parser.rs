//! Pure recursive-descent parser for the notmuch query language subset.

use crate::db::bitset::Bitset;
use crate::db::name;
use crate::model::MailError;
use rustc_hash::FxHashSet;
use unicode_properties::{GeneralCategoryGroup, UnicodeGeneralCategory};

/// Parsed query AST.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expr {
    /// `*`: match all (subject to default excluded tags).
    All,
    /// Single leaf predicate.
    Term(Term),
    /// Conjunction of two or more expressions.
    And(Vec<Expr>),
    /// Disjunction of two or more expressions.
    Or(Vec<Expr>),
    /// Logical negation.
    Not(Box<Expr>),
}

/// Leaf query term.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    /// `tag:T`
    Tag(String),
    /// `from:A`
    From(String),
    /// `to:A`
    To(String),
    /// `subject:W`
    Subject(String),
    /// `date:R`
    Date(String),
    /// `folder:F`
    Folder(String),
    /// `id:NAME` or `id:"<MESSAGE-ID>"`, as `db::name::condition` takes it.
    Id(String),
    /// `thread:N`
    Thread(i64),
    /// `thread:NAME` or `thread:"<MESSAGE-ID>"`: the thread that message is in now.
    ThreadOf(String),
    /// Unquoted free word.
    Text(String),
    /// `"quoted phrase"`.
    Phrase(String),
    /// The FTS5 `MATCH` of a full-text term, as `db::spelling` has it: never typed.
    Match(String),
    /// The mails a text term finds, already looked up (`db::places`).
    Found(Bitset),
}

impl Expr {
    /// The words and phrases a match shows in a message's text: free
    /// words, quoted phrases and `subject:` values, outside any `not`,
    /// lowercased, in query order, each once.  A trailing `*` stays: the
    /// word is a prefix.
    #[must_use]
    pub fn text_terms(&self) -> Vec<String> {
        let mut out = Vec::new();
        self.collect_text_terms(&mut out);
        let mut had = FxHashSet::default();
        out.retain(|term| had.insert(term.clone()));
        out
    }

    /// Whether a term is `folder:` alone, the mail of the root itself.
    #[must_use]
    pub fn names_root_folder(&self) -> bool {
        self.leaves().iter().any(|leaf| matches!(leaf, Self::Term(Term::Folder(folder)) if folder.is_empty()))
    }

    /// Every `*` and term, wherever it is.
    #[must_use]
    pub fn leaves(&self) -> Vec<&Self> {
        match self {
            Self::All | Self::Term(_) => vec![self],
            Self::Not(item) => item.leaves(),
            Self::And(items) | Self::Or(items) => items.iter().flat_map(Self::leaves).collect(),
        }
    }

    fn collect_text_terms(&self, out: &mut Vec<String>) {
        match self {
            Self::Term(Term::Text(w) | Term::Phrase(w) | Term::Subject(w)) => {
                let term = w.to_lowercase();
                if term.chars().any(char::is_alphanumeric) {
                    out.push(term);
                }
            }
            Self::And(items) | Self::Or(items) => items.iter().for_each(|e| e.collect_text_terms(out)),
            Self::All | Self::Not(_) | Self::Term(_) => {}
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Token {
    LParen,
    RParen,
    And,
    Or,
    Not,
    Star,
    Word(String),
    Quoted(String),
    Prefixed { key: String, value: String, negated: bool },
    AddressGroup { key: String, negated: bool },
}

/// Parse a query string into an `Expr`.
///
/// # Errors
/// Returns `MailError::Query` on syntax errors, unclosed quotes/parentheses, or invalid terms.
pub fn parse_query(input: &str) -> Result<Expr, MailError> {
    let tokens = tokenize(input)?;
    if tokens.is_empty() {
        return Err(MailError::Query("empty query".into()));
    }
    let mut parser = Parser { tokens, pos: 0 };
    let expr = parser.parse_or()?;
    if parser.pos < parser.tokens.len() {
        // What starts no term and joins none is a closing parenthesis.
        return Err(MailError::Query("a ) without its (".into()));
    }
    Ok(expr)
}

fn tokenize(input: &str) -> Result<Vec<Token>, MailError> {
    let mut tokens = Vec::new();
    let bytes = input.as_bytes();
    let mut i = 0;
    let mut address_depth = 0_usize;

    while i < bytes.len() {
        if bytes[i].is_ascii_whitespace() {
            i += 1;
            continue;
        }
        match bytes[i] {
            b'(' => {
                if address_depth > 0 || matches!(tokens.last(), Some(Token::AddressGroup { .. })) {
                    address_depth += 1;
                }
                tokens.push(Token::LParen);
                i += 1;
            }
            b')' => {
                address_depth = address_depth.saturating_sub(1);
                tokens.push(Token::RParen);
                i += 1;
            }
            b'"' => {
                let (quoted, next) = read_quoted(input, i, address_depth > 0)?;
                tokens.push(Token::Quoted(quoted));
                i = next;
            }
            _ => {
                let (tok, next) = read_word_or_prefix(input, i)?;
                tokens.push(tok);
                i = next;
            }
        }
    }
    Ok(tokens)
}

fn read_quoted(input: &str, start: usize, address: bool) -> Result<(String, usize), MailError> {
    let mut out = String::new();
    let mut chars = input[start + 1..].char_indices();
    while let Some((off, ch)) = chars.next() {
        match ch {
            '"' => {
                let end = start + off + 2;
                // An adjacent wildcard modifies a quoted mailbox just as
                // it does a bare one. A separate '*' still means all mail.
                if address && input[end..].starts_with('*') {
                    out.push('*');
                    return Ok((out, end + 1));
                }
                return Ok((out, end));
            }
            '\\' => {
                if let Some((_, esc)) = chars.next() {
                    out.push(esc);
                } else {
                    break;
                }
            }
            _ => out.push(ch),
        }
    }
    Err(MailError::Query("missing closing \"".into()))
}

fn read_word_or_prefix(input: &str, start: usize) -> Result<(Token, usize), MailError> {
    let rest = &input[start..];
    let mut end = 0;
    let bytes = rest.as_bytes();
    while end < bytes.len() && !matches!(bytes[end], b' ' | b'\t' | b'\n' | b'\r' | b'(' | b')' | b'"') {
        end += 1;
    }
    let word = &rest[..end];
    if let Some(colon) = word.find(':') {
        let raw_key = &word[..colon];
        let (negated, key_str) = match raw_key.strip_prefix('-') {
            Some(k) => (true, k),
            None => (false, raw_key),
        };
        let key = key_str.to_ascii_lowercase();
        if is_known_prefix(&key) {
            let after_colon = start + colon + 1;
            if matches!(key.as_str(), "from" | "to") && input.as_bytes().get(after_colon) == Some(&b'(') {
                return Ok((Token::AddressGroup { key, negated }, after_colon));
            }
            let (value, next) = if input.as_bytes().get(after_colon) == Some(&b'"') {
                read_quoted(input, after_colon, matches!(key.as_str(), "from" | "to"))?
            } else {
                (rest[colon + 1..end].to_owned(), start + end)
            };
            return Ok((Token::Prefixed { key, value, negated }, next));
        }
    }
    let tok = classify_word(word);
    Ok((tok, start + end))
}

fn classify_word(word: &str) -> Token {
    if word == "*" {
        return Token::Star;
    }
    match word.to_ascii_lowercase().as_str() {
        "and" => Token::And,
        "or" => Token::Or,
        "not" => Token::Not,
        _ => Token::Word(word.to_owned()),
    }
}

fn is_known_prefix(key: &str) -> bool {
    matches!(
        key,
        "tag" | "is" | "from" | "to" | "subject" | "date" | "folder" | "id" | "thread"
    )
}

/// The word `token` is as an operator.
fn operator(token: &Token) -> Option<&'static str> {
    match token {
        Token::And => Some("and"),
        Token::Or => Some("or"),
        Token::Not => Some("not"),
        _ => None,
    }
}

struct Parser {
    tokens: Vec<Token>,
    pos: usize,
}

impl Parser {
    fn peek(&self) -> Option<&Token> {
        self.tokens.get(self.pos)
    }

    fn next(&mut self) -> Option<Token> {
        if self.pos < self.tokens.len() {
            let tok = self.tokens[self.pos].clone();
            self.pos += 1;
            Some(tok)
        } else {
            None
        }
    }

    fn parse_or(&mut self) -> Result<Expr, MailError> {
        let mut items = vec![self.parse_and()?];
        while matches!(self.peek(), Some(Token::Or)) {
            self.pos += 1;
            items.push(self.parse_and()?);
        }
        Ok(if items.len() == 1 {
            items.remove(0)
        } else {
            Expr::Or(items)
        })
    }

    fn parse_and(&mut self) -> Result<Expr, MailError> {
        let mut items = vec![self.parse_not()?];
        loop {
            if matches!(self.peek(), Some(Token::And)) {
                self.pos += 1;
                items.push(self.parse_not()?);
            } else if self.starts_primary() {
                items.push(self.parse_not()?);
            } else {
                break;
            }
        }
        Ok(if items.len() == 1 {
            items.remove(0)
        } else {
            Expr::And(items)
        })
    }

    fn starts_primary(&self) -> bool {
        matches!(
            self.peek(),
            Some(
                Token::LParen
                    | Token::Not
                    | Token::Star
                    | Token::Word(_)
                    | Token::Quoted(_)
                    | Token::Prefixed { .. }
                    | Token::AddressGroup { .. }
            )
        )
    }

    fn parse_not(&mut self) -> Result<Expr, MailError> {
        if matches!(self.peek(), Some(Token::Not)) {
            self.pos += 1;
            let inner = self.parse_not()?;
            return Ok(Expr::Not(Box::new(inner)));
        }
        self.parse_primary()
    }

    /// Why no term starts at token `at`, where one has to.
    fn no_term(&self, at: usize) -> MailError {
        let (before, found) = (self.tokens[..at].last(), self.tokens.get(at));
        let why = match (before.and_then(operator), found.and_then(operator)) {
            (Some(word), _) => format!("nothing after \"{word}\""),
            (None, Some(word)) => format!("nothing before \"{word}\""),
            _ if found.is_none() => "missing closing )".into(),
            _ if before.is_some() => "nothing inside ( )".into(),
            _ => "a ) without its (".into(),
        };
        MailError::Query(why)
    }

    fn parse_primary(&mut self) -> Result<Expr, MailError> {
        let at = self.pos;
        match self.next() {
            Some(Token::LParen) => {
                let inner = self.parse_or()?;
                if !matches!(self.next(), Some(Token::RParen)) {
                    return Err(MailError::Query("missing closing )".into()));
                }
                Ok(inner)
            }
            Some(Token::Star) => Ok(Expr::All),
            Some(Token::Word(w)) => Ok(Expr::Term(Term::Text(searchable(w)?))),
            Some(Token::Quoted(p)) => Ok(Expr::Term(Term::Phrase(searchable(p)?))),
            Some(Token::AddressGroup { key, negated }) => {
                let mut expr = self.parse_primary()?;
                address_group(&mut expr, &key)?;
                Ok(if negated { Expr::Not(Box::new(expr)) } else { expr })
            }
            Some(Token::Prefixed { key, value, negated }) => {
                let term = build_prefixed_term(&key, value)?;
                let expr = Expr::Term(term);
                Ok(if negated { Expr::Not(Box::new(expr)) } else { expr })
            }
            None | Some(Token::RParen | Token::And | Token::Or | Token::Not) => Err(self.no_term(at)),
        }
    }
}

/// Make `from:(ann or bob)` the same query as `(from:ann or from:bob)`.
/// The ordinary parser has already checked the words and grouped the operators.
fn address_group(expr: &mut Expr, key: &str) -> Result<(), MailError> {
    match expr {
        Expr::Term(Term::Text(word) | Term::Phrase(word)) => {
            let value = std::mem::take(word);
            *expr = Expr::Term(if key == "from" { Term::From(value) } else { Term::To(value) });
        }
        Expr::And(items) | Expr::Or(items) => {
            for item in items {
                address_group(item, key)?;
            }
        }
        Expr::Not(inner) => address_group(inner, key)?,
        Expr::All | Expr::Term(_) => {
            return Err(MailError::Query(format!("expected a name or address inside {key}:(...)")));
        }
    }
    Ok(())
}

/// Whether the index can find `c`: a letter or digit, as the full-text
/// index's own older tables have them.
pub(crate) fn is_searchable(c: char) -> bool {
    matches!(c.general_category_group(), GeneralCategoryGroup::Letter | GeneralCategoryGroup::Number)
        && !matches!(c, '\u{19B0}'..='\u{19C9}' | '\u{1CF2}' | '\u{1CF3}')
}

/// `text`, or an error when it has nothing to look for: matching no mail, its
/// negation would match all.
fn searchable(text: String) -> Result<String, MailError> {
    if text.chars().any(is_searchable) {
        Ok(text)
    } else {
        Err(MailError::Query(format!("no letter or digit to search for in \"{text}\"")))
    }
}

fn build_prefixed_term(key: &str, value: String) -> Result<Term, MailError> {
    let bare = match key {
        "id" | "thread" => value.trim_matches(|c: char| c.is_whitespace() || matches!(c, '<' | '>')),
        "folder" => value.trim_matches(|c: char| c.is_whitespace() || c == '/'),
        "date" => value.trim_matches(|c: char| c.is_whitespace() || c == '.'),
        _ => value.trim(),
    };
    if bare.is_empty() && !(key == "folder" && value.is_empty()) {
        return Err(MailError::Query(format!("missing value for {key}:")));
    }
    match key {
        "tag" | "is" => Ok(Term::Tag(value)),
        "from" => Ok(Term::From(searchable(value)?)),
        "to" => Ok(Term::To(searchable(value)?)),
        "subject" => Ok(Term::Subject(searchable(value)?)),
        "date" => Ok(Term::Date(value)),
        "folder" => {
            let folder = value.trim_matches('/');
            if !value.is_empty() && folder.split('/').any(|name| matches!(name, "" | "." | "..")) {
                return Err(MailError::Query(format!("no folder can have the name \"{value}\"")));
            }
            Ok(Term::Folder(folder.to_owned()))
        }
        "id" => Ok(Term::Id(value)),
        "thread" => {
            if name::bracketed(&value).is_some() || name::message_id(&value).is_some() {
                return Ok(Term::ThreadOf(value));
            }
            let number = value.parse().ok().filter(|&number| number > 0);
            Ok(Term::Thread(number.ok_or_else(|| MailError::Query(format!("invalid thread id: {value}")))?))
        }
        _ => Err(MailError::Query(format!("unknown prefix: {key}:"))),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn address_groups_keep_each_operator_with_its_field() {
        let grouped = r#"tag:inbox from:("Ann Lee" or bob) -to:(dev and (sales or not support))"#;
        let expanded = r#"tag:inbox (from:"Ann Lee" or from:bob) not (to:dev and (to:sales or not to:support))"#;
        assert_eq!(parse_query(grouped).expect("groups"), parse_query(expanded).expect("expanded"));
        let quoted = r#"-from:"ann@example.org"* to:("dev@example.org"* or sales)"#;
        let bare = "-from:ann@example.org* (to:dev@example.org* or to:sales)";
        assert_eq!(parse_query(quoted).expect("quoted prefixes"), parse_query(bare).expect("prefixes"));
        for bad in ["from:()", "to:(dev or)", "-from:(*)", "from:(ann or tag:deleted)", r#"to:"" (bob)"#] {
            assert!(parse_query(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn a_bad_query_is_refused_in_plain_words() {
        for (query, why) in [
            ("budget ()", "nothing inside ( )"),
            ("-from:()", "nothing inside ( )"),
            ("budget (", "missing closing )"),
            ("to:(dev", "missing closing )"),
            ("budget)", "a ) without its ("),
            (") budget", "a ) without its ("),
            ("ann or", "nothing after \"or\""),
            ("(ann AND )", "nothing after \"and\""),
            ("ann or and bob", "nothing after \"or\""),
            ("not", "nothing after \"not\""),
            ("or ann", "nothing before \"or\""),
            ("(and ann)", "nothing before \"and\""),
            ("subject:\"a b", "missing closing \""),
            ("\"a\\", "missing closing \""),
            ("\\", "no letter or digit to search for in \"\\\""),
            ("folder:a\\/../b", "no folder can have the name \"a\\/../b\""),
        ] {
            let MailError::Query(said) = parse_query(query).expect_err(query) else { panic!("{query}") };
            assert_eq!(said, why, "{query}");
        }
    }

    #[test]
    fn the_index_finds_every_searchable_character() {
        let conn = rusqlite::Connection::open_in_memory().expect("open");
        conn.execute_batch(
            "CREATE VIRTUAL TABLE t USING fts5(x, tokenize='unicode61 remove_diacritics 2');
             CREATE VIRTUAL TABLE v USING fts5vocab(t, 'instance');",
        )
        .expect("tables");
        let all: Vec<char> = ('\0'..=char::MAX).filter(|&c| is_searchable(c)).collect();
        {
            let mut put = conn.prepare("INSERT INTO t (rowid, x) VALUES (?1, ?2)").expect("sql");
            for &c in &all {
                put.execute(rusqlite::params![u32::from(c), c.to_string()]).expect("put");
            }
        }
        let found: i64 = conn.query_row("SELECT count(DISTINCT doc) FROM v", [], |r| r.get(0)).expect("count");
        assert!(all.len() > 100_000);
        assert_eq!(usize::try_from(found), Ok(all.len()));
    }
}
