//! Test-only items, fields, statements and arms in a Rust token stream.
use super::rust_tokens::Token;

/// The first token to keep after a test-only construct starting at I.
pub fn past_test(toks: &[Token], i: usize) -> Option<usize> {
    cfg_test(toks, i).then(|| past_item(toks, past_attributes(toks, i)))
}

pub fn punct(toks: &[Token], i: usize, c: char) -> bool {
    toks.get(i) == Some(&Token::Punct(c))
}

pub fn ident(toks: &[Token], i: usize) -> Option<&str> {
    if let Some(Token::Ident(name)) = toks.get(i) { Some(name) } else { None }
}

/// Whether `#[cfg(test)]` starts at I.
fn cfg_test(toks: &[Token], i: usize) -> bool {
    punct(toks, i, '#') && punct(toks, i + 1, '[') && ident(toks, i + 2) == Some("cfg") && punct(toks, i + 3, '(')
        && ident(toks, i + 4) == Some("test") && punct(toks, i + 5, ')') && punct(toks, i + 6, ']')
}

/// Past the `#[..]` attributes from I, brackets balanced.
fn past_attributes(toks: &[Token], mut i: usize) -> usize {
    while punct(toks, i, '#') && punct(toks, i + 1, '[') {
        let mut brackets = 0usize;
        while i < toks.len() {
            if punct(toks, i, '[') { brackets += 1; }
            if punct(toks, i, ']') { brackets -= 1; if brackets == 0 { break; } }
            i += 1;
        }
        i += 1;
    }
    i
}

/// Strict keywords that start a declaration: an item, or a `let` statement.
const DECLARES: &[&str] = &["fn", "struct", "enum", "trait", "impl", "type", "mod", "use", "static", "const",
                            "extern", "unsafe", "async", "let"];

/// Whether a declaration starts at I, past its visibility: only its `;` or
/// body ends one, while a `,` also ends a field, arm or expression.
/// `union` and `macro_rules` are contextual keywords, and declare only as
/// `union NAME {`, `<` or `where`, and `macro_rules!`.
fn declaration(toks: &[Token], mut i: usize) -> bool {
    if ident(toks, i) == Some("pub") {
        i += 1;
        if punct(toks, i, '(') { while i < toks.len() && !punct(toks, i, ')') { i += 1; } i += 1; }
    }
    match ident(toks, i) {
        Some("macro_rules") => punct(toks, i + 1, '!'),
        Some("union") => union_declares(toks, i),
        word => word.is_some_and(|word| DECLARES.contains(&word)),
    }
}

/// Rust's strict and reserved keywords, which no plain identifier spells.
const KEYWORDS: &[&str] = &[
    "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum", "extern", "false", "fn",
    "for", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut", "pub", "ref", "return", "self", "Self",
    "static", "struct", "super", "trait", "true", "type", "unsafe", "use", "where", "while", "abstract", "become",
    "box", "do", "final", "gen", "macro", "override", "priv", "try", "typeof", "unsized", "virtual", "yield",
];

/// Whether the `union` at I declares one: its name, an identifier that is
/// no keyword or a raw `r#NAME`, then `{`, `<` or `where`.
fn union_declares(toks: &[Token], i: usize) -> bool {
    let raw = ident(toks, i + 1) == Some("r") && punct(toks, i + 2, '#');
    let name = if raw { i + 3 } else { i + 1 };
    ident(toks, name).is_some_and(|word| raw || !KEYWORDS.contains(&word))
        && (punct(toks, name + 1, '{') || punct(toks, name + 1, '<') || ident(toks, name + 1) == Some("where"))
}

/// Past the declaration, field, arm or expression from I: through its first
/// body, or past the `;`, or for all but a declaration the `,`, that ends
/// it, with `()`, `[]` and `{}` balanced. An enclosing closer ends it before
/// itself.
fn past_item(toks: &[Token], mut i: usize) -> usize {
    let commas_end = !declaration(toks, i);
    let mut nested = 0usize;
    while i < toks.len() {
        let opens = punct(toks, i, '(') || punct(toks, i, '[') || punct(toks, i, '{');
        let closes = punct(toks, i, ')') || punct(toks, i, ']') || punct(toks, i, '}');
        if closes && nested == 0 { return i; }
        if opens { nested += 1; }
        if closes {
            nested -= 1;
            if nested == 0 && punct(toks, i, '}') { return i + 1; }
        }
        if nested == 0 && (punct(toks, i, ';') || (commas_end && punct(toks, i, ','))) { return i + 1; }
        i += 1;
    }
    i
}
