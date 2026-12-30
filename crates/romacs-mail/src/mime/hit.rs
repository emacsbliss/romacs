//! Why a message matched: the line of its body that holds a query's
//! words, clipped around the first, with each word's place in it.
//! Words match as full-text search has them (whole, a trailing `*` a
//! prefix), or, for a filter typed live, anywhere in a word.  Neither case
//! nor accents count, as they do not to the search (`db::spelling`).

use crate::mime::snippet::SNIPPET_CHARS;
use romacs_core::search_fold::{fold, fold_char, source_span, sources};
use serde::Serialize;

/// How a word is looked for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mode {
    /// Whole words, as full-text search matched them.
    Words,
    /// Anywhere, as a filter matches what is typed so far.
    Substring,
}

/// One word to find, folded.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Needle {
    word: Vec<char>,
    prefix: bool,
}

/// What to look for: words from query terms (`Expr::text_terms`) or
/// filter words.
#[derive(Debug, Clone)]
pub struct Needles {
    words: Vec<Needle>,
    /// Terms of several words (a quoted phrase, `follow-up`): their words
    /// in order, nothing but punctuation and spaces between.
    phrases: Vec<Vec<Needle>>,
    mode: Mode,
    /// Bitmask of ASCII first characters across `words` for 1-instruction rejection.
    ascii_first_mask: u128,
    has_non_ascii_first: bool,
}

impl Needles {
    /// The words of `terms`; in `Mode::Words` a term splits into its
    /// tokens (`bug#123` is `bug` and `123`), a trailing `*` a prefix.
    #[must_use]
    pub fn new<S: AsRef<str>>(terms: &[S], mode: Mode) -> Self {
        let mut words = Vec::new();
        let mut phrases = Vec::new();
        for term in terms {
            let term = term.as_ref();
            match mode {
                Mode::Substring => {
                    let word = fold(term.trim());
                    if !word.is_empty() {
                        words.push(Needle { word, prefix: true });
                    }
                }
                Mode::Words => {
                    let prefix = term.ends_with('*');
                    // Folded first: an accent of its own is no letter, but ends no word.
                    let folded = fold(term);
                    let tokens: Vec<&[char]> =
                        folded.split(|c| !in_word(*c)).filter(|t| !t.is_empty()).collect();
                    let last = tokens.len().saturating_sub(1);
                    let term_words: Vec<Needle> = tokens
                        .into_iter()
                        .enumerate()
                        .map(|(i, token)| Needle { word: token.to_vec(), prefix: prefix && i == last })
                        .collect();
                    if term_words.len() > 1 {
                        phrases.push(term_words.clone());
                    }
                    words.extend(term_words);
                }
            }
        }
        let (mut ascii_first_mask, mut has_non_ascii_first) = (0u128, false);
        for n in &words {
            if let Some(&c) = n.word.first() {
                if (c as u32) < 128 {
                    ascii_first_mask |= 1u128 << (c as u32);
                } else {
                    has_non_ascii_first = true;
                }
            }
        }
        Self { words, phrases, mode, ascii_first_mask, has_non_ascii_first }
    }

    /// Whether there is nothing to look for.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.words.is_empty()
    }

    /// Where each word lies in `line`, as (start, end) character
    /// offsets, sorted, overlaps merged.
    #[must_use]
    pub fn spans(&self, line: &str) -> Vec<(usize, usize)> {
        if self.words.is_empty() {
            return Vec::new();
        }
        let hay = fold(line);
        self.spans_folded(line, &hay)
    }

    fn spans_folded(&self, line: &str, hay: &[char]) -> Vec<(usize, usize)> {
        let mut spans = Vec::new();
        match self.mode {
            Mode::Words => self.collect_word_spans(hay, &mut spans),
            Mode::Substring => {
                for needle in &self.words {
                    find_all_subslice(hay, &needle.word, &mut spans);
                }
            }
        }
        spans.sort_unstable();
        spans.dedup_by(|b, a| {
            let merge = b.0 <= a.1;
            if merge {
                a.1 = a.1.max(b.1);
            }
            merge
        });
        if !spans.is_empty() && !line.is_ascii() {
            let sources = sources(line);
            for span in &mut spans {
                *span = source_span(&sources, *span);
            }
        }
        spans
    }

    fn collect_word_spans(&self, hay: &[char], spans: &mut Vec<(usize, usize)>) {
        let tokens = word_tokens(hay);
        for &(start, end) in &tokens {
            let tok = &hay[start..end];
            if !self.could_start(tok[0]) {
                continue;
            }
            for needle in &self.words {
                if token_matches(tok, needle) {
                    spans.push((start, start + needle.word.len()));
                }
            }
        }
        for phrase in &self.phrases {
            if tokens.len() < phrase.len() {
                continue;
            }
            for t in 0..=tokens.len() - phrase.len() {
                if let Some(end) = phrase_at_token(hay, &tokens, t, phrase) {
                    spans.push((tokens[t].0, end));
                }
            }
        }
    }

    fn could_start(&self, c: char) -> bool {
        let code = c as u32;
        if code < 128 {
            (self.ascii_first_mask & (1u128 << code)) != 0
        } else {
            self.has_non_ascii_first
        }
    }

    fn has_any_word_folded(&self, hay: &[char]) -> bool {
        match self.mode {
            Mode::Words => {
                let mut i = 0;
                while i < hay.len() {
                    while i < hay.len() && !in_word(hay[i]) {
                        i += 1;
                    }
                    let start = i;
                    while i < hay.len() && in_word(hay[i]) {
                        i += 1;
                    }
                    if start < i && self.could_start(hay[start]) {
                        let tok = &hay[start..i];
                        if self.words.iter().any(|n| token_matches(tok, n)) {
                            return true;
                        }
                    }
                }
                false
            }
            Mode::Substring => self.words.iter().any(|n| find_subslice(hay, &n.word).is_some()),
        }
    }

    /// Whether `hay` holds every phrase, its words in order.
    fn phrases_in_folded(&self, hay: &[char]) -> bool {
        let tokens = word_tokens(hay);
        self.phrases.iter().all(|phrase| {
            tokens.len() >= phrase.len()
                && (0..=tokens.len() - phrase.len())
                    .any(|t| phrase_at_token(hay, &tokens, t, phrase).is_some())
        })
    }

    /// Whether `text` holds every word.
    #[cfg(test)]
    fn all_in(&self, text: &str) -> bool {
        self.all_in_folded(&fold(text))
    }

    /// Whether `hay`, text already `fold`ed, holds every word.
    #[must_use]
    pub fn all_in_folded(&self, hay: &[char]) -> bool {
        if self.words.is_empty() {
            return true;
        }
        match self.mode {
            Mode::Substring => self.words.iter().all(|n| find_subslice(hay, &n.word).is_some()),
            Mode::Words => self.all_words_in_folded(hay),
        }
    }

    fn all_words_in_folded(&self, hay: &[char]) -> bool {
        let mut seen = vec![false; self.words.len()];
        let mut remaining = self.words.len();
        let mut i = 0;
        while i < hay.len() {
            while i < hay.len() && !in_word(hay[i]) {
                i += 1;
            }
            let start = i;
            while i < hay.len() && in_word(hay[i]) {
                i += 1;
            }
            if start == i || !self.could_start(hay[start]) {
                continue;
            }
            let tok = &hay[start..i];
            for (idx, needle) in self.words.iter().enumerate() {
                if !seen[idx] && token_matches(tok, needle) {
                    seen[idx] = true;
                    remaining -= 1;
                    if remaining == 0 {
                        return true;
                    }
                }
            }
        }
        false
    }
}

fn token_matches(tok: &[char], needle: &Needle) -> bool {
    let n = needle.word.len();
    if needle.prefix {
        tok.len() >= n && tok[0] == needle.word[0] && tok[..n] == needle.word[..]
    } else {
        tok.len() == n && tok[0] == needle.word[0] && tok == needle.word.as_slice()
    }
}

fn word_tokens(hay: &[char]) -> Vec<(usize, usize)> {
    let mut tokens = Vec::new();
    let mut i = 0;
    while i < hay.len() {
        while i < hay.len() && !in_word(hay[i]) {
            i += 1;
        }
        let start = i;
        while i < hay.len() && in_word(hay[i]) {
            i += 1;
        }
        if start < i {
            tokens.push((start, i));
        }
    }
    tokens
}

fn phrase_at_token(
    hay: &[char],
    tokens: &[(usize, usize)],
    at: usize,
    phrase: &[Needle],
) -> Option<usize> {
    for (k, word) in phrase.iter().enumerate() {
        let (start, end) = tokens[at + k];
        if !token_matches(&hay[start..end], word) {
            return None;
        }
    }
    let last = phrase.len() - 1;
    Some(tokens[at + last].0 + phrase[last].word.len())
}

fn find_subslice(hay: &[char], needle: &[char]) -> Option<usize> {
    let (&first, rest) = needle.split_first()?;
    if needle.len() > hay.len() {
        return None;
    }
    let limit = hay.len() - needle.len();
    let mut i = 0;
    while i <= limit {
        let off = hay[i..=limit].iter().position(|&c| c == first)?;
        let at = i + off;
        if hay[at + 1..at + needle.len()] == *rest {
            return Some(at);
        }
        i = at + 1;
    }
    None
}

fn find_all_subslice(hay: &[char], needle: &[char], spans: &mut Vec<(usize, usize)>) {
    let Some((&first, rest)) = needle.split_first() else { return };
    if needle.len() > hay.len() {
        return;
    }
    let limit = hay.len() - needle.len();
    let mut i = 0;
    while i <= limit {
        let Some(off) = hay[i..=limit].iter().position(|&c| c == first) else {
            break;
        };
        let at = i + off;
        if hay[at + 1..at + needle.len()] == *rest {
            spans.push((at, at + needle.len()));
        }
        i = at + 1;
    }
}

/// Whether folded `c` is part of a word: a letter, a digit, or the voicing
/// mark of a kana, which `fold` sets apart from its letter.
fn in_word(c: char) -> bool {
    c.is_alphanumeric() || matches!(c, '\u{3099}' | '\u{309a}')
}

/// A line that shows a match, and where in it the words are.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Hit {
    /// The line, whitespace collapsed, clipped around its first word.
    pub snippet: String,
    /// (start, end) character offsets of the words in `snippet`.
    pub spans: Vec<(usize, usize)>,
}

/// The first line of `body` with one of `needles`: one its author wrote,
/// else a quoted one, a line holding every phrase before either.  None
/// when no line has one, or nothing is sought.
#[must_use]
pub fn find(body: &str, needles: &Needles) -> Option<Hit> {
    if needles.is_empty() {
        return None;
    }
    let has_phrases = !needles.phrases.is_empty();
    let top_rank: u8 = if has_phrases { 0 } else { 2 };
    let mut best: Option<(u8, &str)> = None;
    let mut hay = Vec::new();
    for raw in body.lines() {
        let is_quoted = quoted(raw);
        let floor = if has_phrases { u8::from(is_quoted) } else { 2 + u8::from(is_quoted) };
        if best.is_some_and(|(rank, _)| rank <= floor) {
            continue;
        }
        fold_collapsed(raw, &mut hay);
        if hay.is_empty() || !needles.has_any_word_folded(&hay) {
            continue;
        }
        let word_rank = 2 + u8::from(is_quoted);
        let rank = if has_phrases && needles.phrases_in_folded(&hay) {
            u8::from(is_quoted)
        } else {
            word_rank
        };
        if rank == top_rank {
            let collapsed = collapse_whitespace(raw);
            let spans = needles.spans_folded(&collapsed, &hay);
            return Some(clip(&collapsed, &spans));
        }
        if best.is_none_or(|(prev, _)| rank < prev) {
            best = Some((rank, raw));
        }
    }
    let (_, winner) = best?;
    let collapsed = collapse_whitespace(winner);
    fold_collapsed(winner, &mut hay);
    let spans = needles.spans_folded(&collapsed, &hay);
    Some(clip(&collapsed, &spans))
}

/// Fold `line` with runs of Unicode whitespace collapsed to a single ASCII `' '`
/// and leading/trailing whitespace trimmed, matching `fold(&collapse_whitespace(line))`.
fn fold_collapsed(line: &str, out: &mut Vec<char>) {
    out.clear();
    let (mut seen, mut space) = (false, false);
    if line.is_ascii() {
        for &b in line.as_bytes() {
            if b == b' ' || matches!(b, 0x09..=0x0d) {
                space = seen;
            } else {
                if space {
                    out.push(' ');
                    space = false;
                }
                seen = true;
                out.push(b.to_ascii_lowercase() as char);
            }
        }
        return;
    }
    for c in line.chars() {
        if c.is_whitespace() {
            space = seen;
        } else {
            if space {
                out.push(' ');
                space = false;
            }
            seen = true;
            fold_char(c, &mut |fc| out.push(fc));
        }
    }
}

fn collapse_whitespace(line: &str) -> String {
    let mut out = String::with_capacity(line.len());
    for word in line.split_whitespace() {
        if !out.is_empty() {
            out.push(' ');
        }
        out.push_str(word);
    }
    out
}

/// Whether `line` quotes another message.
#[must_use]
pub fn quoted(line: &str) -> bool {
    let line = line.trim_start();
    line.starts_with('>') || line.starts_with('|')
}

/// `line` cut to `SNIPPET_CHARS` around its first span, `…` where cut.
fn clip(line: &str, spans: &[(usize, usize)]) -> Hit {
    let chars: Vec<char> = line.chars().collect();
    if chars.len() <= SNIPPET_CHARS {
        return Hit { snippet: line.to_owned(), spans: spans.to_vec() };
    }
    let lead = SNIPPET_CHARS / 4;
    let mut start = spans[0].0.saturating_sub(lead).min(chars.len() - SNIPPET_CHARS);
    // Start at a word.
    while start > 0 && start < spans[0].0 && !chars[start - 1].is_whitespace() {
        start += 1;
    }
    let end = (start + SNIPPET_CHARS).min(chars.len());
    let pre = usize::from(start > 0);
    let mut snippet: String = if start > 0 { "…".into() } else { String::new() };
    snippet.extend(&chars[start..end]);
    if end < chars.len() {
        snippet.push('…');
    }
    let spans = spans
        .iter()
        .filter(|(s, e)| *s < end && *e > start)
        .map(|(s, e)| (s.max(&start) - start + pre, e.min(&end) - start + pre))
        .collect();
    Hit { snippet, spans }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn whole_words_and_prefixes_fold_case_and_accents() {
        let words = Needles::new(&["emacs", "caf*"], Mode::Words);
        assert_eq!(words.spans("Emacs and xemacs at the Café"), [(0, 5), (24, 27)]);
        let bug = Needles::new(&["bug#123"], Mode::Words);
        assert_eq!(bug.spans("see bug 123 and bug#1234"), [(4, 11), (16, 19)]);
        let kana = Needles::new(&["か"], Mode::Words);
        assert_eq!(kana.spans("が か"), [(2, 3)], "a voiced kana is another letter");
        let handakuten = Needles::new(&["は"], Mode::Words);
        assert_eq!(handakuten.spans("ぱ は"), [(2, 3)], "semi-voiced kana stays distinct");
    }

    #[test]
    fn substrings_match_inside_words() {
        let typed = Needles::new(&["mac"], Mode::Substring);
        assert_eq!(typed.spans("Emacs"), [(1, 4)]);
        assert!(typed.all_in("xemacs"));
        assert!(!Needles::new(&["mac", "vim"], Mode::Substring).all_in("emacs"));
    }

    #[test]
    fn own_lines_come_before_quotes() {
        let needles = Needles::new(&["dash"], Mode::Words);
        let body = "Ann wrote:\n> use dash here\n\nI   would not use dash.\n";
        let hit = find(body, &needles).unwrap();
        assert_eq!(hit.snippet, "I would not use dash.");
        assert_eq!(hit.spans, [(16, 20)]);
        assert_eq!(find("> only dash quoted", &needles).unwrap().snippet, "> only dash quoted");
        assert_eq!(find("nothing here", &needles), None);
    }

    #[test]
    fn a_phrase_prefers_the_line_with_its_words_in_order() {
        let needles = Needles::new(&["release date"], Mode::Words);
        let body = "The release is near.\nWe set the release date today.\n";
        let hit = find(body, &needles).unwrap();
        assert_eq!(hit.snippet, "We set the release date today.");
        assert_eq!(hit.spans, [(11, 23)], "the phrase marked whole");
        assert_eq!(find("Release notes only.", &needles).unwrap().snippet, "Release notes only.", "words alone, failing that");
        let hyphen = Needles::new(&["follow-up"], Mode::Words);
        assert_eq!(find("Follow the thread.\nA follow-up came.", &hyphen).unwrap().snippet, "A follow-up came.");
    }

    #[test]
    fn priority_orders_own_phrase_quoted_phrase_own_word_quoted_word() {
        let needles = Needles::new(&["release date"], Mode::Words);
        // Quoted phrase beats own word.
        let body = "> just release\nOwn release only.\n> Quoted release date!\n";
        assert_eq!(find(body, &needles).unwrap().snippet, "> Quoted release date!");
        // Own phrase beats quoted phrase even when quoted phrase appears first.
        let body2 = "> Quoted release date!\nOwn release only.\nOwn release date here.\n";
        assert_eq!(find(body2, &needles).unwrap().snippet, "Own release date here.");
        // First match within the same tier wins (both quoted and own phrase).
        let body3 = "> Quoted first release date\n> Quoted second release date\n";
        assert_eq!(find(body3, &needles).unwrap().snippet, "> Quoted first release date");
        let body4 = "Own first release date\nOwn second release date\n";
        assert_eq!(find(body4, &needles).unwrap().snippet, "Own first release date");
        // Substring with whitespace matches across collapsed tabs/spaces.
        let sub = Needles::new(&["foo bar"], Mode::Substring);
        assert_eq!(find("  foo\t  bar  ", &sub).unwrap().spans, [(0, 7)]);
    }

    #[test]
    fn phrase_with_trailing_prefix_marks_only_prefix_length() {
        let needles = Needles::new(&["release dat*"], Mode::Words);
        let hit = find("Check release dates soon.", &needles).unwrap();
        assert_eq!(hit.spans, [(6, 17)], "'release dat' inside 'release dates'");
    }

    #[test]
    fn fold_collapsed_matches_collapse_then_fold_across_edge_cases() {
        let mut buf = Vec::new();
        for sample in [
            "",
            "   \t\x0b\x0c  ",
            "  Hello\t\tWORLD\x0bnext ",
            "\u{301}  foo \u{301}  bar\u{00a0}baz",
            "Ο Αντω\u{301}νη\u{301}ς\tが\nぱ",
        ] {
            let expected = fold(&collapse_whitespace(sample));
            fold_collapsed(sample, &mut buf);
            assert_eq!(buf, expected, "{sample:?}");
        }
    }

    #[test]
    fn long_lines_clip_around_the_hit() {
        let line = format!("{} needle {}", "word ".repeat(60), "tail ".repeat(60));
        let hit = find(&line, &Needles::new(&["needle"], Mode::Words)).unwrap();
        assert!(hit.snippet.starts_with('…') && hit.snippet.ends_with('…'));
        let (s, e) = hit.spans[0];
        let chars: Vec<char> = hit.snippet.chars().collect();
        assert_eq!(chars[s..e].iter().collect::<String>(), "needle");
        assert!(chars.len() <= SNIPPET_CHARS + 2);
        let whole = find(&"a".repeat(300), &Needles::new(&["a"], Mode::Substring)).unwrap();
        assert_eq!(whole.spans, [(0, SNIPPET_CHARS)], "a mark longer than the snippet is cut");
    }

    /// Offsets are those of the text as it is, whichever way its accents
    /// are written; a mark covers the accents of its last letter.
    #[test]
    fn decomposed_accents_are_found_and_marked_whole() {
        let line = "Ο Αντω\u{301}νη\u{301}ς, Αντώνης"; // 11 characters to the comma
        for typed in ["αντωνης", "Αντώνης", "ΑΝΤΩ\u{301}ΝΗΣ"] {
            assert_eq!(Needles::new(&[typed], Mode::Words).spans(line), [(2, 11), (13, 20)], "{typed}");
        }
        assert_eq!(Needles::new(&["αντω"], Mode::Substring).spans(line), [(2, 7), (13, 17)]);
        assert_eq!(Needles::new(&["αντωνης αντωνης"], Mode::Words).spans(line), [(2, 20)], "a phrase");
    }

    #[test]
    fn large_body_single_pass_finds_tail_hit_accurately() {
        let mut body = String::with_capacity(200_000);
        body.push_str("> quoted fallback release date\n");
        for _ in 0..4_000 {
            body.push_str("ordinary filler line without any matching terms here\n");
        }
        body.push_str("final own line with release date inside\n");
        let needles = Needles::new(&["release date"], Mode::Words);
        let hit = find(&body, &needles).unwrap();
        assert_eq!(hit.snippet, "final own line with release date inside");
        assert_eq!(hit.spans, [(20, 32)]);
        assert!(Needles::new(&["final", "inside"], Mode::Words).all_in(&hit.snippet));
    }
}
