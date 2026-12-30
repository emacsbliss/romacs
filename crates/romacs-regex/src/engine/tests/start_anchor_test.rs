//! A pattern whose every alternative begins with `^` searches line starts
//! only, and one that begins with `` \` `` the start of the text.

use crate::EmacsStr;
use crate::engine::pattern::{CompiledPattern, MatchRegisters, regex_compile, regex_compile_lisp};
use crate::engine::run::Stop;
use crate::engine::search::STARTS;
use crate::engine::search::starts::StartAnchor;
use crate::standard::Standard;
use crate::test_utils::{attempts, every_start, find, find_within, re_search};

fn anchor_of(pattern: &str) -> StartAnchor {
    regex_compile(pattern, false).expect("pattern compiles").program.anchor
}

#[test]
fn start_anchor_sees_through_alternations_groups_and_jumps() {
    for (pattern, expected) in [
        ("^a", StartAnchor::Line),
        ("\\(?:^a\\|^b\\)c", StartAnchor::Line),
        ("\\(^a\\|^b\\)", StartAnchor::Line),
        (
            "\\(?:^[ \t]*[-+]\\|^[ \t]+[*]\\)[ \t]+\\(.*?[ \t]+::\\)",
            StartAnchor::Line,
        ),
        ("\\(?:\\(?:^a\\)\\|\\(^b\\|^c\\)\\)", StartAnchor::Line),
        ("\\(?:\\`a\\|^b\\)", StartAnchor::Line),
        ("\\(?:^a?\\)+b", StartAnchor::Line),
        ("\\`a\\|\\`b", StartAnchor::Text),
        ("\\(?:\\`a\\|\\(\\`b\\)\\)", StartAnchor::Text),
        // Some path consumes, succeeds or tests something else first.
        ("\\(?:^a\\|b\\)", StartAnchor::None),
        ("\\(?:^a\\)?b", StartAnchor::None),
        ("\\(?:^a\\)*b", StartAnchor::None),
        ("\\(?:^a\\)*?b", StartAnchor::None),
        ("\\(?:^\\|x\\)", StartAnchor::None),
        ("\\(?:^a\\|\\)", StartAnchor::None),
        ("\\(?:^a\\|$\\)", StartAnchor::None),
        ("\\(?:^a\\|\\=b\\)", StartAnchor::None),
        ("\\(?:^a\\|\\bb\\)", StartAnchor::None),
        ("a^", StartAnchor::None),
        ("", StartAnchor::None),
    ] {
        assert_eq!(anchor_of(pattern), expected, "{pattern:?}");
    }
}

/// A search tries only line starts, in either direction.
#[test]
fn an_anchored_search_tries_line_starts_only() {
    let text = b"  - item\n  plain line\n * star\n- first\n+ plus\n  + deep, y, q and z\n";
    let size = text.len().cast_signed();
    let line_starts = 1 + memchr::memchr_iter(b'\n', text).count() as u64;
    for pattern in ["^zzz", "\\(?:^ +\\*\\|^-\\) \\(q+\\)", "\\(^zzz\\|^yyy\\)"] {
        let compiled = regex_compile(pattern, false).expect("pattern compiles");
        for (start, range) in [(0, size), (text.len(), -size)] {
            let (found, tried) = attempts(|| re_search(&compiled, text, start, range, &Standard, 0));
            assert_eq!(found, None);
            assert_eq!(tried, line_starts, "{pattern:?} from {start}");
        }
    }
    let compiled = regex_compile("\\`zzz", false).expect("pattern compiles");
    for (start, range, tries) in [(0, size, 1), (1, size - 1, 0), (text.len(), -size, 1), (text.len(), 1 - size, 0)] {
        let (_, tried) = attempts(|| re_search(&compiled, text, start, range, &Standard, 0));
        assert_eq!(tried, tries, "from {start} over {range}");
    }
}

/// Random `\(?:^A\|^B\)C` shapes over texts with newlines: the search
/// equals the exhaustive oracle, forward and backward, at every start.
#[test]
fn alternation_anchor_fuzz_agrees_with_the_exhaustive_oracle() {
    let syntax = Standard;
    let mut rng = crate::test_utils::Rng(0x0a17_c0de);
    let atoms = [
        "a",
        "b",
        " ",
        "[ \t]*",
        "[-+]",
        "\\w+",
        ".",
        "\\(a\\|b\\)",
        "x?",
        "",
    ];
    let mut anchored = 0;
    for _ in 0..600 {
        let arms = 1 + rng.below(3);
        let mut pattern = String::from("\\(?:");
        for arm in 0..arms {
            if arm > 0 {
                pattern.push_str("\\|");
            }
            pattern.push_str(if rng.below(8) == 0 { "\\`" } else { "^" });
            for _ in 0..rng.below(3) {
                pattern.push_str(atoms[rng.below(atoms.len())]);
            }
        }
        pattern.push_str("\\)");
        for _ in 0..rng.below(3) {
            pattern.push_str(atoms[rng.below(atoms.len())]);
        }
        let Ok(compiled) = regex_compile(&pattern, false) else {
            continue;
        };
        if compiled.program.anchor != StartAnchor::None {
            anchored += 1;
        }
        let text: Vec<u8> = (0..rng.below(30))
            .map(|_| b"ab \t-+\n\nx"[rng.below(9)])
            .collect();
        for start in 0..=text.len() {
            for range in [(text.len() - start).cast_signed(), -start.cast_signed()] {
                let got = re_search(&compiled, &text, start, range, &syntax, start);
                let want = every_start(|| {
                    re_search(&compiled, &text, start, range, &syntax, start)
                });
                let norm = |r: &Option<(usize, MatchRegisters)>| {
                    r.as_ref()
                        .map(|(at, regs)| (*at, regs.start.to_vec(), regs.end.to_vec()))
                };
                assert_eq!(
                    norm(&got),
                    norm(&want),
                    "{pattern:?} in {:?} from {start} range {range}",
                    String::from_utf8_lossy(&text)
                );
            }
        }
    }
    assert!(
        anchored > 300,
        "the generator must produce anchored patterns: {anchored}"
    );
}

fn check_prefilter_vs_every(pat: &CompiledPattern, text: &[u8], stops: &[usize], label: &str) {
    for &stop in stops {
        let starts = [0, 1, 10, stop / 2, stop.saturating_sub(12), stop.saturating_sub(1), stop];
        for more in [false, true] {
            for &start in &starts {
                for &limit in &[0, 1, start, stop] {
                    let range = limit.cast_signed() - start.cast_signed();
                    let got = find_within(pat, text, start, range, (stop, more), &Standard, start);
                    let want = every_start(|| find_within(pat, text, start, range, (stop, more), &Standard, start));
                    // Backward at `start == stop` with `more`: `every_backward` conservatively
                    // yields `Stop::More(stop)` even when `stop` is not a line start, whereas
                    // `lines_backward` proves `stop` cannot match and continues from `stop - 1`.
                    if more && limit < start && start == stop && stop > 0 && text[stop - 1] != b'\n' {
                        let next_range = limit.cast_signed() - (stop - 1).cast_signed();
                        let resolved = every_start(|| find_within(pat, text, stop - 1, next_range, (stop, more), &Standard, start));
                        assert_eq!(got, resolved, "{label} resolved bwd start={start} limit={limit} stop={stop}");
                    } else {
                        assert_eq!(got, want, "{label} start={start} limit={limit} stop={stop} more={more}");
                    }
                }
            }
        }
    }
}

/// Forward and backward line-anchored literal prefilters agree with the
/// unprefiltered oracle across pos 0, empty lines, overlapping literals,
/// multi-arm alternations, nullable/case-fold fallbacks, and encodings.
#[test]
fn line_anchor_literal_prefilter_matches_every_start_across_edge_cases() {
    let pad = "ordinary filler line with * stars and (defun mid-line) and #+TITLE:\n".repeat(6);
    let texts = [
        format!("#+TITLE: zero\n{pad}\n\n\nfoo\nbar\n(defun end () nil)\n*** heading\n"),
        format!("(defun zero () t)\n{pad}#+TITLE: late\n\n\nx\nfoo\nfoobar\néfoo\n→ arrow\n"),
        format!("\n\n\nx\n{pad}head\nbody\nac\nbc\na\nb\n"),
    ];
    let patterns = [
        "^#\\+TITLE:", "^(defun ", "^\\*+ ", "^a", "^\n", "^\n$", "^\nfoo", "^\n+x",
        "\\(?:^foo\\|^bar\\)", "\\(?:^foo\\|^foobar\\)", "\\(?:^a\nb\\|^b\\)",
        "\\(?:\\`head\\|^body\\)", "\\(?:^a\\|^b\\)c", "^", "^a*", "^a?", "^\\sw+",
        "^éfoo", "^→ ",
    ];
    for text in &texts {
        let bytes = text.as_bytes();
        let stops = [bytes.len(), bytes.len() - 5, bytes.len() - 18, 12];
        for src in patterns {
            for fold in [false, true] {
                for target_mb in [true, false] {
                    let mut pat = regex_compile(src, fold).unwrap();
                    pat.set_target_multibyte(target_mb);
                    check_prefilter_vs_every(&pat, bytes, &stops, &format!("{src:?} fold={fold} mb={target_mb}"));
                }
            }
        }
    }
}

/// Unibyte line-anchored non-ASCII patterns agree on both unibyte and
/// multibyte target texts, including raw bytes (`\xc1\xa9` for `0xe9`).
#[test]
fn line_anchor_literal_prefilter_handles_unibyte_patterns() {
    let mut text = b"\xe9x at zero\n".to_vec();
    text.extend(std::iter::repeat_n(b'z', 320));
    text.extend_from_slice(b"\n\xc3\xa9x\n\xe9x tail\n");
    let stops = [text.len(), text.len() - 4];
    for target_mb in [false, true] {
        let mut pat = regex_compile_lisp(&EmacsStr::unibyte(b"^\xe9x"), false).unwrap();
        pat.set_target_multibyte(target_mb);
        check_prefilter_vs_every(&pat, &text, &stops, &format!("unibyte mb={target_mb}"));
    }

    // Raw byte 0xe9 is encoded as 0xc1 0xa9 in multibyte buffers; literal
    // prefilters must stay disabled when pattern/target representations differ.
    let mut raw_mb = vec![b'z'; 300];
    raw_mb.extend_from_slice(b"\n\xc1\xa9x");
    let mut pat = regex_compile_lisp(&EmacsStr::unibyte(b"^\xe9x"), false).unwrap();
    pat.set_target_multibyte(true);
    let len = raw_mb.len().cast_signed();
    assert_eq!(find(&pat, &raw_mb, 0, len, &Standard, 0, false).unwrap().map(|(p, r)| (p, r.end[0])), Some((301, 304)));
    assert_eq!(find(&pat, &raw_mb, raw_mb.len(), -len, &Standard, 0, false).unwrap().map(|(p, r)| (p, r.end[0])), Some((301, 304)));
}

/// Backward line-anchored prefilter with `width >= 3` preserves overlapping
/// matches when the rightmost hit fails a trailing anchor.
#[test]
fn line_anchor_backward_wider_needle_keeps_overlapping_match() {
    let mut text = vec![b'z'; 300];
    text.extend_from_slice(b"\n\n\n\nx");
    let pat = regex_compile("^\n\n$", false).unwrap();
    let len = text.len().cast_signed();
    let got = find(&pat, &text, text.len(), -len, &Standard, 0, false).unwrap();
    let want = every_start(|| find(&pat, &text, text.len(), -len, &Standard, 0, false).unwrap());
    assert_eq!(got.as_ref().map(|(p, r)| (*p, r.end[0])), Some((301, 303)));
    assert_eq!(got, want);
}

/// Incomplete chunks (`more = true`) and `STARTS` stretch boundaries never let
/// a shorter alternative outrank an earlier cut prefix or miss a match.
#[test]
fn line_anchor_literal_prefilter_respects_chunk_horizons_and_stretch_boundaries() {
    let pad = "plain line without match\n".repeat(16);
    // Earlier longer alternative cut by horizon vs later shorter alternative inside chunk.
    let pat = regex_compile("\\(?:^ab\ncdefgh\\|^cd\\)", false).unwrap();
    let text = format!("{pad}ab\ncde");
    let bytes = text.as_bytes();
    let got = find_within(&pat, bytes, 0, bytes.len().cast_signed(), (bytes.len(), true), &Standard, 0);
    assert_eq!(got, Err(Stop::More(pad.len())));
    assert_eq!(got, every_start(|| find_within(&pat, bytes, 0, bytes.len().cast_signed(), (bytes.len(), true), &Standard, 0)));

    // Backward horizon: `start + prefix_len > stop` falls back to `lines_backward`.
    let single = regex_compile("^abcdefgh", false).unwrap();
    let back_text = format!("{pad}abcde");
    let back_slice = back_text.as_bytes();
    let back_start = pad.len();
    let back_got = find_within(&single, back_slice, back_start, -back_start.cast_signed(), (back_slice.len(), true), &Standard, 0);
    assert_eq!(back_got, Err(Stop::More(back_start)));
    assert_eq!(back_got, every_start(|| find_within(&single, back_slice, back_start, -back_start.cast_signed(), (back_slice.len(), true), &Standard, 0)));

    // Stretch boundary: newline right before or at STARTS.
    let stretch_pat = regex_compile("^abcdefgh", false).unwrap();
    for at in [STARTS - 1, STARTS, STARTS + 1] {
        let mut s = vec![b'z'; at - 1];
        s.push(b'\n');
        s.extend_from_slice(b"abcdefgh");
        s.extend(std::iter::repeat_n(b'z', 64));
        for (start, range) in [(0, s.len().cast_signed()), (s.len(), -s.len().cast_signed())] {
            let found = find(&stretch_pat, &s, start, range, &Standard, 0, false).unwrap();
            assert_eq!(found.map(|(p, _)| p), Some(at), "at={at} start={start}");
        }
    }
}

/// On spans above `LITERAL_SCAN_SPAN`, line-anchored literal prefilters skip
/// non-matching lines in both directions.
#[test]
fn line_anchor_literal_prefilter_skips_non_matching_lines() {
    let mut text = "ordinary line with * and (defun ) mid-line\n".repeat(40);
    text.push_str("#+TITLE: ok\n(defun f () nil)\n*** head\nbar hit\n");
    let bytes = text.as_bytes();
    let size = bytes.len().cast_signed();
    for src in ["^#\\+TITLE:", "^(defun ", "^\\*+ ", "\\(?:^foo\\|^bar\\)"] {
        let pat = regex_compile(src, false).unwrap();
        let (found, tried) = attempts(|| re_search(&pat, bytes, 0, size, &Standard, 0));
        assert!(found.is_some(), "{src} forward");
        assert!(tried <= 2, "{src} forward tried {tried} starts on 44 lines");
    }
    for src in ["^#\\+TITLE:", "^(defun ", "^\\*+ "] {
        let pat = regex_compile(src, false).unwrap();
        let (found, tried) = attempts(|| re_search(&pat, bytes, bytes.len(), -size, &Standard, 0));
        assert!(found.is_some(), "{src} backward");
        assert!(tried <= 2, "{src} backward tried {tried} starts on 44 lines");
    }
}
