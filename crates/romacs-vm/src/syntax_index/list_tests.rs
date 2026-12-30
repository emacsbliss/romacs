//! Unbounded forward list scans through the index against the plain scanner.
use super::*;
use super::parse_tests::Propertied;
use crate::syntax_scan::tests::{Plain, Rng, random_table, random_text, ALPHABET};
use std::collections::BTreeMap;

/// `scan-sexps` from FROM over COUNT sexps, through INDEX.
fn lists<T: Text>(index: &mut SyntaxIndex, scanner: &mut Scanner<'_, T>, chars: usize, context: Context,
                  (from, count): (i64, i64)) -> R<Option<i64>> {
    index.scan_lists(scanner, chars, context, None, (from, count, 0), true).map_err(|stopped| stopped.halt)
}

fn dialect(byte: u8) -> i32 {
    match byte {
        b'(' | b'[' | b'{' => scan::SOPEN,
        b')' | b']' | b'}' => scan::SCLOSE,
        b'"' => scan::SSTRING,
        b'\\' => scan::SESCAPE,
        b'\'' => scan::SQUOTE | (1 << 20),
        b'$' => scan::SMATH,
        b'/' => scan::SPUNCT | (1 << 16) | (1 << 19),
        b'*' => scan::SPUNCT | (1 << 17) | (1 << 18),
        b'_' => scan::SSYMBOL | (1 << 16),
        b' ' | b'\n' => scan::SWHITESPACE,
        _ => scan::SWORD,
    }
}

#[test]
fn a_warm_list_scan_reads_only_edited_and_end_leaves() {
    let reads = std::cell::Cell::new(0);
    let table = |c| {
        reads.set(reads.get() + 1);
        dialect(c)
    };
    let mut text = Plain { text: b"(ab [cd] ef)\n".repeat(9000), table };
    let mut index = SyntaxIndex::default();
    let context = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
    let ppss = BTreeMap::new();
    let scan = |index: &mut SyntaxIndex, text: &Plain<_>| {
        let options = scan::Options::default();
        let mut scanner = Scanner { text, begv: text.pos(1), zv: text.pos(i64::MAX), options, ppss: &ppss, defun_start: None, modiff: 0 };
        lists(index, &mut scanner, text.text.len(), context.clone(), (1, i64::MAX))
    };
    assert_eq!(scan(&mut index, &text), Ok(None));
    text.text.insert(99, b'x');
    index.edit(99, 99, 1);
    reads.set(0);
    assert_eq!(scan(&mut index, &text), Ok(None));
    assert!(reads.get() <= 8 * LEAF, "{} syntax reads after one local edit", reads.get());
}

#[test]
fn indexed_list_spans_match_plain_scans_before_and_after_edits() {
    let mut rng = Rng(0x0e22_1ca1);
    let ppss = BTreeMap::new();
    let mut served = 0;
    let chunks: &[&[u8]] = &[b"(a [b] {c}) ", b"/*)*/ ", b"$$a$$ ", b"\"a\\\"b\"", b"'x ", b"a_* / ) */ "];
    for ignore_comments in [false, true] {
        for seed in 0..160 {
            let mut text = Plain { text: vec![], table: dialect as fn(u8) -> i32 };
            for _ in 0..36 {
                text.text.extend_from_slice(chunks[rng.below(if seed % 4 == 0 { 6 } else { 5 })]);
            }
            let mut index = SyntaxIndex { leaf: 9 + rng.below(24), ..SyntaxIndex::default() };
            let options = scan::Options { ignore_comments, comment_end_can_be_escaped: seed % 2 == 0, ..scan::Options::default() };
            let context = Context { table: 0, writes: 0, escaped_ends: options.comment_end_can_be_escaped, properties: false, ..Context::default() };
            for edit in 0..4 {
                if edit > 0 {
                    let at = rng.below(text.text.len());
                    let byte = b" a(]\\"[rng.below(5)];
                    text.text.insert(at, byte);
                    index.edit(at, at, 1);
                }
                let end = text.pos(i64::MAX);
                let from = if edit == 0 { 1 } else { position(rng.below(text.text.len() / 2)) };
                let mut scanner = Scanner { text: &text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
                let expected = scanner.scan_lists(from, end.char, 0, true).map_err(|stopped| stopped.halt);
                for _ in 0..2 {
                    let actual = lists(&mut index, &mut scanner, text.text.len(), context.clone(), (from, end.char));
                    assert_eq!(actual, expected, "seed {seed}, edit {edit}, from {from}, text {:?}", String::from_utf8_lossy(&text.text));
                    served += 1;
                }
            }
        }
    }
    assert!(served >= 600, "only {served} list scans used the index");
}

#[test]
fn randomized_list_scans_match_the_plain_scanner() {
    randomized_lists(0x8e6a_11c9_a97f_8b3d, 400);
}

#[test]
#[ignore = "larger syntax-index differential run"]
fn randomized_list_scans_extended() {
    randomized_lists(0x01e7_1064_f5a8_ab2b, 4000);
}

fn list_options(case: usize) -> scan::Options {
    scan::Options {
        ignore_comments: case.is_multiple_of(2),
        comment_end_can_be_escaped: case % 4 < 2,
        multibyte_syntax_as_symbol: case % 8 < 4,
        propertize_done: Some(i64::MAX),
        ..scan::Options::default()
    }
}

fn randomized_lists(seed: u64, cases: usize) {
    let mut rng = Rng(seed);
    let mut served = 0;
    let mut errors = 0;
    let mut calls = 0;
    for case in 0..cases {
        let options = list_options(case);
        let mut context = Context { table: 1, writes: 0, escaped_ends: options.comment_end_can_be_escaped, properties: true, ..Context::default() };
        let mut index = SyntaxIndex { leaf: 1 + rng.below(16), ..SyntaxIndex::default() };
        let mut table = random_table(&mut rng);
        let len = 64 + rng.below(192);
        let mut bytes = random_text(&mut rng, len);
        let mut properties = vec![None; len];
        for round in 0..10 {
            if round > 0 {
                edit_list_text(&mut rng, &mut index, &mut bytes, &mut properties, &table, options.multibyte_syntax_as_symbol);
                if rng.chance(15) {
                    table = random_table(&mut rng);
                    context.writes += 1;
                }
            }
            let plain = Plain { text: bytes.clone(), table: |c| table.get(usize::from(c)).copied().unwrap_or(scan::SCLOSE) };
            let text = Propertied { plain: &plain, properties: &properties };
            let (begv, end) = list_bounds(&mut rng, bytes.len());
            let ppss = BTreeMap::new();
            let mut scanner = Scanner { text: &text, begv: text.pos(begv), zv: text.pos(end), options, ppss: &ppss, defun_start: None, modiff: 0 };
            let accessible = usize::try_from(end - begv).unwrap();
            let random_from = begv + i64::try_from(rng.below(accessible + 1)).unwrap();
            for from in [0, begv, random_from] {
                let count = end - from.clamp(begv, end) + 1 + i64::try_from(rng.below(3)).unwrap();
                let expected = scanner.scan_lists(from, count, 0, true).map_err(|stopped| stopped.halt);
                let actual = lists(&mut index, &mut scanner, bytes.len(), context.clone(), (from, count));
                assert_eq!(actual, expected,
                           "seed {seed:#x}, case {case}, round {round}, leaf {}, bounds {begv}..{end}, from {from}, count {count}",
                           index.leaf);
                errors += usize::from(actual.is_err());
                calls += 1;
            }
        }
        served += index.stats.list_served;
    }
    println!("list index served {served}/{calls} scans ({errors} scan errors)");
    // A call folds only what an earlier one read and recorded: of each
    // round's three calls, the first from BEGV reads cold.
    assert!(served * 3 > calls && errors > 0, "served {served}/{calls}, errors {errors}");
}

fn list_bounds(rng: &mut Rng, len: usize) -> (i64, i64) {
    if rng.chance(35) {
        let start = rng.below(len + 1);
        (position(start), position(start + rng.below(len - start + 1)))
    } else {
        (1, position(len))
    }
}

fn edit_list_text(rng: &mut Rng, index: &mut SyntaxIndex, bytes: &mut Vec<u8>, properties: &mut Vec<Option<i32>>,
                  table: &[i32; 128], multibyte_symbol: bool) {
    if rng.chance(80) {
        let start = rng.below(bytes.len() + 1);
        let end = (start + rng.below(6)).min(bytes.len());
        let len = rng.below(6);
        let mut inserted = random_text(rng, len);
        if multibyte_symbol && rng.chance(35) {
            inserted.push(0xe9);
        }
        index.edit(start, end, inserted.len());
        properties.splice(start..end, std::iter::repeat_n(None, inserted.len()));
        bytes.splice(start..end, inserted);
    }
    if rng.chance(40) && !bytes.is_empty() {
        let start = rng.below(bytes.len());
        let end = (start + 1 + rng.below(8)).min(bytes.len());
        let syntax = rng.chance(70).then(|| table[usize::from(ALPHABET[rng.below(ALPHABET.len())])]);
        properties[start..end].fill(syntax);
        index.touch(start, end);
    }
}

#[test]
fn a_warm_backward_list_scan_reads_only_edited_and_end_leaves() {
    let reads = std::cell::Cell::new(0);
    let table = |c| {
        reads.set(reads.get() + 1);
        match c {
            b';' => scan::SCOMMENT,
            b'\n' => scan::SENDCOMMENT,
            _ => dialect(c),
        }
    };
    let mut body = b"(\n".to_vec();
    for _ in 0..4000 {
        body.extend_from_slice(b"  (ab [cd] \"(\" ef) ; note )\n");
    }
    body.push(b')');
    let mut text = Plain { text: body, table };
    let mut index = SyntaxIndex::default();
    let context = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
    let ppss = BTreeMap::new();
    let run = |index: &mut SyntaxIndex, text: &Plain<_>| {
        let options = scan::Options { ignore_comments: true, ..scan::Options::default() };
        let end = text.pos(i64::MAX);
        let mut scanner = Scanner { text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
        index.scan_lists(&mut scanner, text.text.len(), context.clone(), None, (end.char, -1, 0), false).map_err(|s| s.halt)
    };
    assert_eq!(run(&mut index, &text), Ok(Some(1)));
    assert_eq!(run(&mut index, &text), Ok(Some(1)));
    let skipped_before = index.stats.skipped;
    let folds_before = index.stats.folds[0] + index.stats.folds[1];
    reads.set(0);
    assert_eq!(run(&mut index, &text), Ok(Some(1)));
    assert!(index.stats.skipped - skipped_before >= 108_000, "warm backward scan folded {} chars", index.stats.skipped - skipped_before);
    let warm_folds = (index.stats.folds[0] + index.stats.folds[1]) - folds_before;
    assert!(warm_folds <= 25, "expected O(log N) inner-node folds, got {warm_folds}");
    assert!(reads.get() <= 8 * LEAF, "{} syntax reads on warm backward scan", reads.get());
    let mid = text.text.len() / 2;
    text.text.insert(mid, b' ');
    index.edit(mid, mid, 1);
    reads.set(0);
    assert_eq!(run(&mut index, &text), Ok(Some(1)));
    assert!(reads.get() <= 12 * LEAF, "{} syntax reads after one local edit", reads.get());
}

#[test]
fn randomized_backward_list_scans_match_the_plain_scanner() {
    let mut rng = Rng(0xbacd_7a57_4219_e001);
    let (mut served, mut errors, mut calls) = (0u64, 0usize, 0usize);
    for case in 0..240 {
        let options = scan::Options {
            ignore_comments: case % 2 == 0,
            comment_end_can_be_escaped: case % 4 < 2,
            multibyte_syntax_as_symbol: case % 8 < 4,
            comment_start: scan::CommentOrigin::from_flags(case % 3 == 0, false),
            propertize_done: Some(i64::MAX),
            ..scan::Options::default()
        };
        let mut context = Context { table: 1, writes: 0, escaped_ends: options.comment_end_can_be_escaped, properties: true, ..Context::default() };
        let leaf = if case % 3 == 0 { 64 + rng.below(32) } else { 4 + rng.below(16) };
        let mut index = SyntaxIndex { leaf, ..SyntaxIndex::default() };
        let mut table = random_table(&mut rng);
        if case % 3 == 0 {
            table[usize::from(b';')] = scan::SCOMMENT;
            table[usize::from(b'\n')] = scan::SENDCOMMENT;
        }
        let len = if case % 3 == 0 { 320 + rng.below(200) } else { 64 + rng.below(192) };
        let mut bytes = random_text(&mut rng, len);
        let mut properties = vec![None; len];
        for round in 0..8 {
            if round > 0 {
                edit_list_text(&mut rng, &mut index, &mut bytes, &mut properties, &table, options.multibyte_syntax_as_symbol);
                if rng.chance(15) { table = random_table(&mut rng); context.writes += 1; }
            }
            let plain = Plain { text: bytes.clone(), table: |c| table.get(usize::from(c)).copied().unwrap_or(scan::SCLOSE) };
            let text = Propertied { plain: &plain, properties: &properties };
            let (begv, end) = list_bounds(&mut rng, bytes.len());
            let ppss = BTreeMap::new();
            let mut scanner = Scanner { text: &text, begv: text.pos(begv), zv: text.pos(end), options, ppss: &ppss, defun_start: None, modiff: 0 };
            let sexpflag = round % 2 == 0;
            let depth = match round % 4 { 1 => 1, 2 => -1, _ => 0 };
            for count in [-1, -3, -(end - begv + 2)] {
                let expected = scanner.scan_lists(end, count, depth, sexpflag).map_err(|s| s.halt);
                let actual = index.scan_lists(&mut scanner, bytes.len(), context.clone(), None, (end, count, depth), sexpflag)
                    .map_err(|s| s.halt);
                assert_eq!(actual, expected, "case {case} round {round} leaf {leaf} bounds {begv}..{end} count {count} depth {depth} sexp {sexpflag}");
                errors += usize::from(actual.is_err());
                calls += 1;
            }
        }
        served += index.stats.list_served;
    }
    assert!(served > 100 && errors > 0, "backward served {served}/{calls}, errors {errors}");
}

#[test]
fn short_backward_scan_in_large_raw_buffer_materializes_bounded_leaves() {
    let mut body = vec![b' '; 200_000];
    body.extend_from_slice(b"(abc)");
    let reads = std::cell::Cell::new(0usize);
    let table = |c| {
        reads.set(reads.get() + 1);
        dialect(c)
    };
    let text = Plain { text: body, table };
    let mut index = SyntaxIndex::default();
    let context = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
    let options = scan::Options::default();
    let ppss = BTreeMap::new();
    let end = text.pos(i64::MAX);
    let mut scanner = Scanner { text: &text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
    let found = index.scan_lists(&mut scanner, text.text.len(), context, None, (end.char, -1, 0), false).map_err(|s| s.halt);
    assert_eq!(found, Ok(Some(200_001)));
    let leaves = index.leaves();
    assert!(leaves <= 24, "short backward scan materialized {leaves} leaves on a 200KB raw buffer");
    assert!(reads.get() <= 4 * LEAF, "short backward scan read {} chars on a 200KB raw buffer", reads.get());
}

#[test]
fn backward_summary_invalidates_after_mutating_syntax_property_cons() {
    let mut vm = crate::Vm::new();
    vm.install_lisp_prelude().unwrap();
    for gc in ["nil", "(garbage-collect)"] {
        let src = format!(
            "(with-temp-buffer
               (insert \"(\" (make-string 12000 ?\\s) \")\")
               (set (make-local-variable 'parse-sexp-lookup-properties) t)
               (set (make-local-variable 'syntax-propertize--done) most-positive-fixnum)
               (let ((x (cons 0 nil)))
                 (put-text-property 5000 5001 'syntax-table x)
                 (let ((r1 (scan-lists (point-max) -1 0))
                       (r2 (scan-lists (point-max) -1 0)))
                   {gc}
                   (setcar x 5)
                   (list r1 r2
                         (condition-case err
                             (scan-lists (point-max) -1 0)
                           (scan-error (car err)))))))"
        );
        let got = vm.eval_source_raw(&src).unwrap();
        assert_eq!(vm.display(got).unwrap(), "(1 1 scan-error)", "gc={gc}");
    }
}

fn count_parse_in_range(node: &Node, start: usize, (lo, hi): (usize, usize)) -> usize {
    let end = start + node.chars;
    if end <= lo || start >= hi {
        return 0;
    }
    let here = node.spans.iter().filter(|e| matches!(e, Entry::Parse(..))).count();
    let mut at = start;
    let mut total = here;
    for child in &node.children {
        total += count_parse_in_range(child, at, (lo, hi));
        at += child.chars;
    }
    total
}

#[test]
fn backward_top_level_matches_plain_across_comments_narrowing_edits_and_frontiers() {
    let chunks: &[&[u8]] = &[
        b"(a [b] {c}) ",
        b"/* ) ( */ ",
        b"/* ))) */ ",
        b"\"/* not a comment */\" ",
        b"\"a\\\"/*b*/c\" ",
        b"((x /* ) */ y) \"/*\") ",
    ];
    let mut rng = Rng(0xc0de_b3b5_7001);
    let ppss = BTreeMap::new();
    let (mut top_level_cases, mut total_folds) = (0usize, 0u64);
    for ignore_comments in [false, true] {
        for case in 0..48 {
            let mut body = Vec::new();
            match case % 4 {
                1 => body.extend_from_slice(b"/* unclosed comment "),
                2 => body.extend_from_slice(b"\"unclosed string /* "),
                _ => body.extend_from_slice(b"( "),
            }
            for _ in 0..24 {
                body.extend_from_slice(chunks[rng.below(chunks.len())]);
            }
            body.extend_from_slice(b" /* end ) */ (tail) )");
            let leaf = 10 + rng.below(14);
            let mut index = SyntaxIndex { leaf, ..SyntaxIndex::default() };
            let context = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
            for round in 0..4 {
                if round == 2 {
                    let at = rng.below(24.min(body.len()));
                    let patch: &[u8] = match case % 3 {
                        0 => b"/* ",
                        1 => b"\" ",
                        _ => b"*/ ",
                    };
                    body.splice(at..at, patch.iter().copied());
                    index.edit(at, at, patch.len());
                }
                let text = Plain { text: body.clone(), table: dialect as fn(u8) -> i32 };
                let len = body.len();
                let end = position(len);
                if round == 1 {
                    let mut st = ParseState::default();
                    let opts = scan::Options { ignore_comments, ..scan::Options::default() };
                    let mut sc = Scanner { text: &text, begv: text.pos(1), zv: text.pos(end), options: opts, ppss: &ppss, defun_start: None, modiff: 0 };
                    let _ = index.parse(&mut sc, len, context.clone(), (1, end, i64::MIN), &mut st);
                }
                let frontiers = [None, Some(i64::MAX), Some(position(len / 2))];
                let aligned_begv = position((leaf * 2).min(len));
                let unaligned_begv = position((leaf * 2 + leaf / 2).min(len));
                for (begv, done) in [(1, frontiers[0]), (1, frontiers[1]), (1, frontiers[2]), (aligned_begv, frontiers[1]), (unaligned_begv, frontiers[1])] {
                    let options = scan::Options { ignore_comments, propertize_done: done, ..scan::Options::default() };
                    let mut scanner = Scanner { text: &text, begv: text.pos(begv), zv: text.pos(end), options, ppss: &ppss, defun_start: None, modiff: 0 };
                    for (count, depth, sexpflag) in [(-1, 0, true), (-3, 0, true), (-1, 0, false), (-100, 1, false)] {
                        let expected = scanner.scan_lists(end, count, depth, sexpflag).map_err(|s| s.halt);
                        let actual = index.scan_lists(&mut scanner, len, context.clone(), None, (end, count, depth), sexpflag).map_err(|s| s.halt);
                        assert_eq!(
                            actual, expected,
                            "ignore={ignore_comments} case={case} round={round} begv={begv} done={done:?} count={count} depth={depth} sexp={sexpflag}"
                        );
                    }
                }
            }
            top_level_cases += usize::from(index.has_bwd_top_level);
            total_folds += index.stats.folds[0] + index.stats.folds[1];
        }
    }
    assert!(top_level_cases >= 30, "expected block-comment cases to set has_bwd_top_level, got {top_level_cases}");
    assert!(total_folds > 50, "expected backward folds across top-level cases, got {total_folds}");
}

#[test]
fn short_backward_scan_in_block_comment_buffer_skips_cold_prefix() {
    let reads = std::cell::Cell::new(0usize);
    let table = |c| {
        reads.set(reads.get() + 1);
        dialect(c)
    };
    let mut body = b"(                              \n".to_vec();
    for _ in 0..3500 {
        body.extend_from_slice(b"  (ab [cd] /* ) */ efghijklmno)\n");
    }
    body.extend_from_slice(b"  /* tail ) */ (xyz)\n)");
    let mut text = Plain { text: body, table };
    let mut index = SyntaxIndex::default();
    let context = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
    let ppss = BTreeMap::new();
    let options = scan::Options { ignore_comments: true, ..scan::Options::default() };

    // Part 1: Cut and check the entire tree with ZERO Entry::Parse, then scan
    // ~2 leaves near EOF so tail leaves record BwdExact with top_level = true.
    let slot = index.prepare(text.text.len(), context.clone());
    {
        let end = text.pos(i64::MAX);
        let scanner = Scanner { text: &text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
        index.cut_fresh(&scanner, slot).unwrap();
    }
    let short_from = text.pos(position(text.text.len() - 2)).char;
    // -80 sexps (~2.5KB) crosses whole leaves near EOF so tail leaves record BwdExact(top_level=true).
    let short_scan = |index: &mut SyntaxIndex, text: &Plain<_>, from: i64, count: i64| {
        let end = text.pos(i64::MAX);
        let mut scanner = Scanner { text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
        let expected = scanner.scan_lists(from, count, 0, true).map_err(|s| s.halt);
        reads.set(0);
        let actual = index.scan_lists(&mut scanner, text.text.len(), context.clone(), None, (from, count, 0), true).map_err(|s| s.halt);
        assert_eq!(actual, expected);
        actual
    };
    assert!(short_scan(&mut index, &text, short_from, -80).is_ok());
    assert!(index.has_bwd_top_level, "tail block-comment leaves should set has_bwd_top_level");
    assert!(short_scan(&mut index, &text, short_from, -80).is_ok());
    let root = index.root.as_ref().unwrap();
    assert_eq!(
        count_parse_in_range(root, 0, (0, text.text.len() / 2)), 0,
        "cold short backward-sexp near EOF must not parse left-prefix chunks"
    );
    assert!(reads.get() <= 16 * LEAF, "cold short backward-sexp read {} chars", reads.get());

    // Part 2: Warm Entry::Parse + backward summaries, verify O(log N) warm full-buffer fold.
    {
        let end = text.pos(i64::MAX);
        let mut st = ParseState::default();
        let mut scanner = Scanner { text: &text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
        assert!(index.parse(&mut scanner, text.text.len(), context.clone(), (1, end.char, i64::MIN), &mut st).unwrap());
    }
    let full_scan = |index: &mut SyntaxIndex, text: &Plain<_>| {
        let end = text.pos(i64::MAX);
        let mut scanner = Scanner { text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
        index.scan_lists(&mut scanner, text.text.len(), context.clone(), None, (end.char, -1, 0), false).map_err(|s| s.halt)
    };
    assert_eq!(full_scan(&mut index, &text), Ok(Some(1)));
    assert_eq!(full_scan(&mut index, &text), Ok(Some(1)));
    let skipped_before = index.stats.skipped;
    let folds_before = index.stats.folds[0] + index.stats.folds[1];
    reads.set(0);
    assert_eq!(full_scan(&mut index, &text), Ok(Some(1)));
    assert!(index.stats.skipped - skipped_before >= 90_000, "warm top-level fold skipped {} chars", index.stats.skipped - skipped_before);
    let warm_folds = (index.stats.folds[0] + index.stats.folds[1]) - folds_before;
    assert!(warm_folds <= 25, "expected O(log N) warm top-level folds, got {warm_folds}");
    assert!(reads.get() <= 8 * LEAF, "warm top-level scan read {} chars", reads.get());

    // Part 3: Edit near BOF (invalidating Entry::Parse on leaf 0 / L1_0), re-check leaf 0's cut
    // without parsing it, then verify a short backward-sexp near EOF does NOT re-parse leaf 0.
    text.text.insert(10, b' ');
    index.edit(10, 10, 1);
    let short_from_after = short_from + 1;
    for rechecked in [false, true] {
        if rechecked {
            let end = text.pos(i64::MAX);
            let scanner = Scanner { text: &text, begv: text.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
            index.ready(&scanner, slot, (0, 2 * LEAF));
        }
        assert!(short_scan(&mut index, &text, short_from_after, -40).is_ok(), "rechecked={rechecked}");
        let root = index.root.as_ref().unwrap();
        assert_eq!(count_parse_in_range(root, 0, (0, LEAF)), 0, "rechecked={rechecked}: edited BOF leaf must not be parsed");
        assert!(reads.get() <= 12 * LEAF, "rechecked={rechecked}: short scan after BOF edit read {} chars", reads.get());
    }
}

struct PolledText<'a> {
    bytes: &'a [u8],
    /// Only trigger `stop_due` when scanning inside `[0..poll_below_byte)`.
    poll_below_byte: usize,
    poll_every: u64,
    // CELL(Plain): test cursor position, no Value.
    last_byte: std::cell::Cell<usize>,
    // CELL(Plain): test step counter, no Value.
    steps: std::cell::Cell<u64>,
    // CELL(Plain): test uncounted poll counter, no Value.
    uncounted: std::cell::Cell<u64>,
    uncounted_every: Option<u64>,
}

impl Text for PolledText<'_> {
    fn char_at(&self, at: scan::Pos) -> u32 { self.bytes.get(at.byte).copied().map_or(0, u32::from) }
    fn inc(&self, at: scan::Pos) -> scan::Pos {
        self.last_byte.set(at.byte);
        scan::Pos { char: at.char + 1, byte: at.byte + 1 }
    }
    fn dec(&self, at: scan::Pos) -> scan::Pos {
        self.last_byte.set(at.byte);
        scan::Pos { char: at.char - 1, byte: at.byte - 1 }
    }
    fn pos(&self, charpos: i64) -> scan::Pos {
        let c = charpos.clamp(1, i64::try_from(self.bytes.len()).expect("test text") + 1);
        scan::Pos { char: c, byte: usize::try_from(c - 1).expect("test pos") }
    }
    fn syntax(&self, at: scan::Pos) -> i32 { self.table_syntax(self.char_at(at)) }
    fn table_syntax(&self, c: u32) -> i32 { u8::try_from(c).map_or(scan::SWORD, dialect) }
    fn stop_due(&self) -> bool {
        if self.poll_every == 0 || self.last_byte.get() >= self.poll_below_byte {
            return false;
        }
        let next = self.steps.get() + 1;
        self.steps.set(next);
        next.is_multiple_of(self.poll_every)
    }
    fn stop_uncounted(&self) -> bool {
        let Some(every) = self.uncounted_every else { return false };
        let next = self.uncounted.get() + 1;
        self.uncounted.set(next);
        next.is_multiple_of(every)
    }
}

#[test]
fn backward_top_level_poll_suspends_and_resumes_cleanly() {
    let mut body = b"(\n".to_vec();
    for _ in 0..600 {
        body.extend_from_slice(b"  (ab [cd] /* ) */ ef)\n");
    }
    body.push(b')');
    let ppss = BTreeMap::new();
    let options = scan::Options { ignore_comments: true, ..scan::Options::default() };
    let context = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
    let mut index = SyntaxIndex { leaf: 256, ..SyntaxIndex::default() };

    // Cold backward pass populates BwdExcursion/BwdExact with top_level = true while Entry::Parse stays cold.
    let quiet = PolledText {
        bytes: &body, poll_below_byte: 0, poll_every: 0, last_byte: std::cell::Cell::new(0),
        steps: std::cell::Cell::new(0), uncounted: std::cell::Cell::new(0), uncounted_every: None,
    };
    let end = quiet.pos(i64::MAX);
    let mut sc = Scanner { text: &quiet, begv: quiet.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
    assert_eq!(index.scan_lists(&mut sc, body.len(), context.clone(), None, (end.char, -1, 0), false).map_err(|s| s.halt), Ok(Some(1)));
    assert!(index.has_bwd_top_level);
    assert_eq!(count_parse_in_range(index.root.as_ref().unwrap(), 0, (0, body.len())), 0);

    // Second pass triggers Halt::Poll specifically inside preserves_top (SyntaxIndex::span)
    // scanning the left prefix [0..len/4) while the backward scan is still near midpoint,
    // suspends with Some(scan), and resumes cleanly to the exact result.
    let polled = PolledText {
        bytes: &body, poll_below_byte: body.len() / 4, poll_every: 400, last_byte: std::cell::Cell::new(body.len()),
        steps: std::cell::Cell::new(0), uncounted: std::cell::Cell::new(0), uncounted_every: None,
    };
    let mut resume = None;
    let (mut polls, mut saw_poll_in_prefix_parse) = (0usize, false);
    let result = loop {
        let mut scanner = Scanner { text: &polled, begv: polled.pos(1), zv: polled.pos(i64::MAX), options, ppss: &ppss, defun_start: None, modiff: 0 };
        match index.scan_lists(&mut scanner, body.len(), context.clone(), resume.take(), (end.char, -1, 0), false) {
            Ok(res) => break res,
            Err(scan::Stopped { halt: scan::Halt::Poll, suspended }) => {
                let scan = suspended.expect("poll inside fold_bwd_top must return suspended Scan");
                polls += 1;
                let parsed = count_parse_in_range(index.root.as_ref().unwrap(), 0, (0, body.len() / 4));
                if parsed > 0 && offset(scan.from.char) > body.len() / 3 {
                    saw_poll_in_prefix_parse = true;
                }
                resume = Some(*scan);
            }
            Err(other) => panic!("unexpected stop: {:?}", other.halt),
        }
    };
    assert_eq!(result, Some(1));
    assert!(
        polls > 0 && saw_poll_in_prefix_parse,
        "expected Halt::Poll inside preserves_top (polls={polls}, saw_poll_in_prefix_parse={saw_poll_in_prefix_parse})"
    );
    assert!(index.stats.list_declined[Decline::Quit as usize] > 0);

    // Warm pass with stop_uncounted firing after folds inside fold_bwd_top also suspends and resumes.
    let mut st = ParseState::default();
    let mut sc = Scanner { text: &quiet, begv: quiet.pos(1), zv: end, options, ppss: &ppss, defun_start: None, modiff: 0 };
    assert!(index.parse(&mut sc, body.len(), context.clone(), (1, end.char, i64::MIN), &mut st).unwrap());
    let polled_warm = PolledText {
        bytes: &body, poll_below_byte: 0, poll_every: 0, last_byte: std::cell::Cell::new(0),
        steps: std::cell::Cell::new(0), uncounted: std::cell::Cell::new(0), uncounted_every: Some(2),
    };
    let (mut warm_resume, mut warm_polls) = (None, 0usize);
    let warm_result = loop {
        let mut scanner = Scanner { text: &polled_warm, begv: polled_warm.pos(1), zv: polled_warm.pos(i64::MAX), options, ppss: &ppss, defun_start: None, modiff: 0 };
        match index.scan_lists(&mut scanner, body.len(), context.clone(), warm_resume.take(), (end.char, -1, 0), false) {
            Ok(res) => break res,
            Err(scan::Stopped { halt: scan::Halt::Poll, suspended }) => {
                warm_polls += 1;
                warm_resume = suspended.map(|s| *s);
            }
            Err(other) => panic!("unexpected warm stop: {:?}", other.halt),
        }
    };
    assert_eq!(warm_result, Some(1));
    assert!(warm_polls > 0, "expected uncounted poll inside warm fold_bwd_top");
}

fn aligned_block_comment_buffer(lines: usize) -> Vec<u8> {
    let mut body = b"(                              \n".to_vec();
    for _ in 0..lines { body.extend_from_slice(b"  (ab [cd] /* ) */ efghijklmno)\n"); }
    body.extend_from_slice(b"  /* tail ) */ (xyz)\n)");
    body
}

#[test]
fn height_three_block_comment_buffer_keeps_log_folds_and_cold_bof_bound() {
    let reads = std::cell::Cell::new(0usize);
    let mut text = Plain { text: aligned_block_comment_buffer(12_000), table: |c| { reads.set(reads.get() + 1); dialect(c) } };
    let mut index = SyntaxIndex::default();
    let ctx = Context { table: 1, writes: 0, escaped_ends: false, properties: false, ..Context::default() };
    let ppss = BTreeMap::new();
    let opts = scan::Options { ignore_comments: true, ..scan::Options::default() };
    let slot = index.prepare(text.text.len(), ctx.clone());
    let run_scan = |index: &mut SyntaxIndex, text: &Plain<_>, from: i64, count: i64, sexp: bool| {
        let mut sc = Scanner { text, begv: text.pos(1), zv: text.pos(i64::MAX), options: opts, ppss: &ppss, defun_start: None, modiff: 0 };
        index.scan_lists(&mut sc, text.text.len(), ctx.clone(), None, (from, count, 0), sexp).map_err(|s| s.halt)
    };
    // 1. Cold height-3 tree (>384 KB): short EOF scan skips cold prefix.
    {
        let sc = Scanner { text: &text, begv: text.pos(1), zv: text.pos(i64::MAX), options: opts, ppss: &ppss, defun_start: None, modiff: 0 };
        index.cut_fresh(&sc, slot).unwrap();
    }
    let short_from = text.pos(position(text.text.len() - 2)).char;
    assert!(run_scan(&mut index, &text, short_from, -80, true).is_ok() && index.has_bwd_top_level);
    reads.set(0);
    assert!(run_scan(&mut index, &text, short_from, -80, true).is_ok());
    assert_eq!(count_parse_in_range(index.root.as_ref().unwrap(), 0, (0, text.text.len() / 2)), 0);
    assert!(reads.get() <= 16 * LEAF, "cold height-3 short scan read {}", reads.get());
    // 2. Warm parse(1..end) leaves L2_0 uncomposed; full backward scan composes L2_0 and folds in O(log N).
    {
        let mut st = ParseState::default();
        let mut sc = Scanner { text: &text, begv: text.pos(1), zv: text.pos(i64::MAX), options: opts, ppss: &ppss, defun_start: None, modiff: 0 };
        assert!(index.parse(&mut sc, text.text.len(), ctx.clone(), (1, text.pos(i64::MAX).char, i64::MIN), &mut st).unwrap());
    }
    let end = text.pos(i64::MAX).char;
    assert_eq!(run_scan(&mut index, &text, end, -1, false), Ok(Some(1)));
    assert_eq!(run_scan(&mut index, &text, end, -1, false), Ok(Some(1)));
    let (skipped0, folds0) = (index.stats.skipped, index.stats.folds[0] + index.stats.folds[1]);
    reads.set(0);
    assert_eq!(run_scan(&mut index, &text, end, -1, false), Ok(Some(1)));
    assert!(index.stats.skipped - skipped0 >= 350_000, "height-3 warm skipped {}", index.stats.skipped - skipped0);
    let warm_folds = (index.stats.folds[0] + index.stats.folds[1]) - folds0;
    assert!(warm_folds <= 50, "expected O(log N) height-3 folds (<= 3*FANOUT), got {warm_folds}");
    assert!(reads.get() <= 8 * LEAF, "height-3 warm scan read {}", reads.get());
    assert!(index.root.as_ref().unwrap().children[0].spans.iter().any(|e| matches!(e, Entry::Parse(..))), "L2_0 must compose");
    // 3. 1-char BOF edit + ready(0..2*LEAF): short EOF scan skips leaf 0; full scan recovers O(log N).
    text.text.insert(10, b' ');
    index.edit(10, 10, 1);
    {
        let sc = Scanner { text: &text, begv: text.pos(1), zv: text.pos(i64::MAX), options: opts, ppss: &ppss, defun_start: None, modiff: 0 };
        index.ready(&sc, slot, (0, 2 * LEAF));
    }
    reads.set(0);
    assert!(run_scan(&mut index, &text, short_from + 1, -2, true).is_ok());
    assert_eq!(count_parse_in_range(index.root.as_ref().unwrap(), 0, (0, LEAF)), 0);
    assert!(reads.get() <= 8 * LEAF);
    let end2 = text.pos(i64::MAX).char;
    reads.set(0);
    assert_eq!(run_scan(&mut index, &text, end2, -1, false), Ok(Some(1)));
    assert!(reads.get() <= 16 * LEAF, "first full scan after BOF edit read {}", reads.get());
    reads.set(0);
    assert_eq!(run_scan(&mut index, &text, end2, -1, false), Ok(Some(1)));
    assert!(reads.get() <= 8 * LEAF && index.root.as_ref().unwrap().children[0].spans.iter().any(|e| matches!(e, Entry::Parse(..))));
}
