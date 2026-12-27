//! `romacs-match-rows' against `romacs--fzf-filter' of the rows' lines: fzf's
//! exact mode is its fuzzy mode with the quote's meaning turned round.
use romacs_vm::Vm;
include!("support/eval.rs");

const ROWS: &str = r#"(vector
  (vector 1 "Alpha beta" "one") (vector 20 "beta gamma" nil) (vector 300 "λόγος Alpha" "x y") (vector 4 "ALPHA" "two")
  (vector 5 "a l p h a" "three") (vector 66 "word one" "word") (vector 7 "K kelvin" "k") (vector 8 "" "") (vector 9 "naïve Word" 2.5)
  (list 10 "list row alpha" 'sym))"#;

fn run(expression: &str) -> String {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    vm.eval_source(&format!("(setq rows {ROWS})")).unwrap();
    vm.eval_source(r#"(defalias 'line (lambda (row) (mapconcat (lambda (n) (let ((c (elt row n))) (cond ((integerp c) (number-to-string c)) ((stringp c) c) (t "")))) '(0 1 2) " ")))"#).unwrap();
    eval_display(&mut vm, expression).unwrap_or_else(|e| panic!("{expression}: {e}"))
}

/// The ids of the rows whose lines the fuzzy QUERY keeps, in their order.
fn reference(query: &str) -> String {
    run(&format!("(let ((kept (romacs--fzf-filter (mapcar 'line rows) {query:?} 'smart nil)))
        (mapcar (lambda (row) (elt row 0)) (delq nil (mapcar (lambda (row) (and (member (line row) kept) row)) rows))))"))
}

fn native(query: &str, rest: &str) -> String {
    run(&format!("(mapcar (lambda (row) (elt row 0)) (romacs-match-rows rows {query:?} '(0 1 2) {rest}))"))
}

#[test]
fn rows_match_as_their_lines_do() {
    // The query in exact mode and what it is in fuzzy mode.
    for (exact, fuzzy) in [
        ("alpha", "'alpha"), ("Alpha", "'Alpha"), ("ALPHA", "'ALPHA"), ("alpha one", "'alpha 'one"), ("beta !gamma", "'beta !gamma"),
        ("'alpha", "alpha"), ("^1", "^1"), ("two$", "two$"), ("alpha | gamma", "'alpha | 'gamma"), ("word\\ one", "'word\\ one"),
        ("λόγος", "'λόγος"), ("naïve word", "'naïve 'word"), ("k", "'k"), ("30", "'30"), ("zzq", "'zzq"), ("", ""),
        ("6 w o r d", "'6 'w 'o 'r 'd"), ("a b c d e f g h i", "'a 'b 'c 'd 'e 'f 'g 'h 'i"), ("!alpha", "!alpha"), ("!'apa", "!'apa"),
    ] {
        assert_eq!(native(exact, ""), reference(fuzzy), "{exact}");
    }
}

/// A capital still respects case, and only the case of its own letter.
#[test]
fn rows_match_whatever_accents_they_or_the_words_have() {
    for (query, ids) in [
        ("λόγος", "(300)"), ("λογος", "(300)"), ("λογοσ", "(300)"), ("Λογος", "nil"), ("ΛΌΓΟΣ", "nil"), ("^300 λογος$", "nil"),
        ("naive", "(9)"), ("naïve", "(9)"), ("nāive wórd", "(9)"), ("naive Wórd", "(9)"), ("Naïve", "nil"), ("ālpha", "(1 300 4 10)"), ("Álpha", "(1 300)"),
        ("!λογος", "(1 20 4 5 66 7 8 9 10)"), ("alpha !λογος", "(1 4 10)"),
    ] {
        assert_eq!(native(query, ""), ids, "{query}");
    }
}

/// One word with a capital respects case while another ignores it, in the
/// rows that have the letters again as in those that had them first.
#[test]
fn a_letter_keeps_its_case_every_time_it_is_read() {
    let texts = ["Άλφα Êcole", "άλφα êcole", "Αλφα Ecole", "αλφα ecole"];
    let rows: Vec<_> = texts.iter().cycle().take(8).enumerate().map(|(id, text)| format!("({id} {text:?})")).collect();
    let rows = rows.join(" ");
    for (query, ids) in [
        ("Άλφα cole", "(0 2 4 6)"), ("Αλφα cole", "(0 2 4 6)"), ("Êcole λφα", "(0 2 4 6)"), ("Ecole λφα", "(0 2 4 6)"),
        ("!Άλφα cole", "(1 3 5 7)"), ("!Ecole λφα", "(1 3 5 7)"), ("Άλφα êcole", "(0 2 4 6)"), ("ΑΛΦΑ cole", "nil"),
        ("άλφα ecole", "(0 1 2 3 4 5 6 7)"),
    ] {
        assert_eq!(run(&format!("(mapcar 'car (romacs-match-rows '({rows}) {query:?} '(1)))")), ids, "{query}");
    }
}

/// An accent stored as a character of its own is one to completion too,
/// though the text has no other: a letter's, a vector's arrow, an emoji's.
#[test]
fn a_mark_of_its_own_is_an_accent() {
    let texts = ["ω\u{301}_max", "e\u{301}_max", "ω\u{20d7}_max", "e\u{20d7}_max", "❤\u{fe0f}_max"].map(|text| format!("\"{text}\"")).join(" ");
    for (word, found) in [
        ("ω_max", "(1 0 1 0 0)"), ("ώ_max", "(1 0 1 0 0)"), ("e_max", "(0 1 0 1 0)"), ("e\u{20d7}_max", "(0 1 0 1 0)"), ("❤_max", "(0 0 0 0 1)"),
    ] {
        for matches in [format!("(romacs-match-rows (list (list text)) \"{word}\" '(0))"), format!("(romacs--fzf-filter (list text) \"'{word}\" 'smart nil)")] {
            assert_eq!(run(&format!("(mapcar (lambda (text) (length {matches})) '({texts}))")), found, "{matches}");
        }
    }
}

/// A list's filter: a capital typed, accented or not, finds any case.
#[test]
fn case_is_ignored_when_asked() {
    for (query, ids) in [
        ("ΛΌΓΟΣ", "(300)"), ("Λογος", "(300)"), ("λογοσ", "(300)"), ("Naïve", "(9)"), ("NAIVE wórd", "(9)"),
        ("ALPHA", "(1 300 4 10)"), ("Álpha !ΛΌΓΟΣ", "(1 4 10)"), ("^300 ΛΌΓΟΣ", "(300)"), ("^300 ΛΌΓΟΣ$", "nil"), ("TWO$", "(4)"),
    ] {
        assert_eq!(native(query, "nil nil t"), ids, "{query}");
    }
    let greek = r#"'((0 "ΚΑΡΔΙΆ") (1 "Καρδιά") (2 "καρδια") (3 "ΝΌΣΟΣ") (4 "νόσος"))"#;
    for (query, ids) in [("καρδιά", "(0 1 2)"), ("ΚΑΡΔΙΆ", "(0 1 2)"), ("Ά", "(0 1 2)"), ("νοσος", "(3 4)"), ("ΝΟΣΟΣ", "(3 4)")] {
        assert_eq!(run(&format!("(mapcar 'car (romacs-match-rows {greek} {query:?} '(1) nil nil t))")), ids, "{query}");
    }
}

/// Final or not or capital, a sigma is one letter to a list's filter, to a
/// regexp and to a search.
#[test]
fn the_three_sigmas_are_one_letter_everywhere() {
    for typed in ["λογοσ", "λογος", "ΛΟΓΟΣ"] {
        for text in ["λογοσ", "λογος", "ΛΟΓΟΣ"] {
            let found = run(&format!("(let ((case-fold-search t))
                (list (length (romacs-match-rows '(({text:?})) {typed:?} '(0) nil nil t)) (string-match {typed:?} {text:?})
                      (progn (erase-buffer) (insert {text:?}) (goto-char 1) (search-forward {typed:?} nil t))))"));
            assert_eq!(found, "(1 0 6)", "{typed} in {text}");
        }
    }
}

/// Letters whose capitals are two or three characters.
#[test]
fn a_letter_with_two_marks_is_found_in_any_case() {
    for letters in [["\u{390}", "\u{1fd3}", "ϊ", "ι", "Ϊ", "Ϊ\u{301}", "Ι\u{308}\u{301}"], ["\u{3b0}", "\u{1fe3}", "ϋ", "υ", "Ϋ", "Ϋ\u{301}", "Υ\u{308}\u{301}"]] {
        let rows = letters.map(|text| format!("(\"χ{text}ω\")")).concat();
        for typed in letters {
            for typed in [format!("χ{typed}ω"), format!("Χ{typed}Ω")] {
                assert_eq!(run(&format!("(length (romacs-match-rows '({rows}) \"{typed}\" '(0) nil nil t))")), "7", "{typed}");
            }
        }
    }
}

#[test]
fn some_rows_are_looked_at() {
    assert_eq!(native("alpha", "2"), "(300 4 10)");
    assert_eq!(native("alpha", "2 2"), "(300 4)");
    assert_eq!(native("alpha", "nil 1"), "(1)");
    assert_eq!(native("alpha", "40"), "nil");
    assert_eq!(run("(romacs-match-rows nil \"a\" '(0))"), "nil");
    assert_eq!(run("(length (romacs-match-rows (append rows nil) \"alpha\" '(1)))"), "4");
    assert_eq!(run("(length (romacs-match-rows rows \"one\" '(1)))"), "1");
    assert_eq!(run("(romacs-match-rows rows \"x\" '(99))"), "nil");
}

#[test]
fn bad_arguments_are_refused() {
    for call in ["(romacs-match-rows 1 \"a\" '(0))", "(romacs-match-rows (vector 1) \"a\" '(0))", "(romacs-match-rows rows 1 '(0))",
                 "(romacs-match-rows rows \"a\" '(-1))", "(romacs-match-rows rows \"a\" 1)", "(romacs-match-rows rows \"a\" '(0) -1)"] {
        assert_eq!(run(&format!("(condition-case err {call} (error (car err)))")), "wrong-type-argument", "{call}");
    }
}
