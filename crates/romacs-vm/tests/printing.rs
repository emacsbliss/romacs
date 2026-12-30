use romacs_vm::Vm;
#[path = "support/own_test.rs"]
mod own_test;
#[test]
fn quote_nesting_is_bounded_in_child_process() {
 for shape in ["cycle", "deep"] {
  let status=std::process::Command::new(std::env::current_exe().unwrap())
   .args(["--exact", &own_test::name(module_path!(), "quote_nesting_child"), "--nocapture"])
   .env("ROMACS_PRINT_DEPTH_CHILD",shape).status().unwrap();
  assert!(status.success(), "quote nesting must signal instead of aborting: {shape}: {status}");
 }
}
#[test]
fn quote_nesting_child() {
 let Ok(shape)=std::env::var("ROMACS_PRINT_DEPTH_CHILD") else { return; };
 let mut vm=Vm::new();
 let source=if shape=="cycle" { "(let ((x (list 'quote nil))) (setcar (cdr x) x) (prin1-to-string x))" }
 else { "(let ((x 'a) (i 0)) (while (< i 5000) (setq x (list 'quote x) i (1+ i))) (prin1-to-string x))" };
 assert!(vm.eval_source(source).is_err(), "unsupported quote depth must refuse");
}
#[test]
fn printing_inventory() {
 let mut vm=Vm::new();
 for name in ["prin1", "princ", "prin1-to-string", "terpri", "print", "write-char", "flush-standard-output", "print--preprocess"] {
  let source=format!("(list (fboundp '{name}) (functionp '{name}))");
  println!("{name}: {}",vm.eval_source(&source).unwrap().display().unwrap());
 }
}
fn check(source: &str, expected: &str) {
 let mut vm=Vm::new();
 assert_eq!(vm.eval_source(source).map(|v|v.display().unwrap()),Ok(expected.into()),"{source}");
}
#[test]
fn princ_unquoted_character_stream() {
 check("(let ((out nil)) (list (princ \"λ\\n\" (lambda (c) (setq out (cons c out)))) (nreverse out)))", "(\"λ\\n\" (955 10))");
}
#[test]
fn terpri_newline_return_and_ensure_error() {
 check("(let ((out nil)) (list (terpri (lambda (c) (setq out (cons c out)))) out))", "(t (10))");
 check("(condition-case e (terpri (lambda (c) nil) t) (error (car e)))", "error");
}
#[test]
fn print_delimits_quoted_object() {
 check("(let ((out nil)) (list (print \"x\" (lambda (c) (setq out (cons c out)))) (nreverse out)))", "(\"x\" (10 34 120 34 10))");
}
#[test]
fn write_char_emits_one_character_and_returns_it() {
 check("(let ((out nil)) (list (write-char 955 (lambda (c) (setq out (cons c out)))) out))", "(955 (955))");
 check("(condition-case e (write-char 'bad (lambda (c) nil)) (error e))", "(wrong-type-argument fixnump bad)");
}
#[test]
fn flush_standard_output_returns_nil() { check("(flush-standard-output)", "nil"); }
#[test]
fn printer_controls() {
 check("(let ((print-length 1)) (prin1-to-string '(1 2 3)))", "\"(1 ...)\"");
 check("(let ((print-level 1)) (prin1-to-string '(1 (2 (3)))))", "\"(1 ...)\"");
 check("(let ((print-quoted t)) (prin1-to-string '(quote x)))", "\"'x\"");
 check("(let ((print-escape-nonascii t)) (prin1-to-string (unibyte-string 255)))", "\"\\\"\\\\377\\\"\"");
}
#[test]
fn printer_circle_shared_and_self() {
 check("(let ((print-circle t) (x (list 'a))) (prin1-to-string (list x x)))", "\"(#1=(a) #1#)\"");
 check("(let ((print-circle t) (x (list 'a))) (setcdr x x) (prin1-to-string x))", "\"#1=(a . #1#)\"");
}

#[test]
fn cyclic_tail_offsets_respect_print_length() {
    check(
        "(let ((x (list 1 2)))
           (setcdr (cdr x) x)
           (list (prin1-to-string x)
                 (let ((print-length 4)) (prin1-to-string x))
                 (let ((print-length 2) (print-circle t)) (prin1-to-string x))))",
        r##"("(1 2 1 2 . #2)" "(1 2 1 2 ...)" "#1=(1 2 . #1#)")"##,
    );
    check(
        "(let ((x (list 0 1 2 3 4)))
           (setcdr (nthcdr 4 x) (cdr x))
           (prin1-to-string x))",
        r#""(0 1 2 3 4 1 2 3 4 1 . #6)""#,
    );
}

#[test]
fn cyclic_backtrace_arguments_distinguish_tail_offset_from_depth() {
    check(
        r#"(progn
             (defun show-args (x y)
               (backtrace-frame--internal
                (lambda (_evald _fun args _flags) (format "%s|%S" args args))
                0 'show-args))
             (let ((x (list "a")) (y (list nil)))
               (setcdr x x)
               (setcar y y)
               (show-args x y)))"#,
        r#""((a . #0) (#1))|((\"a\" . #0) (#1))""#,
    );
}

#[test]
fn output_functions_are_indirectly_callable() {
 check("(let* ((out nil) (sink (lambda (c) (setq out (cons c out))))) (list (funcall #'prin1 7 sink) (funcall #'princ 8 sink) (funcall #'print 9 sink) (funcall #'terpri sink) (funcall #'write-char 955 sink) (nreverse out)))", "(7 8 9 t 955 (55 56 10 57 10 10 955))");
}
#[test]
fn prin1_quotes_and_returns_input() {
 let mut vm=Vm::new();
 let got=vm.eval_source("(let ((out nil)) (let ((x (list \"λ\\n\"))) (list (eq x (prin1 x (lambda (c) (setq out (cons c out))))) (nreverse out))))").map(|v|v.display().unwrap());
 assert_eq!(got,Ok("(t (40 34 955 10 34 41))".into()),"prin1 quotes strings, emits characters, and returns original object");
}

#[test]
fn an_octal_escape_sees_the_digit_after_a_poll_boundary() {
    check(r#"(let* ((print-escape-control-characters t)
                    (prefix (make-string 16383 ?x))
                    (text (concat prefix (string 1 ?7 1 ?8 1))))
               (equal (prin1-to-string text)
                      (concat "\"" prefix "\\0017\\18\\1\"")))"#, "t");
}
/// Text marked `romacs-secret` prints as `print-secrets` says, wherever in
/// the value it is; what is not marked prints as ever.
#[test]
fn print_secrets_hides_marked_text_wherever_it_is() {
 let bound = "(let* ((s (propertize \"λ\\\"x\" 'romacs-secret t)) (mixed (concat \"ab\" s \"c\")) (print-secrets 'star)) ";
 check(&format!("{bound}(list (prin1-to-string s) (prin1-to-string s t) (prin1-to-string mixed) (format \"%S\" mixed)))"),
       "(\"\\\"***\\\"\" \"***\" \"\\\"ab***c\\\"\" \"\\\"ab***c\\\"\")");
 // No property of a string holding one is printed, of its other text neither:
 // a checksum of the secret beside its stars tells of it.
 check(&format!("{bound}(put-text-property 0 1 'sum \"c0ffee\" s) (list (prin1-to-string s) (prin1-to-string (concat (propertize \"a\" 'face 'bold) s)) \
        (prin1-to-string (propertize \"a\" 'k s 'face 'bold))))"),
       "(\"\\\"***\\\"\" \"\\\"a***\\\"\" \"#(\\\"a\\\" 0 1 (k \\\"***\\\" face bold))\")");
 // Every container the printer enters, a char-table and shared structure too;
 // a closure prints as `#<interpreted-function>`, without what it captured.
 let held = "(let* ((s (propertize \"hunter2\" 'romacs-secret t)) (h (make-hash-table)) (c (make-char-table 'x)) (l (list s))) \
             (puthash 1 s h) (aset c ?a s) (setcdr l l) ";
 let each = "(let ((print-circle t) (seen nil) \
                       (todo (list s (concat \"a\" s) (cons 1 s) (vector s) h c l (record 'r s) (propertize \"a\" 'k s) \
                                   (make-interpreted-closure nil '(k) (list (cons 'k s))) '(1 \"a\")))) \
                   (while todo \
                     (setq seen (cons (condition-case e (string-search \"hunter2\" (prin1-to-string (car todo))) (print-secret (if (cdr e) e 'refused)) (error e)) seen) \
                           todo (cdr todo))) \
                   (nreverse seen)))";
 check(&format!("{held}(let ((print-secrets nil)) {each})"), "(refused refused refused refused refused refused refused refused refused nil nil)");
 check(&format!("{held}(let ((print-secrets 'star)) {each})"), "(nil nil nil nil nil nil nil nil nil nil nil)");
 // `princ` to a buffer, whose plain strings are inserted as they are.
 check(&format!("{held}(let ((print-secrets nil)) (with-temp-buffer (list (condition-case nil (princ s (current-buffer)) (print-secret 'refused)) (buffer-size)))))"),
       "(refused 0)");
 check(&format!("{held}(let ((print-secrets nil)) (list (condition-case e (format \"%S\" s) (print-secret e)) (condition-case e (format-message \"%S\" s) (print-secret e)))))"),
       "((print-secret) (print-secret))");
 // Unbound: printed with its mark, as any property.
 check("(prin1-to-string (propertize \"a\" 'romacs-secret t))", "\"#(\\\"a\\\" 0 1 (romacs-secret t))\"");
}
/// A star next to characters that are printed escaped: read back, the text is
/// as long as it was, and the rest of it the same.
#[test]
fn a_starred_text_reads_back_with_its_length() {
 check("(let* ((secret (propertize \"\\\"\\\\\\n\\0é\" 'romacs-secret t)) (text (concat \"\\\"\\\\\" secret \"7\\\\\\\"\\n\" secret \"\\0\")) \
        (print-escape-newlines t) (print-escape-control-characters t) (print-secrets 'star)) \
        (equal (read (prin1-to-string text)) \"\\\"\\\\*****7\\\\\\\"\\n*****\\0\"))", "t");
}
/// The mark is the text's own `romacs-secret`, or its `category`'s. What an
/// alias or a default of the current buffer says of it does not count.
#[test]
fn print_secrets_goes_by_the_text_not_by_the_buffer() {
 let each = "(progn (put 'sealed 'romacs-secret t) (put 'open 'romacs-secret nil) \
   (let ((seen nil) (loop (list 'a 1))) \
     (setcdr (cdr loop) loop) (setplist 'looped loop) \
     (dolist (s (list (propertize \"ab\" 'category 'sealed) (propertize \"ab\" 'hidden t) (concat \"a\" (propertize \"b\" 'category 'sealed)) \
                      (propertize \"ab\" 'category 'sealed 'romacs-secret nil) (propertize \"ab\" 'category 'open) (propertize \"ab\" 'category 5) \
                      (propertize \"ab\" 'category 'looped) (propertize \"ab\" 'face 'bold) (propertize \"ab\" 'romacs-secret nil) \"ab\") (nreverse seen)) \
       (setq seen (cons (list (let ((print-secrets 'star)) (substring-no-properties (car (read-from-string (prin1-to-string s))))) \
                              (let ((print-secrets nil)) (condition-case nil (progn (prin1-to-string s) 'printed) (print-secret 'refused)))) seen)))))";
 let read = "((\"**\" refused) (\"ab\" printed) (\"a*\" refused) (\"ab\" printed) (\"ab\" printed) (\"ab\" printed) \
   (\"ab\" printed) (\"ab\" printed) (\"ab\" printed) (\"ab\" printed))";
 check(each, read);
 for local in ["char-property-alias-alist '((romacs-secret hidden))", "default-text-properties '(romacs-secret t)", "default-text-properties '(romacs-secret nil)"] {
  check(&format!("(with-temp-buffer (make-local-variable (car '({local}))) (setq {local}) {each})"), read);
 }
}
/// What only the properties of a starred string share is no shared structure
/// of the print: nothing prints it, and no label tells of it.
#[test]
fn a_starred_text_s_properties_take_no_label() {
 check("(let* ((shared (list 1)) (s (propertize \"ab\" 'romacs-secret t 'k shared)) (print-circle t) (print-secrets 'star)) \
         (prin1-to-string (list s shared (copy-sequence s))))", "\"(\\\"**\\\" (1) \\\"**\\\")\"");
}
/// `print-secrets` t is GNU's print, the mark a property as any: what the
/// pinned GNU prints for each.
#[test]
fn print_secrets_t_prints_as_gnu() {
 for bind in ["", "(print-secrets t)"] {
  let marked = r#"#("a\"b" 0 3 (romacs-secret t))"#;
  for (value, printed) in [
   ("(list s)", format!("({marked})")),
   ("(vector (concat \"x\" s))", r#"[#("xa\"b" 1 4 (romacs-secret t))]"#.into()),
   ("(record 'r s)", format!("#s(r {marked})")),
   ("(let ((h (make-hash-table))) (puthash 1 s h) h)", format!("#s(hash-table data (1 {marked}))")),
   ("(propertize \"k\" 'p s)", format!("#(\"k\" 0 1 (p {marked}))")),
   ("(propertize \"k\" 'category 'print-secrets-sealed)", r#"#("k" 0 1 (category print-secrets-sealed))"#.into()),
  ] {
   check(&format!("(let ((s (propertize \"a\\\"b\" 'romacs-secret t)) {bind}) (put 'print-secrets-sealed 'romacs-secret t) (string= (prin1-to-string {value}) {printed:?}))"), "t");
  }
 }
}
/// A print that failed gives its labels back.
#[test]
fn a_refused_print_leaves_no_labels() {
 check("(let* ((s (propertize \"hunter2\" 'romacs-secret t)) (print-circle t) (print-continuous-numbering t) (print-number-table nil) (print-secrets nil) (shared (list 1))) \
        (list (condition-case nil (prin1-to-string (list shared shared s)) (print-secret 'refused)) (prin1-to-string (list shared shared))))", "(refused \"(#1=(1) #1#)\")");
}

#[test]
fn continuous_numbering_parity_across_tables_gc_and_preprocess() {
    // Gensyms, shared conses, traversal order, and no Once-only clutter on !keep_once.
    check(
        r#"(let ((print-circle t) (print-gensym t) (print-continuous-numbering t) (print-number-table nil)
                 (g1 (make-symbol "g1")) (g2 (make-symbol "g2")) (a (list 1)) (b (list 2)))
             (let* ((p1 (prin1-to-string (list g1 a b b a (list 99))))
                    (p2 (prin1-to-string (list g1 g2 a)))
                    (keys nil) (named nil))
               (maphash (lambda (k v) (setq keys (cons (cons k v) keys))) print-number-table)
               (setq keys (nreverse keys))
               (while keys
                 (let ((kv (car keys)))
                   (setq named (cons (cons (if (eq (car kv) g1) 'g1
                                             (if (eq (car kv) g2) 'g2
                                               (if (eq (car kv) a) 'a 'b)))
                                           (cdr kv))
                                     named)
                         keys (cdr keys))))
               (list p1 p2 (hash-table-count print-number-table) (nreverse named))))"#,
        r#"("(#1=#:g1 #3=(1) #2=(2) #2# #3# (99))" "(#1# #4=#:g2 #3#)" 4 ((g1 . 1) (a . 3) (b . 2) (g2 . 4)))"#,
    );
    // Pre-existing Pending parent with Pending/Printed/Text child and dotted shared cdr.
    check(
        r#"(let* ((print-circle t) (print-continuous-numbering t)
                  (print-number-table (make-hash-table :test 'eq))
                  (child (list 'c)) (tail (list 't)) (parent (cons child tail)) (custom (list 'x)))
             (puthash parent -5 print-number-table)
             (puthash child -6 print-number-table)
             (puthash tail -7 print-number-table)
             (puthash custom "CUSTOM" print-number-table)
             (let ((p1 (prin1-to-string (list parent custom)))
                   (p2 (prin1-to-string (list parent child tail))))
               (list p1 p2
                     (gethash parent print-number-table)
                     (gethash child print-number-table)
                     (gethash tail print-number-table))))"#,
        r#"("(#5=(#6=(c) . #7=(t)) CUSTOM)" "(#5# #6# #7#)" 5 6 7)"#,
    );
    // Non-eq hash table (:test 'equal): Pending, Once, symbol Other, string Other, and t sweep.
    check(
        r#"(let* ((print-circle t) (print-continuous-numbering t)
                  (print-number-table (make-hash-table :test 'equal))
                  (p (list 'p)) (o (list 'o)) (s (list 's)) (u (list 'u)) (txt (list 'txt)))
             (puthash p -3 print-number-table)
             (puthash o t print-number-table)
             (puthash s 'marker print-number-table)
             (puthash u t print-number-table)
             (puthash txt "REPL" print-number-table)
             (let ((out (prin1-to-string (list p o s txt))))
               (list out
                     (gethash p print-number-table)
                     (gethash o print-number-table)
                     (gethash s print-number-table)
                     (gethash u print-number-table)
                     (gethash txt print-number-table))))"#,
        r#"("(#3=(p) #1=(o) #2=(s) REPL)" 3 1 2 nil "REPL")"#,
    );
    // Stale eq table after moving GC compaction must rehash and stay exact.
    check(
        r"(let ((print-circle t) (print-continuous-numbering t) (print-number-table nil)
                (kept nil) (first nil))
             (dotimes (i 200)
               (let ((cell (list i (make-vector 2 i))))
                 (prin1-to-string (list cell cell))
                 (when (= i 0) (setq first cell))
                 (setq kept (cons cell kept))))
             (dotimes (_ 500) (make-list 40 0))
             (garbage-collect)
             (let* ((last-cell (car kept))
                    (fresh (list 'fresh)))
               (list (prin1-to-string first)
                     (prin1-to-string last-cell)
                     (prin1-to-string (list fresh fresh))
                     (hash-table-count print-number-table))))",
        r##"("#1#" "#200#" "(#201=(fresh) #201#)" 201)"##,
    );
    // `print--preprocess` keeps `t` marks; a subsequent print upgrades seen `t` and sweeps untouched `t`.
    check(
        r"(let ((print-circle t) (print-continuous-numbering t) (print-number-table nil)
                 (a (list 1)) (b (list 2)) (c (list 3)))
             (print--preprocess (list a a b c))
             (let ((pre-a (gethash a print-number-table))
                   (pre-b (gethash b print-number-table))
                   (pre-c (gethash c print-number-table)))
               (puthash 'non-candidate t print-number-table)
               (let ((out (prin1-to-string (list a b))))
                 (list pre-a pre-b pre-c out
                       (gethash a print-number-table)
                       (gethash b print-number-table)
                       (gethash c print-number-table)
                       (gethash 'non-candidate print-number-table)
                       (hash-table-count print-number-table)))))",
        r#"(-1 t t "(#1=(1) #2=(2))" 1 2 nil nil 2)"#,
    );
}

#[test]
fn continuous_numbering_atomic_rollback_on_error_and_unreadable() {
    // Print failure (nesting limit) must not mutate print-number-table or advance print-number-index.
    check(
        r#"(let* ((print-circle t) (print-gensym t) (print-continuous-numbering t)
                  (print-number-table (make-hash-table :test 'eq))
                  (pending (list 'p)) (g1 (make-symbol "g1")) (g2 (make-symbol "g2"))
                  (deep 'end))
             (puthash pending -7 print-number-table)
             (dotimes (_ 120) (setq deep (list deep)))
             (let ((err (condition-case nil (prin1-to-string (list g1 pending deep)) (error 'failed))))
               (list err
                     (gethash pending print-number-table)
                     (gethash g1 print-number-table)
                     (prin1-to-string g2)
                     (gethash g2 print-number-table))))"#,
        r##"(failed -7 nil "#1=#:g2" 1)"##,
    );
    // `print-unreadable-function` runs `Unreadable::Met(_)` discovery first; it must not advance numbering.
    let helper = "(defun romacs--print-unreadable (function objects escape)
                    (let ((print-unreadable-function nil) (answers nil))
                      (while objects
                        (setq answers (cons (funcall function (car objects) escape) answers)
                              objects (cdr objects)))
                      (nreverse answers)))";
    check(
        &format!(
            r#"(progn {helper}
                 (let ((print-circle t) (print-gensym t) (print-continuous-numbering t) (print-number-table nil)
                       (print-unreadable-function (lambda (_obj _noescape) "<U>"))
                       (g1 (make-symbol "g1")) (g2 (make-symbol "g2")))
                   (let ((p1 (prin1-to-string (list g1 (current-buffer) g1)))
                         (p2 (prin1-to-string g2)))
                     (list p1 p2 (gethash g1 print-number-table) (gethash g2 print-number-table)))))"#
        ),
        r##"("(#1=#:g1 <U> #1#)" "#2=#:g2" 1 2)"##,
    );
    // Error inside `print-unreadable-function` leaves table and index untouched.
    check(
        &format!(
            r#"(progn {helper}
                 (let ((print-circle t) (print-gensym t) (print-continuous-numbering t) (print-number-table nil)
                       (g1 (make-symbol "g1")) (g2 (make-symbol "g2")))
                   (let ((err (let ((print-unreadable-function (lambda (_obj _noescape) (error "boom"))))
                                (condition-case nil (prin1-to-string (list g1 (current-buffer))) (error 'aborted)))))
                     (list err print-number-table (prin1-to-string g2)))))"#
        ),
        r##"(aborted nil "#1=#:g2")"##,
    );
}

#[test]
fn print_string_properties_parity_across_encodings_and_boundaries() {
    // ASCII, unibyte with 0x80..0xbf raw bytes, and mixed-width multibyte UTF-8 + byte8.
    check(
        r#"(let ((ascii (concat (propertize "ab" 'p 1) "cd" (propertize "ef" 'q 2)))
                 (raw (concat (unibyte-string 128 160 191) (unibyte-string 200 255)))
                 (multi (concat (propertize "a" 'k 0)
                                "éλ"
                                (propertize "中😀" 'k 1)
                                (propertize "z" 'k 2)
                                (string #x3fff80)
                                (propertize "Ω" 'k 3))))
             (put-text-property 0 2 'u 'a raw)
             (put-text-property 2 5 'u 'b raw)
             (list (prin1-to-string ascii)
                   (let ((print-escape-nonascii t)) (prin1-to-string raw))
                   (equal-including-properties multi (read (prin1-to-string multi)))
                   (prin1-to-string (propertize "é中😀" 'all t))))"#,
        r##"("#(\"abcdef\" 0 2 (p 1) 4 6 (q 2))" "#(\"\\200\\240\\277\\310\\377\" 0 2 (u a) 2 5 (u b))" t "#(\"é中😀\" 0 3 (all t))")"##,
    );
}

#[test]
fn continuous_numbering_and_string_properties_scale_linearly() {
    let mut vm = Vm::new();
    let before = romacs_vm::declaration_stores();
    let got = vm.eval_source(
        r#"(let ((print-circle t) (print-gensym t) (print-continuous-numbering t) (print-number-table nil)
                 (first nil) (last nil) (first-sym nil))
             (dotimes (i 2000)
               (let* ((sym (make-symbol (format "g%d" i)))
                      (printed (prin1-to-string sym)))
                 (when (= i 0) (setq first printed first-sym sym))
                 (when (= i 1999) (setq last printed))))
             (list first last (prin1-to-string first-sym) (hash-table-count print-number-table)))"#,
    ).unwrap().display().unwrap();
    let stores = romacs_vm::declaration_stores() - before;
    assert_eq!(got, r##"("#1=#:g0" "#2000=#:g1999" "#1#" 2000)"##);
    // O(N) delta publishing: 1 store per newly numbered gensym, 0 on re-print (old O(N^2) was ~2,000,000).
    assert_eq!(stores, 2000, "expected linear declaration_stores for 2000 continuous gensyms, got {stores}");
    // Large multibyte string with boundary property runs prints exact char coordinates without allocating an offset table.
    check(
        r#"(let ((s (make-string 50000 ?λ))
                 (suffix " 0 1 (a 1) 25000 25001 (b 2) 49999 50000 (c 3))"))
             (put-text-property 0 1 'a 1 s)
             (put-text-property 25000 25001 'b 2 s)
             (put-text-property 49999 50000 'c 3 s)
             (let ((printed (prin1-to-string s)))
               (equal (substring printed (- (length printed) (length suffix))) suffix)))"#,
        "t",
    );
}
