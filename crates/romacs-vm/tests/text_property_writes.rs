use romacs_vm::Vm;

/// Property-change walks over runs with equal properties in alternating
/// orders do not scale linearly with run count, whether bounded by LIMIT
/// or unbounded, and LIMIT stops at the requested position.
#[test]
fn property_change_walks_stop_at_limit() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    // Sentinel runs at both ends ensure the root summary has changes so the
    // walk exercises subtree skipping (`classify_value_unlike`) rather than
    // only the root uniform shortcut.
    vm.eval_source(
        "(progn \
           (set-buffer (get-buffer-create \"limit-small\")) \
           (insert (propertize \"z\" 'p 9)) \
           (dotimes (_ 50) (insert (propertize \"a\" 'p 1 'q 2) (propertize \"b\" 'q 2 'p 1))) \
           (insert (propertize \"z\" 'p 9)) \
           (set-buffer (get-buffer-create \"limit-large\")) \
           (insert (propertize \"z\" 'p 9)) \
           (dotimes (_ 20000) (insert (propertize \"a\" 'p 1 'q 2) (propertize \"b\" 'q 2 'p 1))) \
           (insert (propertize \"z\" 'p 9)))",
    ).unwrap();
    vm.eval_source(
        "(with-current-buffer \"limit-large\" \
           (let ((got (list (next-property-change 2) (next-property-change 2 nil 3) \
                            (previous-property-change (1- (point-max))) \
                            (previous-property-change (1- (point-max)) nil (- (point-max) 2))))) \
             (unless (equal got '(40002 3 2 40001)) (error \"unexpected: %S\" got))))",
    ).unwrap();
    let mut time = |buf: &str, form: &str| (0..5).map(|_| {
        let started = std::time::Instant::now();
        vm.eval_source(&format!("(with-current-buffer \"{buf}\" (dotimes (_ 200) {form}))")).unwrap();
        started.elapsed()
    }).min().unwrap();
    for (label, form) in [
        ("next unbounded", "(next-property-change 2)"),
        ("next bounded", "(next-property-change 2 nil 3)"),
        ("previous unbounded", "(previous-property-change (1- (point-max)))"),
        ("previous bounded", "(previous-property-change (1- (point-max)) nil (- (point-max) 2))"),
    ] {
        let small = time("limit-small", form);
        let large = time("limit-large", form);
        assert!(large < small * 10, "{label}: small {small:?}, large {large:?}");
    }
}
