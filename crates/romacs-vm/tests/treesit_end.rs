//! Finding the last leaf for indentation at the end of a wide C file.
#[path = "support/gnu_lisp.rs"]
mod gnu_lisp;

#[test]
fn treesit_lookup_at_end_does_not_scan_the_whole_file() {
    let mut vm = gnu_lisp::gnu_lisp(&[]);
    vm.eval_source("(require 'treesit)").unwrap();
    let mut cost = |size| {
        let text = "int x;\n".repeat(size);
        let source = format!(r#"(with-temp-buffer
          (insert {text:?})
          (let* ((parser (treesit-parser-create 'c))
                 (at-end (lambda () (treesit-node-type (treesit-node-at (point-max) parser)))))
            (unless (equal (funcall at-end) ";") (error "Wrong final leaf"))
            (let ((start (romacs-instructions)))
              (dotimes (_ 10) (funcall at-end))
              (when start (- (romacs-instructions) start)))))"#);
        let count = vm.eval_source(&source).unwrap().display().unwrap();
        (count != "nil").then(|| count.parse::<u64>().unwrap())
    };
    if let (Some(small), Some(large)) = (cost(400), cost(6400)) {
        assert!(large < 2 * small, "end lookup grew with file width: {small} -> {large}");
    }
}
