//! Text-property primitives' change hooks and undo entries against pinned
//! GNU (insdel.c, textprop.c, undo.c): hook order, arguments and bindings,
//! character modification hooks, no-op edits, inhibited and failing hooks,
//! other buffers, strings, read-only text, the undo switches and boundaries.
use romacs_vm::Vm;

/// The calls a form enters when run COUNT times, less the loop's own.
fn calls(vm: &mut Vm, form: &str, count: usize) -> usize {
    let mut run = |body: &str| {
        let before = vm.calls_entered();
        vm.eval_source(&format!("(let ((n {count})) (while (> n 0) {body} (setq n (1- n))))")).unwrap();
        vm.calls_entered() - before
    };
    let empty = run("nil");
    run(form) - empty
}

/// Every keystroke that inserts runs the before- and after-change hooks.
/// With one function on each hook an insertion enters 4 calls: the
/// primitive, the two hooks, and the native activation that binds
/// `inhibit-modification-hooks` around the before hook (prims/change.rs);
/// the after hook runs in the primitive's own. Its Lisp wrapper entered 25.
#[test]
fn an_insertion_with_change_hooks_enters_few_calls() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    vm.eval_source("(progn (set-buffer (get-buffer-create \"change-calls\")) (setq buffer-undo-list t)
      (defun change-calls-before (_b _e) nil) (defun change-calls-after (_b _e _l) nil)
      (set (make-local-variable 'before-change-functions) (list 'change-calls-before))
      (set (make-local-variable 'after-change-functions) (list 'change-calls-after))
      (insert \"warm\"))").unwrap();
    assert_eq!(calls(&mut vm, "(insert \"a\")", 100), 400);
}

/// Under `combine-after-change-calls` a change that an overlay made since
/// keeps from being deferred runs those waiting first. Run after it, they
/// were counted from the end it moved: `(3 1 -4)`, a length below zero.
#[test]
fn a_change_beside_a_new_overlay_keeps_its_place_among_those_waiting() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    let heard = vm.eval_source("(with-temp-buffer (insert \"0123456789\") (setq heard nil)
      (set (make-local-variable 'after-change-functions) (list (lambda (b e l) (setq heard (cons (list b e l) heard)))))
      (let ((combine-after-change-calls t))
        (goto-char 3) (insert \"AB\") (make-overlay 1 2) (delete-region 6 10))
      (combine-after-change-execute)
      (list (buffer-string) heard))").unwrap();
    assert_eq!(heard.display().unwrap(), "(\"01AB2789\" ((6 6 4) (3 5 0)))");
}

/// A change that may not wait runs those waiting first, while they still
/// count from the end they were made at: its own before hooks may make the
/// overlay whose hooks it then has to run, as `sgml-electric-tag-pair-mode`'s.
#[test]
fn a_change_with_hooks_runs_those_waiting_first() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    let heard = vm.eval_source("(with-temp-buffer (insert \"0123456789\") (setq heard nil)
      (set (make-local-variable 'after-change-functions) (list (lambda (b e l) (setq heard (cons (list b e l) heard)))))
      (let ((combine-after-change-calls t))
        (goto-char 3) (insert \"AB\")
        (set (make-local-variable 'before-change-functions)
             (list (lambda (b e) (setq heard (cons 'before heard)) (overlay-put (make-overlay b e) 'modification-hooks (list #'ignore)))))
        (delete-region 6 10))
      (combine-after-change-execute)
      (list (buffer-string) (nreverse heard)))").unwrap();
    assert_eq!(heard.display().unwrap(), "(\"01AB2789\" ((3 5 0) before (6 6 4)))");
}
