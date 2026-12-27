//! Which windows simple.el's pre-redisplay dispatcher reaches on a frame.
use romacs_vm::Vm;
include!("support/eval.rs");
#[path = "support/gnu_lisp.rs"]
mod gnu_lisp;

fn frame(vm: &mut Vm, change: &str, observe: &str) -> String {
    vm.eval_source(change).unwrap();
    vm.frame_snapshot(800, 600).unwrap();
    eval_display(vm, observe).unwrap()
}

#[test]
fn an_unrelated_hook_needs_no_dispatch_until_its_window_changes() {
    let mut vm = gnu_lisp::gnu_lisp(&[]);
    let setup = r#"(progn
        (defvar seen nil)
        (defun note-window (w) (push (if (eq w (selected-window)) 'here 'there) seen))
        (advice-add 'romacs--pre-redisplay :before (lambda (_) (push 'dispatch seen)))
        (set-window-buffer (split-window) (get-buffer-create "other"))
        (with-current-buffer "other" (add-hook 'pre-redisplay-functions #'note-window nil t)))"#;
    assert_eq!(frame(&mut vm, setup, "seen"), "(there dispatch)");
    assert_eq!(frame(&mut vm, "(setq seen nil)", "seen"), "nil");
    assert_eq!(frame(&mut vm, r#"(with-current-buffer "other" (insert "x"))"#, "seen"), "(there dispatch)");
    let add = "(progn (setq seen nil) (add-hook 'pre-redisplay-functions #'note-window nil t))";
    assert_eq!(frame(&mut vm, add, "seen"), "(here dispatch)");
    vm.eval_source("(remove-hook 'pre-redisplay-functions #'note-window t)").unwrap();
    let advise = "(progn (setq seen nil) (advice-add 'redisplay--update-region-highlight :before #'note-window))";
    assert_eq!(frame(&mut vm, advise, "seen"), "(here dispatch)");
}

#[test]
fn a_custom_dispatcher_runs_even_without_window_hooks() {
    let mut vm = gnu_lisp::gnu_lisp(&[]);
    let setup = "(progn (setq pre-redisplay-functions nil)
        (defvar seen nil)
        (defun note-dispatch (windows) (push windows seen)))";
    frame(&mut vm, setup, "nil");
    let advise = "(advice-add 'redisplay--pre-redisplay-functions :before #'note-dispatch)";
    assert_eq!(frame(&mut vm, advise, "seen"), "(nil)");
    let replace = "(progn (advice-remove 'redisplay--pre-redisplay-functions #'note-dispatch)
        (fset 'redisplay--pre-redisplay-functions #'note-dispatch))";
    assert_eq!(frame(&mut vm, replace, "seen"), "(nil nil)");
    assert_eq!(frame(&mut vm, "(setq pre-redisplay-function #'note-dispatch)", "seen"), "(nil nil nil)");
}

#[test]
fn region_overlays_follow_both_views_of_an_unselected_buffer() {
    let mut vm = gnu_lisp::gnu_lisp(&[]);
    let setup = r#"(progn
        (setq redisplay-highlight-region-function #'redisplay--highlight-overlay-function
              highlight-nonselected-windows t transient-mark-mode t)
        (set-window-buffer (split-window) (get-buffer-create "marked"))
        (with-current-buffer "marked" (insert "abcdef") (set-mark 2) (setq mark-active t))
        (defvar views (get-buffer-window-list "marked"))
        (push (split-window (car views)) views)
        (set-window-point (car views) 4)
        (set-window-point (cadr views) 6)
        (defun bounds (w)
          (let ((o (window-parameter w 'internal-region-overlay)))
            (and (overlayp o) (overlay-buffer o) (list (overlay-start o) (overlay-end o))))))"#;
    let regions = "(mapcar #'bounds views)";
    assert_eq!(frame(&mut vm, setup, regions), "((2 4) (2 6))");
    let move_mark = r#"(with-current-buffer "marked" (set-mark 3) (insert "x"))"#;
    assert_eq!(frame(&mut vm, move_mark, regions), "((3 4) (3 6))");
    let clear = r#"(with-current-buffer "marked" (setq mark-active nil) (insert "y"))"#;
    assert_eq!(frame(&mut vm, clear, regions), "(nil nil)");
}
