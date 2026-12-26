//! A resize before any key reaches the command loop still runs
//! `window-size-change-functions`, once, from the repaint's redisplay: the
//! session installs window.c's change functions (lisp/vm/window-change.el)
//! itself rather than waiting for the command loop's first key.
#[path = "support/evaluator.rs"]
mod evaluator;
use evaluator::on_evaluator;
use romacs_vm_gui::startup;
use crate::test_world::session;

fn size_calls_after_an_early_resize() -> String {
    on_evaluator(|| {
        let (mut vm, started) = session((1200, 800, 20, 10), "resize-loadup");
        startup::finish_loadup(&mut vm, &started).unwrap();
        vm.frame_snapshot(1200, 800).unwrap();
        vm.eval_source("(progn (defvar resize-log nil) \
                        (set-default 'window-size-change-functions (list (lambda (f) (setq resize-log (cons (framep f) resize-log))))))").unwrap();
        vm.set_frame_geometry(1000, 600, 20, 10).unwrap();
        vm.frame_snapshot(1000, 600).unwrap();
        vm.frame_snapshot(1000, 600).unwrap();
        vm.eval_source("(prin1-to-string resize-log)").unwrap().display().unwrap()
    })
}

#[test]
fn a_resize_before_the_first_key_runs_the_size_functions_once() {
    assert_eq!(size_calls_after_an_early_resize(), "\"(t)\"", "--loadup");
}
