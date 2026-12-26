//! kill-buffer over GNU's window.el, as `Fkill_buffer`: a shown buffer with
//! no previous buffers in its window gives way through
//! `replace-buffer-in-windows` (whose `switch-to-prev-buffer` asks for the
//! frame's `buffer-list`), and a sole *scratch*, its own `other-buffer`,
//! is kept.
#[path = "support/evaluator.rs"]
mod evaluator;
use evaluator::on_evaluator;
use crate::test_world::editor;

const FORM: &str = r#"(let* ((a (get-buffer-create "kl-a")))
  (set-window-buffer (selected-window) a)
  (set-window-prev-buffers nil nil)
  (list (kill-buffer a) (buffer-live-p a) (buffer-name (window-buffer))
        (progn (dolist (b (buffer-list))
                 (unless (or (equal (buffer-name b) "*scratch*") (minibufferp b) (eq (aref (buffer-name b) 0) ?\s))
                   (kill-buffer b)))
               (set-buffer "*scratch*")
               (kill-buffer "*scratch*"))
        (buffer-name)))"#;

#[test]
fn kill_buffer_replaces_windows_and_keeps_a_sole_scratch_as_gnu() {
    let expected = r#"(t nil "*scratch*" nil "*scratch*")"#;
    let mine = on_evaluator(|| {
        // GNU's batch shows no startup screen (command-line-1 under
        // `noninteractive'); a shown one is recorded first in `buffer-list'.
        let mut vm = editor((1200, 800, 20, 10), "kill-buffer");
        vm.eval_source(&format!("(prin1-to-string {FORM})")).unwrap().display().unwrap()
    });
    assert_eq!(mine, format!("{expected:?}"));
}
