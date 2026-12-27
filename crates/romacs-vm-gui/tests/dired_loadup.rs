//! Dired in a `--loadup` session is GNU's dired.el: `m` marks a file and
//! `C` copies it through `dired-mode-map`, and the copy's line joins the
//! read-only listing.
#[path = "support/evaluator.rs"]
mod evaluator;
use evaluator::on_evaluator;
use crate::test_world::editor;

/// The bench's 3.2/3.3 steps, with dired.el loaded first as eshell, vc or
/// an init loads it: in a directory's Dired buffer, `m` on
/// README.md, then `C` to README.copy.md (the prompt answered by
/// `read-file-name`), as commands the buffer's keys reach. GNU's map
/// suppresses self-insertion, so a letter it binds (`y`) runs its command.
const FORM: &str = r#"(let* ((dir (file-name-as-directory (make-temp-file "dired-copy" t)))
       (source (expand-file-name "README.md" dir))
       (target (expand-file-name "README.copy.md" dir))
       (reader (symbol-function 'read-file-name)))
  (unwind-protect
      (progn
        (require 'dired)
        (with-temp-file source (insert "tally\n"))
        (with-current-buffer (dired-noselect dir)
          (dired-goto-file source)
          (call-interactively (key-binding "m"))
          (let ((marked (dired-get-marked-files t)))
            (fset 'read-file-name (lambda (&rest _) target))
            (call-interactively (key-binding "C"))
            (list (key-binding "m") (key-binding "C") (key-binding "y")
                  (substring-no-properties (substitute-command-keys "\\[revert-buffer]"))
                  marked
                  (with-temp-buffer (insert-file-contents target) (buffer-string))
                  (and (dired-goto-file target) t)
                  buffer-read-only))))
    (fset 'read-file-name reader)
    (delete-directory dir t)))"#;

#[test]
fn dired_marks_and_copies_through_gnu_dired_mode_map() {
    let expected = r#"(dired-mark dired-do-copy dired-show-file-type "g" ("README.md") "tally
" t t)"#;
    let mine = on_evaluator(|| {
        let mut vm = editor((1200, 800, 20, 10), "dired");
        vm.eval_source(&format!("(prin1-to-string {FORM})")).unwrap().display().unwrap()
    });
    assert_eq!(mine, format!("{expected:?}"));
}
