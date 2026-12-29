//! The rows of a change view (`lisp/vc/vc-change-rows.el`), paged through
//! before they were ever drawn, when their long paths are not shortened yet.
use super::*;

/// A view of 500 files with paths of about 140 characters in a window WIDTH pixels wide.
fn view(width: u32) -> Hosted {
    let mut h = hosted_with(Some((width, 850)));
    h.eval(r#"(progn (require 'vc-change) (delete-other-windows) (vc-change-mode)
        (setq header-line-format nil next-screen-context-lines 2)
        (let ((files (mapcar (lambda (n)
          (list :file (format "%s/file_%03d.py" (mapconcat #'identity (make-list 5 "a_directory_of_a_long_name") "/") n)
                :status 'modified :added 1 :deleted 0)) (number-sequence 0 499))))
          (vc-change-insert-files nil files (vc-change-file-rows files (romacs-fit-columns))))
        (goto-char (point-min)))"#);
    h.paint();
    h
}

/// The number of the file the window starts at after COMMAND, whole.
fn starts(h: &mut Hosted, command: &str) -> i64 {
    h.eval(&format!(
        "(progn (setq this-command '{command} last-command nil) (call-interactively '{command}))"
    ));
    h.paint();
    assert_eq!(
        h.eval("(save-excursion (goto-char (window-start)) (bolp))"),
        "t",
        "{command} starts at a row"
    );
    h.eval("(1- (line-number-at-pos (window-start)))")
        .parse()
        .unwrap()
}

/// A scroll that measured the whole paths would move by a few files, and start inside one.
#[test]
fn files_never_shown_page_back_a_window_at_a_time() {
    for width in [330, 610] {
        let mut h = view(width);
        let page: i64 = h.eval("(window-text-height)").parse().unwrap();
        assert!(page > 20);
        let mut start = starts(&mut h, "end-of-buffer");
        assert!(
            500 - start > page / 2,
            "{width}: the end shows {} of {page}",
            500 - start
        );
        for _ in 0..4 {
            let next = starts(&mut h, "scroll-down-command");
            assert!(
                (page - 4..=page).contains(&(start - next)),
                "{width}: a page back is {} of {page} rows",
                start - next
            );
            start = next;
        }
    }
}
