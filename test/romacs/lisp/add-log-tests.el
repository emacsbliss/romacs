;;; add-log-tests.el --- Editing a change log -*- lexical-binding: t; -*-

(require 'ert)
(require 'add-log)

(ert-deftest add-log-kill-line-takes-trailing-blanks-with-their-newline ()
  ;; `kill-line' keeps the newline where trailing blanks are shown, and
  ;; the display shows none.
  (with-temp-buffer
    (change-log-mode)
    (insert "\t* file.el: Change.  \n\tMore.")
    (goto-char (point-min))
    (search-forward "Change.")
    (kill-line)
    (should (equal (buffer-string) "\t* file.el: Change.\tMore."))))

(provide 'add-log-tests)
;;; add-log-tests.el ends here
