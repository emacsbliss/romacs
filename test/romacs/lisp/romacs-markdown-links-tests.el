;;; romacs-markdown-links-tests.el --- Editing and following Markdown links  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'romacs-markdown-mode)

(ert-deftest romacs-markdown-link-edit-detects-changes-during-prompt ()
  (with-temp-buffer
    (insert "See [a](x)")
    (romacs-markdown-mode)
    (goto-char 6)
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt initial)
                 (if (equal initial "x")
                     (progn (goto-char 1) (insert "NOTE ") "y")
                   initial))))
      (should-error (romacs-markdown-insert-link) :type 'user-error))
    (should (equal (buffer-string) "NOTE See [a](x)"))))

;;; romacs-markdown-links-tests.el ends here
