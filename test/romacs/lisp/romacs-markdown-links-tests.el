;;; romacs-markdown-links-tests.el --- Editing and following Markdown links  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'romacs-markdown-mode)

(ert-deftest romacs-markdown-replace-space-between-links ()
  (with-temp-buffer
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (romacs-markdown-mode)
      (insert "[a](x) ")
      (save-excursion (insert "[b](y)"))
      (font-lock-ensure)
      (execute-kbd-macro "\177")
      (font-lock-ensure)
      (execute-kbd-macro "Z")
      (should (equal (buffer-string) "[a](x)Z[b](y)")))))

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

(ert-deftest romacs-markdown-follow-email-autolink-and-local-path ()
  (with-temp-buffer
    (insert "<a@b.org> [local](a@b.org)")
    (romacs-markdown-mode)
    (let* (seen
           (romacs-markdown-follow-link-functions (list (lambda (dest) (setq seen dest)))))
      (goto-char 2)
      (romacs-markdown-follow-link)
      (should (equal seen "mailto:a@b.org"))
      (search-forward "loc")
      (romacs-markdown-follow-link)
      (should (equal seen "a@b.org")))))

;;; romacs-markdown-links-tests.el ends here
