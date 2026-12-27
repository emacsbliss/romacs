;;; treesit-motion-tests.el --- Tree-sitter sexp and list motion  -*- lexical-binding: t; -*-

;;; Commentary:

;; Check single steps so a stalled motion fails without hanging its caller.

;;; Code:

(require 'ert)
(require 'rust-ts-mode)
(require 'c-ts-mode)

(ert-deftest treesit-motion-no-matching-sexp ()
  "A missing sexp definition must stop the scan in `indent-sexp'."
  (with-temp-buffer
    (insert "fn f() {\n}\n")
    (rust-ts-mode)
    (goto-char (point-min))
    (let ((forward-sexp-function #'treesit-forward-sexp)
          (treesit-sexp-thing 'sexp))
      (should-error (forward-sexp) :type 'scan-error)
      (should-error (down-list) :type 'scan-error))))

(ert-deftest treesit-motion-empty-node ()
  "An empty node inside a C character literal cannot count as a step."
  (with-temp-buffer
    (insert "'" (unibyte-char-to-multibyte 255) "'")
    (c-ts-mode)
    (goto-char 2)
    (treesit-cycle-sexp-thing)
    (dolist (move '(forward-sexp backward-sexp forward-list backward-list))
      (should-error (funcall move) :type 'scan-error))
    (goto-char 3)
    (backward-list 2)
    (should (= (point) 2))))

(ert-deftest treesit-motion-count-past-last-sexp ()
  "A count beyond the last expression still selects the available text."
  (with-temp-buffer
    (insert "(a);\n(b)")
    (rust-ts-mode)
    (goto-char (point-min))
    (mark-sexp 9)
    (should (= (mark) (point-max)))))

(ert-deftest treesit-motion-count-past-last-child ()
  "Running out of nodes after a descent keeps the partial move."
  (with-temp-buffer
    (insert "fn f() {}")
    (rust-ts-mode)
    (goto-char (point-min))
    (treesit-cycle-sexp-thing)
    (down-list 9)
    (should (= (point) (point-max)))))

(ert-deftest treesit-motion-indent-at-end ()
  "There is no following expression to indent at the end of the buffer."
  (with-temp-buffer
    (insert "(a)")
    (rust-ts-mode)
    (prog-indent-sexp)
    (should (equal (buffer-string) "(a)"))))

;;; treesit-motion-tests.el ends here
