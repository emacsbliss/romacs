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
      (should-error (funcall move) :type 'scan-error))))

;;; treesit-motion-tests.el ends here
