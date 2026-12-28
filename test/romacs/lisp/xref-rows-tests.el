;;; xref-rows-tests.el --- Rows of an xref buffer  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(require 'xref)

(ert-deftest xref-rows-wrap-under-their-text ()
  "A wrapped row goes on past its group's line numbers, whose text is as it was."
  (let ((file (make-temp-file "xref-rows" nil ".txt" (concat "    (foo) and foo\n" (make-string 9 ?\n) "foo\n")))
        (inhibit-message t))
    (unwind-protect
        (save-window-excursion
          (xref--show-xref-buffer (lambda () (xref-matches-in-files "foo" (list file))) nil)
          (with-current-buffer xref-buffer-name
            (should (equal (concat file "\n 1:    (foo) and foo\n11:foo\n") (buffer-string)))
            (goto-char (point-min))
            (while (search-forward "foo" nil t)
              (should (equal "   " (get-char-property (match-beginning 0) 'wrap-prefix)))
              ;; Text copied from here would take a text property along.
              (should-not (get-text-property (match-beginning 0) 'wrap-prefix)))))
      (when (get-buffer xref-buffer-name) (kill-buffer xref-buffer-name))
      (delete-file file))))

;;; xref-rows-tests.el ends here
