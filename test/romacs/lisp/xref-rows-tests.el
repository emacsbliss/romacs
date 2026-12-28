;;; xref-rows-tests.el --- Rows of an xref buffer  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(require 'xref)

(ert-deftest xref-rows-hide-an-indent-that-an-edit-keeps ()
  "A row is cut and shows no indent, and its line is edited with the indent it has."
  (let* ((file (make-temp-file "xref-rows" nil ".txt" "      (foo) and (foo)\n  foo\n"))
         (find-file-hook nil) (create-lockfiles nil) (inhibit-message t)
         (shown (lambda (from) (goto-char (point-min)) (search-forward from)
                  (not (invisible-p (match-beginning 0))))))
    (unwind-protect
        (save-window-excursion
          (xref--show-xref-buffer (lambda () (xref-matches-in-files " *foo" (list file))) nil)
          (with-current-buffer xref-buffer-name
            (should truncate-lines)
            (should-not (funcall shown "     ("))
            ;; Blanks that are of the match show.
            (should (funcall shown "  foo"))
            (xref-change-to-xref-edit-mode)
            (should (funcall shown "     ("))
            (search-forward "and")
            (replace-match "or" t t))
          (with-current-buffer (find-buffer-visiting file)
            (should (equal "      (foo) or (foo)\n  foo\n" (buffer-string)))))
      (when-let* ((buffer (find-buffer-visiting file)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (when (get-buffer xref-buffer-name) (kill-buffer xref-buffer-name))
      (delete-file file))))

;;; xref-rows-tests.el ends here
