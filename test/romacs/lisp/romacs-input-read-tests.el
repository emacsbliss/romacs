;;; romacs-input-read-tests.el --- Abandoned reads  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)

(ert-deftest romacs-input-guard-abandons-only-changed-cancelled-text ()
  (require 'romacs-input-read)
  (pcase-dolist (`(,text ,cancel ,count) '(("draft" nil 0) ("draft" t 1) ("old" t 0)))
    (let ((calls 0))
      (condition-case nil
          (romacs-input--read-guard
           "old" (lambda (_) (cl-incf calls))
           (lambda (record) (funcall record text) (when cancel (signal 'quit nil))))
        (quit nil))
      (should (= calls count)))))

(provide 'romacs-input-read-tests)
;;; romacs-input-read-tests.el ends here
