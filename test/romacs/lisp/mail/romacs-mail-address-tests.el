;;; romacs-mail-address-tests.el --- Recipient completion -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-mail-address)

(ert-deftest romacs-mail-address-completes-a-person-as-one-entry ()
  "Offer the address unchanged for a name or exact match, even with query punctuation."
  (with-temp-buffer
    (insert "To: \"Doe, Ann\" <a@example.org>, (HQ), b@example.org\n\n")
    (search-backward "(HQ)")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_ table _pred _match initial &rest _)
                 (should (equal initial "(HQ)"))
                 (with-temp-buffer
                   (let* ((completion-styles nil)
                          (address "jk@example.org")
                          (person (romacs-agent-rpc-object "name" "Jan \"Jo\" (HQ)" "address" address))
                          (inputs (list "\"Jo" address initial)))
                     (setq romacs-mail-find--people (make-hash-table :test #'equal))
                     (dolist (typed inputs)
                       (puthash (cons nil typed) (vector person) romacs-mail-find--people))
                     (let ((found (mapcar (lambda (typed)
                                            (car (completion-all-completions typed table nil (length typed))))
                                          inputs)))
                       (should (equal found (list address address address)))
                       (car (last found))))))))
      (funcall (romacs-mail-address-at-point)))
    (should (equal (buffer-string)
                   "To: \"Doe, Ann\" <a@example.org>, \"Jan \\\"Jo\\\" (HQ)\" <jk@example.org>, b@example.org\n\n"))))

(provide 'romacs-mail-address-tests)
;;; romacs-mail-address-tests.el ends here
