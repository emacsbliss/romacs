;;; romacs-sides-tests.el --- An outline in the room beside a page -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'romacs-markdown-mode)

;; A fence's shell comment is no place.  Replacing a view must retire
;; old click targets even if the buffer and the current row stay the same.
(ert-deftest romacs-sides-markdown-follows-imenu ()
  (with-temp-buffer
    (insert "# Start\n\n```sh\n# Hidden\n```\n\n## Αθήνα\n")
    (romacs-markdown-view-mode)
    (let* ((view (funcall romacs-sides-function (selected-window) 36))
           (index (car view)))
      (should (equal (mapcar #'car index) '("Start" "  Αθήνα")))
      (let ((ticks (romacs-sides--outline index 1 4 20)))
        (should (equal (get-text-property 0 'help-echo (cadr ticks)) "Αθήνα")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "# Replacement\n"))
      (should (equal (mapcar #'car (car (funcall romacs-sides-function (selected-window) 36))) '("Replacement"))))))

(provide 'romacs-sides-tests)
;;; romacs-sides-tests.el ends here
