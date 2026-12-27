;;; romacs-mail-place-window-tests.el --- Mail left in another window  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-place-tests))

(ert-deftest romacs-mail-place-a-filter-over-a-pending-row-keeps-its-thread ()
  "The row is still to come from one index when another gives it a new date."
  (romacs-mail-place-tests--with-view 'list
    (romacs-mail-place-tests--two buffer one two)
    (setq-local romacs-list-rows-limit 50)
    (rebuild (list (car romacs-mail-place-tests--twins))
             (cl-loop for n from 1 to 100 collect (list (number-to-string (+ 220 (* n 60))) (format "m%d" n) "Middle"))
             (cdr romacs-mail-place-tests--twins))
    (romacs-mail-place-tests--settled buffer 102)
    (should-not (romacs-mail-place-tests--type "C-x o"))
    (should (romacs-list-pending-p))
    (should-not (romacs-mail-point-name))
    (let ((romacs-mail-place-tests--do
           (lambda ()
             (rebuild romacs-mail-place-tests--twins '(("110" "reply" "Re: Two" "In-Reply-To: <two@example.org>")))
             (romacs-mail-place-tests--settled buffer 2))))
      (romacs-mail-place-tests--type "/ <f8> C-g"))
    (should (equal two (romacs-mail-place-tests--here)))
    (should-not (romacs-mail-place-tests--type "d"))
    (should (equal '("reply" "two") (romacs-mail-identity-tests--tagged "deleted")))))

(provide 'romacs-mail-place-window-tests)
;;; romacs-mail-place-window-tests.el ends here
