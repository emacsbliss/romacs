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

(ert-deftest romacs-mail-place-switching-windows-does-not-accept-a-replacement ()
  "A draw lost One in the other window.  Name Two before acting on it."
  (dolist (keys '("d" "+ h e l d RET" "k f" "RET"))
    (romacs-mail-place-tests--with-view 'list
      (romacs-mail-place-tests--two buffer two one)
      (lose one)
      (should (equal two (romacs-mail-place-tests--id (next-window))))
      (let* ((keymap-popup-backend #'keymap-popup-backend-side-window)
             (tag (pcase keys ("d" "deleted") ("k f" "flagged") ("RET" nil) (_ "held")))
             (said (romacs-mail-place-tests--type (concat "C-x o " keys))))
        (ert-info (keys)
          (when tag (should-not (romacs-mail-identity-tests--tagged tag)))
          (should (and said (string-search "another mail" said) (string-search "Two" said)))
          (should (eq buffer (window-buffer)))
          (should-not (romacs-mail-place-tests--type keys))
          (if tag (should (equal (list two) (romacs-mail-identity-tests--tagged tag)))
            (should-not (eq buffer (window-buffer)))
            (romacs-mail-place-tests--settled (window-buffer) 1)
            (should (equal two (romacs-mail-place-tests--id (selected-window))))))))))

(ert-deftest romacs-mail-place-canceling-a-filter-does-not-accept-a-replacement ()
  "One went before or during the prompt.  Switching away and back still asks."
  (dolist (when-lost '(before during))
    (romacs-mail-place-tests--with-view 'list
      (romacs-mail-place-tests--two buffer two one)
      (when (eq when-lost 'before) (lose one))
      (should-not (romacs-mail-place-tests--type "C-x o"))
      (let ((romacs-mail-place-tests--do (lambda () (lose one))))
        (romacs-mail-place-tests--type (if (eq when-lost 'before) "/ C-g" "/ <f8> C-g")))
      (should (equal two (romacs-mail-place-tests--here)))
      (let ((said (romacs-mail-place-tests--type "C-x o C-x o d")))
        (ert-info ((symbol-name when-lost))
          (should-not (romacs-mail-identity-tests--tagged "deleted"))
          (should (and said (string-search "another mail" said) (string-search "Two" said)))
          (should-not (romacs-mail-place-tests--type "d"))
          (should (equal (list two) (romacs-mail-identity-tests--tagged "deleted"))))))))

(ert-deftest romacs-mail-place-taking-a-filter-accepts-the-restored-row ()
  "The user takes the list with Two selected after One disappeared."
  (romacs-mail-place-tests--with-view 'list
    (romacs-mail-place-tests--two buffer two one)
    (lose one)
    (should-not (romacs-mail-place-tests--type "C-x o / RET d"))
    (should (equal (list two) (romacs-mail-identity-tests--tagged "deleted")))))

(ert-deftest romacs-mail-place-the-filter-answers-in-the-window-that-asked ()
  "The user left that window before the answer.  Its new row is intentional."
  (romacs-mail-place-tests--holding
    (split-window)
    (filter "subject:two")
    (should-not (romacs-mail-place-tests--type "C-x o"))
    (answer 0)
    (should-not (romacs-mail-place-tests--type "C-x o d"))
    (should (equal (list two) (romacs-mail-identity-tests--tagged "deleted")))))

(ert-deftest romacs-mail-place-a-replacement-that-went-can-be-clicked ()
  "Two draws leave the other window back on its mail before the click."
  (romacs-mail-place-tests--with-view 'thread
    (let ((window (cadr (romacs-mail-place-tests--two buffer two one))))
      (dolist (id (list two one))
        (romacs-mail-place-tests--put window id)
        (romacs-mail-show--render)
        (should (equal id (romacs-mail-place-tests--id window))))
      (romacs-mail-place-tests--click window two)
      (should-not (romacs-mail-place-tests--type "d"))
      (should (equal (list two) (romacs-mail-identity-tests--tagged "deleted"))))))

(provide 'romacs-mail-place-window-tests)
;;; romacs-mail-place-window-tests.el ends here
