;;; rmc-help-form-tests.el --- The help of a caller's `help-form'  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'rmc-test-ask)

(defconst rmc-help-form-tests--askers
  '((y-or-n-p nil "Take it?") (read-char-choice ?n "Take it?" (?y ?n)))
  "What asks with a `help-form', what it returns for `n', and its arguments.")

;; Red when a caller's `help-form' splits a window for its help.
(ert-deftest rmc-help-form-is-a-card-by-its-prompt ()
  "It moves no window, turns its pages, waits while another question asks and
goes with an answer or a quit."
  (let ((map (current-global-map)) (help-char ?\C-h) (rmc-tests--rows 2) (noninteractive nil))
    (define-key map [f9] (lambda () (interactive) (let ((help-form "Within")) (y-or-n-p "Inner?"))))
    (unwind-protect
        (pcase-dolist (`(,rmc-tests--asker ,no . ,question) rmc-help-form-tests--askers)
          (dolist (end `((?n . ,no) (?\C-g . quit)))
            (pcase-let* ((help-form '(concat "one\n" "two\nthree"))
                         (`(,answer ,before ,during ,after)
                          (apply #'rmc-tests--ask (vector 'f8 ?\C-h 'f8 ?\C-h 'f8 'f9 'f8 ?\C-h 'f8 ?y 'f8 (car end)) question))
                         (cards (mapcar #'caddr during)))
              (should (equal answer (cdr end)))
              (should (equal after before))
              (should (equal (seq-uniq (mapcar #'car during)) (list (car before))))
              (should (string-match-p "\\`one\n1/3 · C-h next" (car (nth 1 cards))))
              (should (string-match-p "\\`two\n2/3" (car (nth 2 cards))))
              (should (equal cards `(nil ,(nth 1 cards) ,(nth 2 cards) nil ("Within") ,(nth 2 cards))))
              (should-not (or rmc--asking (get-buffer " *Char Help*"))))))
      (define-key map [f9] nil))))

;; Red when a key read at once finds no help, or that splits a window.
(ert-deftest rmc-help-form-is-a-card-by-a-key-read-at-once ()
  "Also within a question whose own card shows, which is back after."
  (let ((map (current-global-map)) (show (symbol-function 'romacs-popup-show)) (help-char ?\C-h) (rmc-tests--rows 60)
        (noninteractive nil) asker shown inner)
    (define-key map [f9] (lambda () (interactive)
                           (let ((help-form "Within\nand more") (y-or-n-p-use-read-key t) (read-char-choice-use-read-key t))
                             (setq inner (condition-case nil (apply asker) (quit 'quit))))))
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-popup-show)
                   (lambda (&rest args) (prog1 (apply show args) (push (rmc-tests--state) shown)))))
          (pcase-dolist (`(,ask ,no . ,question) rmc-help-form-tests--askers)
            (dolist (end `((?n . ,no) (?\C-g . quit)))
              (setq asker (cons ask question) shown nil inner nil)
              (pcase-let ((`(,answer ,before (,outer ,back) ,after)
                           (rmc-tests--ask (vector ?? 'f8 'f9 ?\C-h (car end) 'f8 ?n) "Which?" '((?a "all" "Every one") (?n "none")))))
                (should (equal inner (cdr end)))
                (should (eq (car answer) ?n))
                (should (equal after before))
                (should (equal back outer))
                (should (member '("Within\nand more") (mapcar #'caddr shown)))
                (should (equal (seq-uniq (mapcar #'car shown)) (list (car before))))
                (should-not (or rmc--asking (get-buffer " *Char Help*") romacs-layer--question))))))
      (define-key map [f9] nil))))

(provide 'rmc-help-form-tests)
;;; rmc-help-form-tests.el ends here
