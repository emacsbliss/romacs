;;; completion-region-tests.el --- Region transitions and placement  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Drive the session's transitions without a display or a running command.

;;; Code:

(require 'ert)
(require 'romacs-complete)

(ert-deftest romacs-capf-refit-keeps-side-while-a-row-fits ()
  (let ((romacs-capf--window (selected-window)) romacs-capf--side
        (line (frame-char-height)) (border (romacs-popup-padding 'card)) bottom)
    (cl-letf (((symbol-function 'romacs-capf--bounds) (lambda () (list 20 500 bottom)))
              ((symbol-function 'romacs-chrome-top) (lambda (&rest _) 0))
              ((symbol-function 'romacs-chrome-bottom) (lambda (&rest _) 600)))
      (setq bottom (- 600 (* 2 border) line) romacs-capf--side 'below)
      (should (= (nth 3 (romacs-capf--room)) 1))
      (should (eq romacs-capf--side 'below))
      (setq bottom (1+ bottom))
      (should (romacs-capf--room))
      (should (eq romacs-capf--side 'above)))))

(ert-deftest completion-region-traces ()
  (let ((old (list 'session)) (new (list 'session)))
    (should (equal (completion-region--next 'shown 'invalid nil new old) '(shown)))
    (should (equal (completion-region--next 'running 'invalid nil new new) '(stale . close))))
  (dolist (trace '(((open match) (late retry) (accept nil) (timer resume) (1 take))
                   ((open match) (late retry) (post check) (2 expand)
                    (edited retry) (post check) (1 draw) (accept take))
                   ((open match) (2 expand) (edited retry) (occupied nil)
                    (post check) (timer nil) (edited retry) (timer resume) (0 close))
                   ((open match) (2 expand) (edited retry) (post check)
                    (2 draw) (displayed keep) (timer refit) (displayed keep) (accept take))))
    (let ((phase 'stale) (opening t))
      (pcase-dolist (`(,event ,expected) trace)
        (let ((next (completion-region--next phase event opening)))
          (should (eq expected (cdr next)))
          (setq phase (car next))
          (when (eq event 'edited) (setq opening nil)))))))

(provide 'completion-region-tests)
;;; completion-region-tests.el ends here
