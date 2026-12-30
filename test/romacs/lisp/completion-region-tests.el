;;; completion-region-tests.el --- Region transitions and placement  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Exercise the owner's transitions and key dispatch without a display.

;;; Code:

(require 'ert)
(require 'romacs-complete)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'completion-region-test-support))

(ert-deftest completion-region-queued-movement ()
  (pcase-dolist (`(,keys ,name) '(("C-n" "alpha") ("C-n C-n" "alpine") ("C-p" "alpine")))
    (romacs-capf-tests--with-source
      (insert "a")
      (execute-kbd-macro (kbd (concat "C-M-i l " keys " RET")))
      (should (equal (buffer-string) name)))))

(ert-deftest completion-region-typed-away-choice ()
  (romacs-capf-tests--with-source
    (insert "$ a")
    (setq completion-at-point-functions
          (list (lambda () (list (+ (line-beginning-position) 2) (point) '("alpha" "alpine" "atom")))))
    (execute-kbd-macro (kbd "C-M-i C-n l"))
    (save-excursion (goto-char 1) (insert "output\n"))
    (call-interactively (key-binding (kbd "RET")))
    (should (equal (buffer-string) "output\n$ al\n"))))

(ert-deftest completion-region-window-buffer-changed ()
  (romacs-capf-tests--with-source
    (insert "a")
    (execute-kbd-macro (kbd "C-M-i"))
    (romacs--run-window-change-functions)
    (should shown)
    (with-temp-buffer
      (set-window-buffer nil (current-buffer))
      (romacs--run-window-change-functions)
      (should-not shown)
      (should-not (eq (key-binding (kbd "C-n")) #'romacs-capf-next)))))

(ert-deftest completion-region-unmatched-tab ()
  (dolist (key '("TAB" "<tab>"))
    (romacs-capf-tests--with-source
      (use-local-map (define-keymap "TAB" (lambda () (interactive) (insert " tab"))))
      (insert "a")
      (execute-kbd-macro (kbd (concat "C-M-i z " key)))
      (should (equal (buffer-string) "az tab")))))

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
  (let ((completion-in-region--data (list 'new)) (completion-region--state '(shown)))
    (completion-region--finish (list 'old) 'invalid)
    (should (equal completion-region--state '(shown)))
    (should (eq (car (completion-region--next '(running) 'invalid)) 'close)))
  (dolist (trace '(((open match) (late retry) (accept nil) (timer resume) (1 take))
                   ((open match) (late retry) (post narrow) (2 expand)
                    (edited retry) (post narrow) (1 draw) (accept take))
                   ((open match) (2 expand) (edited retry) (occupied nil)
                    (post narrow) (timer nil) (edited retry) (timer resume) (0 close))
                   ((open match) (2 expand) (edited retry) (post narrow)
                    (2 draw) (displayed keep) (timer refit) (displayed keep) (accept take))))
    (let ((state '(stale)) (opening t))
      (pcase-dolist (`(,event ,expected) trace)
        (let ((next (completion-region--next state event (and (numberp event) opening))))
          (should (eq expected (car next)))
          (when next (setq state (cdr next)))
          (when (eq event 'edited) (setq opening nil)))))))

(defun completion-region-tests--return (state chosen)
  "Check Return after each prefix, including a failure that closed the card."
  (let ((step (completion-region--next state 'return)))
    (pcase (car step)
      ('pass (should-not chosen))
      ((or 'dismiss 'consume)
       (should chosen)
       (when (eq (car state) 'shown) (should (eq chosen 'missed)))
       (should (eq (car (completion-region--next (cdr step) 'return)) 'pass)))
      ((or 'take 'refresh)
       (should (stringp chosen))
       (should (equal chosen (cdr state)))
       (should (eq (eq (car step) 'take) (eq (car state) 'shown))))
      (_ (ert-fail step)))))

(defun completion-region-tests--walk (state chosen trace &optional previous)
  "Track the last visible name or refused movement independently of STATE."
  (let ((phase (car state)))
    (unless (eq phase 'running) (completion-region-tests--return state chosen))
    (when (and state (< (length trace) 6) (not (eq phase 'lost)))
      (dolist (event (if (eq phase 'running) '(done gone replaced invalid displaced pending)
                       (append '(output move typed tab)
                               (when (memq phase '(stale retrying)) '(post))
                               (when (memq phase '(stale retrying queued waiting)) '(timer delayed)))))
        (let* ((other (if (equal chosen "atom") "alpha" "atom"))
               (step (pcase event
                       ('done (completion-region--next state 'displayed (and (stringp chosen) chosen)))
                       ('gone (completion-region--next state 'displayed))
                       ('replaced (completion-region--next state 'displayed other))
                       (_ (completion-region--next state event previous))))
               (next (cdr step)) (action (car step)) (want chosen))
          (ert-info ((format "%S %S -> %S" (reverse (cons event trace)) state step))
            (pcase event
              ('typed (setq want nil))
              ('move
               (if (eq action 'use)
                   (let ((moving (cdr (completion-region--next state 'select))))
                     (setq want other next (cdr (completion-region--next moving 'selected other))))
                 (unless (eq action 'search) (setq want 'missed))))
              ((or 'gone 'replaced 'invalid) (when want (setq want 'missed)))
              ('post
               (when (stringp chosen) (should (eq action 'check)))
               (when (eq action 'narrow)
                 (let ((queue (completion-region--next next 'queued)))
                   (should (eq (car queue) 'schedule))
                   (setq next (cdr queue)))))
              ('displaced (when (eq previous 'retrying) (should-not (eq action 'retry)))))
            (when (and (memq event '(typed output delayed displaced))
                       (not (memq action '(close dismiss resume))))
              (should (eq action 'retry)))
            (completion-region-tests--walk next want (cons event trace) phase)))))))

(ert-deftest completion-region-return-traces ()
  (dolist (choice '("atom" nil))
    (completion-region-tests--walk (cons 'shown choice) choice nil)))

(provide 'completion-region-tests)
;;; completion-region-tests.el ends here
