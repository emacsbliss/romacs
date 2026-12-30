;;; rmc-tests.el --- The help of a multiple choice question  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Keys go through the real reader, and the help shows in a real child
;; frame, which a batch Romacs makes once it has a maker of frames.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'rmc)
(require 'romacs-popup)

(defconst rmc-tests--choices
  '((?a "all" "Every one of them") (?n "none" "Leave them as they are")))

(defun rmc-tests--cards ()
  "The texts of the cards that show."
  (mapcar (lambda (layer) (with-current-buffer (plist-get layer :buffer) (buffer-string)))
          (seq-filter (lambda (layer) (eq (plist-get layer :kind) 'card)) (romacs-layers))))

(defun rmc-tests--state ()
  "The windows' places, the selected one, and the cards' texts."
  (list (mapcar #'window-edges (window-list nil 'no-minibuffer)) (selected-window) (rmc-tests--cards)))

(defun rmc-tests--ask (keys &rest question)
  "Type KEYS at QUESTION, the arguments of `read-multiple-choice'.
Return (ANSWER BEFORE DURING AFTER), the last three `rmc-tests--state':
DURING those at each <f8>, the oldest first."
  (let ((map (make-sparse-keymap)) (old (current-global-map)) answer before during)
    (set-keymap-parent map old)
    (define-key map [f7] (lambda () (interactive)
                           (setq answer (condition-case nil (apply #'read-multiple-choice question) (quit 'quit)))))
    (define-key map [f8] (lambda () (interactive) (push (rmc-tests--state) during)))
    (save-window-excursion
      (delete-other-windows)
      (split-window-right)
      (setq before (rmc-tests--state))
      (cl-letf (((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'frame-creation-function) #'romacs--create-frame))
        (unwind-protect
            (progn (use-global-map map)
                   (execute-kbd-macro (vconcat [f7] keys)))
          (use-global-map old)))
      (list answer before (nreverse during) (rmc-tests--state)))))

(ert-deftest rmc-help-moves-no-window ()
  "`?' explains the choices over the windows, which keep their places, the
question open; the answer or a quit takes the help away."
  (dolist (end '((?n . (?n "none" "Leave them as they are")) (?\C-g . quit) (escape . quit)))
    (pcase-let ((`(,answer ,before (,asked ,during) ,after)
                 (rmc-tests--ask (vector 'f8 ?? 'f8 (car end)) "Which?" rmc-tests--choices)))
      (should (equal (car during) (car before)))
      (should (eq (nth 1 during) (nth 1 asked)))
      (should (equal (length (nth 2 during)) 1))
      (should (string-match-p "a +all +Every one of them\nn +none +Leave them as they are" (car (nth 2 during))))
      (should (equal answer (cdr end)))
      (should (equal after before)))))

(ert-deftest rmc-help-longer-than-its-card-turns ()
  "The help key brings each page in turn, of the choices or a caller's text,
and the last row names it.  A frame of a batch Romacs holds two rows."
  (cl-flet ((pages (key &rest question)
              (mapcar (lambda (state) (car (nth 2 state)))
                      (nth 2 (apply #'rmc-tests--ask (vector 'f8 key 'f8 key 'f8 key 'f8 ?n) question)))))
    (should (equal (cdr (pages ?? "Which?" '((?a "all") (?n "none") (?s "some"))))
                   '("a  all\n1/3 · ? next" "n  none\n2/3 · ? next" "s  some\n3/3 · ? first")))
    ;; Asked for at once, the help shows before a key, and `?' is no help key.
    (let ((help-char ?\C-h))
      (should (equal (pages ?\C-h "Which?" rmc-tests--choices "one\ntwo\nthree" "*Rmc Help*")
                     '("one\n1/3 · C-h next" "two\n2/3 · C-h next" "three\n3/3 · C-h first" "one\n1/3 · C-h next"))))))

(ert-deftest rmc-help-goes-with-a-key-read-at-once ()
  "With `read-char-choice-use-read-key' too, a quit takes the help away."
  (let ((read-char-choice-use-read-key t))
    (dolist (end '((?n . (?n "none" "Leave them as they are")) (?\C-g . quit) (?\e . quit)))
      (pcase-let ((`(,answer ,before ,_ ,after) (rmc-tests--ask (vector ?? (car end)) "Which?" rmc-tests--choices)))
        (should (equal answer (cdr end)))
        (should (equal after before))
        (should-not (get-buffer "*Multiple Choice Help*"))))))

(provide 'rmc-tests)
;;; rmc-tests.el ends here
