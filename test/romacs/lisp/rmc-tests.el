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

(defvar rmc-tests--rows 100
  "The rows a card has room for under a question at the frame's top.
A batch frame, 25 pixels high, has none.")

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
                ((symbol-function 'frame-creation-function) #'romacs--create-frame)
                ((symbol-function 'romacs-chrome-bottom)
                 (lambda (&rest _) (+ (romacs-chrome-top) (* 2 romacs-floater-card-gap) (* 2 (romacs-popup--padding 'card)) rmc-tests--rows))))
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

(defun rmc-tests--pages (key &rest question)
  "The card's texts at QUESTION, each after one more KEY, up to an answer."
  (mapcar (lambda (state) (car (nth 2 state)))
          (nth 2 (apply #'rmc-tests--ask (vector 'f8 key 'f8 key 'f8 key 'f8 key 'f8 ?n) question))))

(defun rmc-tests--turns (pages key said)
  "Check that PAGES say SAID in order, count and name KEY, then start again."
  (cl-loop for page in pages for text in said for n from 1
           do (should (string-search text page))
           do (should (string-search (format "%d/%d" n (length said)) page))
           do (should (string-search (key-description (vector key)) page)))
  (should (equal (nth (length said) pages) (car pages))))

(ert-deftest rmc-help-longer-than-its-card-turns ()
  "The key a card names brings the rest, of the choices or a caller's text,
in the minibuffer and in a dialog, where a click asked."
  (let ((help-char ?\C-h) (rmc-tests--rows 2) (said '("one" "two" "three")))
    (rmc-tests--turns (cdr (rmc-tests--pages ?? "Which?" '((?a "one") (?n "two") (?s "three")))) ?? said)
    (dolist (use-dialog-box-override '(nil t))
      (rmc-tests--turns (rmc-tests--pages ?\C-h "Which?" rmc-tests--choices "one\ntwo\nthree" "*Rmc Help*") ?\C-h said))))

(ert-deftest rmc-help-goes-with-a-key-read-at-once ()
  "With `read-char-choice-use-read-key' too, a quit takes the help away."
  (let ((read-char-choice-use-read-key t) (show (symbol-function 'romacs-popup-show)) shown)
    (dolist (end '((?n . (?n "none" "Leave them as they are")) (?\C-g . quit) (?\e . quit)))
      (setq shown nil)
      (cl-letf (((symbol-function 'romacs-popup-show)
                 (lambda (&rest args) (apply show args) (push (rmc-tests--cards) shown))))
        (pcase-let ((`(,answer ,before ,_ ,after) (rmc-tests--ask (vector ?? (car end)) "Which?" rmc-tests--choices)))
          (should (string-search "Every one of them" (caar shown)))
          (should (equal answer (cdr end)))
          (should (equal after before))
          (should-not (get-buffer "*Multiple Choice Help*")))))))

(ert-deftest rmc-escape-can-answer-and-control-g-cannot ()
  (dolist (read-char-choice-use-read-key '(nil t))
    (should (equal (car (rmc-tests--ask [escape] "Which?" '((?\e "leave") (?n "none")))) '(?\e "leave")))
    (should (eq (car (rmc-tests--ask [?\C-g] "Which?" '((?\C-g "bell") (?n "none")))) 'quit))))

(ert-deftest rmc-help-belongs-to-its-question ()
  "A question within another, a buffer of the help's name and a buffer
killed by hand leave each other's help alone."
  (let ((mine (get-buffer-create "*Rmc Help*")) inner)
    (unwind-protect
        (let ((map (current-global-map)))
          (define-key map [f9] (lambda () (interactive)
                                 (setq inner (read-multiple-choice "Inner?" '((?i "inside") (?x "other")) nil "*Rmc Help*"))))
          (define-key map [f10] (lambda () (interactive)
                                  (mapc #'kill-buffer (seq-filter (lambda (b) (buffer-local-value 'rmc--card b)) (buffer-list)))))
          (with-current-buffer mine (insert "kept"))
          (pcase-let ((`(,answer ,_ (,outer ,within ,back ,again) ,_)
                       (rmc-tests--ask [f8 f9 f8 ?i f8 f10 ?\C-h f8 ?a] "Outer?" rmc-tests--choices nil "*Rmc Help*")))
            (should (equal (car answer) ?a))
            (should (equal (car inner) ?i))
            (should (string-search "Every one" (car (nth 2 outer))))
            (should (equal (length (nth 2 within)) 1))
            (should (string-search "inside" (car (nth 2 within))))
            (should-not (nth 2 back))
            (should (equal (nth 2 again) (nth 2 outer))))
          (should (equal (with-current-buffer mine (buffer-string)) "kept")))
      (define-key (current-global-map) [f9] nil)
      (define-key (current-global-map) [f10] nil)
      (kill-buffer mine))))

(ert-deftest rmc-question-read-at-once-shows-over-a-prompt ()
  "Asked while a prompt is open, a question shows until its key comes."
  (let ((map (current-global-map)) (show (symbol-function 'romacs-popup-show)) shown inner)
    (cl-flet ((texts () (mapcar (lambda (layer) (with-current-buffer (plist-get layer :buffer) (buffer-string))) (romacs-layers))))
      (define-key map [f9] (lambda () (interactive)
                             (let ((read-char-choice-use-read-key t))
                               (setq inner (condition-case nil (read-multiple-choice "Inner?" rmc-tests--choices) (quit 'quit))))))
      (unwind-protect
          (cl-letf (((symbol-function 'romacs-popup-show) (lambda (&rest args) (apply show args) (push (texts) shown))))
            (dolist (end `((?n . ,(cadr rmc-tests--choices)) (?\C-g . quit)))
              (setq shown nil)
              (pcase-let ((`(,answer ,_ (,back) ,_) (rmc-tests--ask (vector 'f9 ?? ?x (car end) 'f8 ?a) "Outer?" rmc-tests--choices)))
                (should (equal inner (cdr end)))
                (should (eq (car answer) ?a))
                (should-not (nth 2 back)))
              (should (length= shown 2))
              (dolist (texts shown)
                (should (= (seq-count (lambda (text) (string-search "Inner?" text)) texts) 1)))
              (should-not (texts))))
        (define-key map [f9] nil)))))

(ert-deftest rmc-card-covers-a-waiting-prompt-but-no-question ()
  "The card's side and rows, 25 pixels each with 24 round them."
  (pcase-dolist (`(,top ,bottom ,prompt ,floor ,rows ,place)
                 '((121 191 nil 690 2 (t . 18))
                   (121 191 (15 68 635 113) 690 40 (t . 18))
                   ;; No side has two rows clear of the prompt: over it.
                   (121 191 (15 68 635 113) 230 9 (nil . 2))
                   (121 166 (15 68 635 113) 230 2 (nil . 2))
                   (55 100 (15 120 635 165) 230 9 (t . 2))
                   ;; Above the question where that is clear of it.
                   (250 320 (15 68 635 113) 330 9 (nil . 4))
                   (250 320 nil 330 9 (nil . 7))
                   ;; Too low a frame for two rows, then for one.
                   (55 125 nil 192 9 (t . 1))
                   (55 125 nil 160 9 nil)))
    (should (equal (rmc--card-place (list 200 top 624 bottom) prompt (cons 43 floor) 24 25 rows) place))))

(ert-deftest rmc-help-that-cannot-show-leaves-nothing ()
  "The question is still answered, and no buffer or hook stays."
  (let ((hooks (lambda () (list (length (buffer-list)) window-size-change-functions minibuffer-setup-hook
                                (bound-and-true-p romacs-echo-area-functions))))
        before)
    (rmc-tests--ask [?n] "Which?" rmc-tests--choices)
    (setq before (funcall hooks))
    (dolist (read-char-choice-use-read-key '(nil t))
      (cl-letf (((symbol-function 'romacs-popup-show) (lambda (&rest _) (error "No card"))))
        (ignore-errors (rmc-tests--ask [?? ?n] "Which?" rmc-tests--choices)))
      (should (equal (funcall hooks) before)))))

(provide 'rmc-tests)
;;; rmc-tests.el ends here
