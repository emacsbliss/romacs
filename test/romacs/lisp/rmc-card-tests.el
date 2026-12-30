;;; rmc-card-tests.el --- The pages of a question's help card  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'rmc)
(require 'romacs-popup)

(ert-deftest rmc-card-pages-have-no-empty-edge ()
  (should (equal (rmc--card-pages '("" "a" "" "b" "c" "" "" "d" "e" "") 3)
                 '(("a" "" "b") ("c") ("d" "e"))))
  (should (equal (rmc--card-pages '("a" "b" "c" "d" "e") 3) '(("a" "b" "c") ("d" "e"))))
  (should (equal (rmc--card-pages '("a" "" "") 2) '(("a")))))

;; Red when a short page pulls the row that turns the pages up.
(ert-deftest rmc-card-foot-stays-on-every-page ()
  (let ((pages '(("a" "b") ("c") ("d" "e"))))
    (dotimes (page 3)
      (let ((rows (rmc--card-page pages page 3 ??)))
        (should (= (length rows) 3))
        (should (get-text-property 0 'rmc-turn (nth 2 rows))))))
  ;; No row is made up where the card has none to spare, nor in a card of one page.
  (should (= (length (rmc--card-page '(("a" "b" "c") ("d")) 1 2 ??)) 2))
  (should (equal (rmc--card-page '(("a")) 0 5 ??) '("a"))))

;; Red when a card wider than its question touches the frame's left edge.
(ert-deftest rmc-card-keeps-the-margin-at-the-left ()
  "Unless its question is nearer the edge: then it starts with that."
  (cl-letf (((symbol-function 'romacs-popup-room) (lambda (_) '(60 . 20))))
    (pcase-dolist (`(,start . ,left) `((20 . ,romacs-layer-margin) (5 . 5)))
      (cl-letf (((symbol-function 'rmc--boxes) (lambda (_) `((,start 0 ,(+ start 20) 2)))))
        (should (equal (nth 1 (rmc--card-plan `(nil nil . ,(make-string 50 ?x)))) left))))))

;; Red when a narrow room hides a key that answers, or all of the question.
(ert-deftest rmc-narrow-question-says-every-key ()
  (let ((kinds (mapcar (lambda (key) (list key (format "kind %c" key))) (string-to-list "fvgmnace"))))
    (dolist (rows '(2 3))
      (cl-loop for columns from 24 to 60
               for said = (rmc--question "Find by kind" kinds (list columns rows))
               for shown = (rmc--refuse said t)
               do (should (string-match-p "\\`[^ \n]" said))
               do (should (rmc--fits-p shown columns rows))
               do (dolist (kind kinds) (should (string-match-p (format "\\_<%c\\_>" (car kind)) (substring shown (rmc--cursor shown)))))
               do (should (string-match-p "\\?\\(?:.help\\)? *\\'" said))))))

;; Red when a question is laid out for more columns than its box has: the rows
;; that wrap then push its last one, with the keys, out of sight.
(ert-deftest rmc-tall-question-has-the-room-of-its-box ()
  (require 'romacs-complete-panel)
  (let ((column (frame-char-width)))
    (with-temp-buffer
      (insert (rmc--question (concat "Provider error:\n" (apply #'concat (make-list 14 "  at handler (service/file.js:120:33)\n")) "Retry?")
                             '((?y "yes") (?n "no"))))
      (cl-letf (((symbol-function 'romacs--minibuffer-host) (lambda (_) (selected-frame)))
                ((symbol-function 'romacs-complete--prompt-room) (lambda (_) (* 140 column)))
                (romacs-complete-center-width 0.4))
        (let ((box (/ (romacs-complete--prompt-box (romacs-complete--measure-prompt (current-buffer) column (* 140 column)) (* 140 column) column) column)))
          (should (< box 70))
          (should (< (car (rmc--prompt-room)) box)))
        (goto-char (point-max))
        (insert (make-string 80 ?x))
        (should (> (car (rmc--prompt-room)) 80))))))

;; Red when the cut joins the start of one line to the end of another, which
;; reads as a line that was never there.
(ert-deftest rmc-tall-question-is-cut-between-lines ()
  (let* ((lines (cl-loop for i from 1 to 14 collect (format "  at step%d (file%d.js:%d)" i (* 7 i) (* 31 i))))
         (question (concat "Provider error:\n" (string-join lines "\n") "\nRetry?")))
    (cl-loop for rows from 4 to 12
             for said = (split-string (rmc--question question '((?y "yes") (?n "no")) (list 60 rows)) "\n")
             do (should (<= (length said) rows))
             do (should (member "…" said))
             do (dolist (line said) (should (or (member line lines) (string-match-p "\\`\\(?:Provider error:\\'\\|…\\'\\|Retry\\? \\)" line)))))
    ;; One long line still keeps both its ends.
    (should (string-match-p "\\`File proj[^\n]*…x*[ \n]open\\? " (rmc--question (concat "File proj" (make-string 90 ?x) " open?") '((?y "yes")) '(30 2))))))

(provide 'rmc-card-tests)
;;; rmc-card-tests.el ends here
