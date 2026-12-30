;;; rmc-card-tests.el --- The pages of a question's help card  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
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

(provide 'rmc-card-tests)
;;; rmc-card-tests.el ends here
