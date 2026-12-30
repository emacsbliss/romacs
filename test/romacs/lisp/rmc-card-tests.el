;;; rmc-card-tests.el --- The pages of a question's help card  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'rmc)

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

(provide 'rmc-card-tests)
;;; rmc-card-tests.el ends here
