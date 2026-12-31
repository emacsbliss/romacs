;;; vc-log-lanes-tests.el --- Commit topology through the stream  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'vc-log-lanes)

(defun vc-log-lanes-tests--walk (commits)
  "Each commit in COMMITS is (ID . PARENTS).  Return their rows."
  (let ((state []) rows)
    (dolist (commit commits (nreverse rows))
      (let* ((before (copy-sequence state))
             (step (vc-log-lanes-step state (car commit) (cdr commit))))
        (should (equal state before))
        (push (cdr step) rows)
        (setq state (car step))))))

(ert-deftest vc-log-lanes-joins-and-roots ()
  ;; A shared ancestor gets one lane.  A second root has no incoming edge.
  (should (equal (vc-log-lanes-tests--walk '((m a b) (b c) (a c) (c d) (d) (e)))
                 '([42 6] [3 19] [25 7] [0 19] [0 17] [16])))
  ;; Two merges with the same parents in opposite order.
  (should (equal (vc-log-lanes-tests--walk '((m x y) (x a b) (y b a) (a) (b)))
                 '([42 6] [43 15 6] [11 45 7] [17 0 3] [0 0 17]))))

(ert-deftest vc-log-lanes-octopus-and-overflow ()
  (should (equal (vc-log-lanes-tests--walk '((m a b c) (c r) (b r) (a r) (r)))
                 '([42 14 6] [3 3 19] [3 25 7] [25 12 7] [0 0 17])))
  (let* ((step (vc-log-lanes-step [] 'merge (number-sequence 1 100)))
         (full (car step))
         (other (vc-log-lanes-step full 'unrelated '(101))))
    (should (= (length full) vc-log-lanes-limit))
    (should (/= 0 (logand 64 (aref (cdr step) 0))))
    (should (equal full (car other)))
    (should (= (aref (cdr other) vc-log-lanes-limit) 80))))

(ert-deftest vc-log-lanes-filter-does-not-connect-unrelated-commits ()
  (let ((first (vc-log-lanes-step [] 'new '(hidden) t)))
    (should (equal first '([] . [80])))
    (should (equal (vc-log-lanes-step (car first) 'old nil t) '([] . [16])))))

(provide 'vc-log-lanes-tests)
;;; vc-log-lanes-tests.el ends here
