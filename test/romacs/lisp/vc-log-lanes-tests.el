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
                 '([42 6] [43 12 6] [11 45 7] [17 0 3] [0 0 17]))))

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

(defun vc-log-lanes-tests--history (seed)
  "A reproducible topological walk with joins, disconnected tips and roots."
  (let ((commits nil))
    (dotimes (id 85)
      (let (parents)
        (dotimes (_ (if (zerop id) 0 (% seed 4)))
          (setq seed (% (+ 12345 (* 1103515245 seed)) 2147483648))
          (push (% seed id) parents))
        (push (cons id (delete-dups parents)) commits)
        (setq seed (% (+ 12345 (* 1103515245 seed)) 2147483648))))
    commits))

(ert-deftest vc-log-lanes-parent-invariants ()
  (dotimes (seed 8)
    (let ((state []))
      (dolist (entry (vc-log-lanes-tests--history seed))
        (let* ((step (vc-log-lanes-step state (car entry) (cdr entry)))
               (next (car step)) (row (cdr step)))
          (should (equal (sort (delq nil (append next nil)) #'<)
                         (sort (delete-dups (append (cdr entry) (remove (car entry) (delq nil (append state nil))))) #'<)))
          (dotimes (i (length row))
            (let ((mask (aref row i)))
              (when (and (/= 0 (logand mask 2)) (/= 0 (logand mask 60)))
                (should (member (aref next i) (cdr entry))))
              (when (> i 0)
                (should (eq (zerop (logand 4 mask)) (zerop (logand 8 (aref row (1- i)))))))))
          (setq state next)))
      (should (equal state [])))))

(ert-deftest vc-log-lanes-every-batch-boundary ()
  (require 'vc-log-graph)
  (let ((entries (mapcar (lambda (item) (list (car item) (cdr item)))
                         (vc-log-lanes-tests--history 13))))
    (cl-flet ((rows (cut)
                (let ((feed (vc-log-graph--feed-make)))
                  (vc-log-graph--feed-add feed (seq-take entries cut))
                  (vc-log-graph--feed-add feed (nthcdr cut entries))
                  (should (equal (vc-log-graph--feed-lanes feed) []))
                  (vc-log-graph--feed-lines feed))))
      (let ((whole (rows 0)))
        (dotimes (cut (length entries)) (should (equal whole (rows (1+ cut)))))))))

(ert-deftest vc-log-sparse-links-only-real-neighbours ()
  (require 'vc-log-track)
  (let ((middle '(:id "b" :parents ("c" "d"))))
    (should (= (vc-log-track--sparse '(:parents ("b")) middle '(:id "d")) 35))
    (should (= (vc-log-track--sparse '(:parents ("a")) middle '(:id "e")) 96))))

(ert-deftest vc-log-joined-nodes-copy-as-plain-text ()
  (require 'vc-log-graph)
  (with-temp-buffer
    (vc-log-graph-mode)
    (let ((inhibit-read-only t))
      (insert (vc-log-graph--graph [42 6] 2) " \uF400 beta\n"
              (vc-log-graph--graph [3 19] 2) " fix"))
    (should (equal (buffer-substring-no-properties 1 3) "\uF5FD╮"))
    (should (equal (filter-buffer-substring 1 (point-max)) "o╮   beta\n│* fix"))
    (let ((romacs-icons-ascii t))
      (should (equal (vc-log-graph--graph [42 6] 2) "o+"))
      (should (equal (vc-log-graph--graph [3 19] 2) "|*")))))

(ert-deftest vc-log-range-caps-a-shared-parent-at-its-last-child ()
  (require 'vc-log-graph)
  (with-temp-buffer
    (let ((feed (vc-log-graph--feed-make :origins (make-vector vc-log-lanes-limit nil))))
      (vc-log-graph--feed-add feed '((m (missing side)) (side (tip missing))))
      (vc-log-graph--feed-add feed '((tip (old)) (old ())))
      (vc-log-graph--ended feed nil)
      (should (equal vc-log-track-caps '((0 . 1)))))))

(provide 'vc-log-lanes-tests)
;;; vc-log-lanes-tests.el ends here
