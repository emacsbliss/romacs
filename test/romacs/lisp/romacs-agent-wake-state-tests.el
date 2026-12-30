;;; romacs-agent-wake-state-tests.el --- The order of delegated results -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The decisions of romacs-agent-wake-state.el over every small input: plain
;; values, with symbols for the children.  What their callers do with them
;; is in romacs-agent-results-tests.el and romacs-agent-delegate-tests.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent-wake-state)

(defun romacs-agent-wake-state-tests--permutations (items)
  "Every order of ITEMS, which are distinct by `eq'."
  (if (null items) (list nil)
    (cl-loop for item in items
             nconc (mapcar (lambda (rest) (cons item rest))
                           (romacs-agent-wake-state-tests--permutations (remq item items))))))

(defun romacs-agent-wake-state-tests--of (child entries)
  "The seqs of CHILD's ends among ENTRIES, in their order."
  (cl-loop for (owner seq) in entries when (eq owner child) collect seq))

;;; Order

(ert-deftest romacs-agent-wake-state-each-child-goes-oldest-first-in-its-places ()
  (let ((orders (romacs-agent-wake-state-tests--permutations
                 (list (list 'a 1 "one") (list 'a 4 "four") (list 'a 9 "nine")
                       (list 'b 2 "two") (list 'b 3 "three")))))
    (should (= (length orders) 120))
    (dolist (entries orders)
      (let* ((before (copy-tree entries)) (cells (copy-sequence entries))
             (ordered (romacs-agent-tools--in-order entries)))
        (ert-info ((format "%S" before))
          (should (equal (romacs-agent-wake-state-tests--of 'a ordered) '(1 4 9)))
          (should (equal (romacs-agent-wake-state-tests--of 'b ordered) '(2 3)))
          (should (equal (mapcar #'car ordered) (mapcar #'car before)))
          ;; The same entries, not copies: their results are never read here.
          (should (= (length ordered) 5))
          (dolist (entry cells) (should (memq entry ordered)))
          ;; What the caller still holds is as it was.
          (should (equal entries before))
          (should (cl-every #'eq entries cells)))))))

(ert-deftest romacs-agent-wake-state-a-tie-goes-last-come-first ()
  "Ends of one seq are taken from the last that came, and by `eq' children."
  (let* ((one (list 'a 5 "one")) (two (list 'a 5 "two")) (old (list 'a 1 "old"))
         (ordered (romacs-agent-tools--in-order (list one two old))))
    (should (eq (nth 0 ordered) old))
    (should (eq (nth 1 ordered) two))
    (should (eq (nth 2 ordered) one)))
  ;; Two sessions that look the same are two children.
  (let* ((this (list "id")) (that (list "id"))
         (ordered (romacs-agent-tools--in-order (list (list this 7) (list that 3)))))
    (should (eq (car (nth 0 ordered)) this))
    (should (equal (mapcar #'cadr ordered) '(7 3))))
  (should-not (romacs-agent-tools--in-order nil)))

(ert-deftest romacs-agent-wake-state-unhanded-ends-are-those-past-the-last ()
  (let ((ends (list '(9 "nine") '(6 "six") '(2 "two"))))
    (pcase-dolist (`(,handed . ,seqs)
                   '((0 2 6 9) (1 2 6 9) (2 6 9) (5 6 9) (6 9) (8 9) (9) (12)))
      (ert-info ((format "handed %d" handed))
        (let ((after (romacs-agent--ends-after ends handed)))
          (should (equal (mapcar #'car after) seqs))
          (dolist (end after) (should (memq end ends))))))
    (should (equal ends '((9 "nine") (6 "six") (2 "two")))))
  (should-not (romacs-agent--ends-after nil 0))
  ;; Behind one handed on, nothing is looked at.
  (should (equal (romacs-agent--ends-after '((9) (3) (8)) 5) '((9)))))

;;; Barriers

(ert-deftest romacs-agent-wake-state-the-first-barrier-holds ()
  "Each row: OLDEST, SUPERSEDED, CLAIM, a worker's result, what holds end 5."
  (let ((rows 0))
    (dolist (oldest '(nil 4 5 6))
      (pcase-dolist (`(,superseded ,claim ,worker ,step)
                     '((nil nil nil nil) (nil nil t worker) (nil 5 nil claimed) (nil 5 t claimed)
                       (t nil nil superseded) (t nil t superseded) (t 5 nil superseded) (t 5 t superseded)))
        (cl-incf rows)
        (ert-info ((format "%S" (list oldest superseded claim worker)))
          (should (eq (romacs-agent--wake-barrier-step
                       (list 5 "result" nil "m-1" worker) oldest superseded claim)
                      ;; Only an older end is a barrier, not this one again.
                      (if (eql oldest 4) 'behind step))))))
    (should (= rows 32)))
  ;; An end kept before workers were told of has no such field.
  (should-not (romacs-agent--wake-barrier-step '(5 "result" nil) nil nil nil)))

;;; Rules

(ert-deftest romacs-agent-wake-state-rules-and-limits ()
  (pcase-dolist (`(,rule ,wakes) '(("end" t) ("all" t) ("failure" nil) ("none" nil)))
    (should (eq (romacs-agent-tools--reply-wakes-p rule) wakes)))
  (pcase-dolist (`(,limited ,replaying ,held)
                 '((nil nil nil) (nil t nil)
                   ((:provider "claude") nil nil) ((:provider "claude") 7 t)
                   ((:provider "claude" :moving 4) nil t) ((:provider "claude" :moving 4) 7 t)))
    (ert-info ((format "%S" (list limited replaying)))
      (should (eq (romacs-agent-tools--wake-held-p limited replaying) held)))))

(provide 'romacs-agent-wake-state-tests)
;;; romacs-agent-wake-state-tests.el ends here
