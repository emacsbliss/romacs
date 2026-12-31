;;; vc-log-lanes.el --- Route a log one commit at a time  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Purity: core

;;; Code:

(require 'cl-lib)

(defconst vc-log-lanes-limit 64
  "Maximum number of outstanding parents.  Further ancestry gets a gap.")

(defun vc-log-lanes--route (state id parents)
  "Route ID to PARENTS, keeping each live lane at its original index.
Return (NEXT NODE LEFT RIGHT GAP).  STATE and NEXT are vectors of
expected ids, nil for a free lane.  LEFT and RIGHT bound the fan."
  (let* ((next (copy-sequence state))
         (node (or (cl-position id state :test #'equal) (cl-position nil state)
                   (length state)))
         (left node) (right node) gap)
    (if (< node (length next))
        (aset next node nil)
      (if (< node vc-log-lanes-limit)
          (setq next (vconcat next [nil]))
        (setq gap t)))
    (dolist (parent parents)
      (let ((lane (or (cl-position parent next :test #'equal)
                      (and (< node (length next)) (not (aref next node)) node)
                      (cl-position nil next) (length next))))
        (cond ((= lane vc-log-lanes-limit) (setq gap t))
              (t (setq left (min left lane) right (max right lane))
                 (if (= lane (length next))
                     (setq next (vconcat next (vector parent)))
                   (aset next lane parent))))))
    (let ((end (length next)))
      (while (and (> end 0) (not (aref next (1- end)))) (setq end (1- end)))
      (list (if (= end (length next)) next (substring next 0 end)) node left right gap))))

(defun vc-log-lanes-step (state id parents &optional filtered)
  "Consume ID and PARENTS in topological order, returning (NEXT . ROW).
Start with STATE [].  ROW holds a mask per lane, up 1, down 2, left 4,
right 8, commit 16, merge 32, omitted ancestry 64.  In a FILTERED log
the next visible commit need not be a parent, so leave a gap."
  (let ((mark (if (cdr parents) 32 16)))
    (cond
     (filtered (cons [] (vector (+ mark (if parents 64 0)))))
     ((and (= 1 (length state)) (equal (aref state 0) id) parents (not (cdr parents)))
      (cons (vector (car parents)) [19]))
     (t
      (pcase-let* ((`(,next ,node ,left ,right ,gap) (vc-log-lanes--route state id parents))
                   (row (make-vector (max (1+ node) (length next)) 0)))
        (dotimes (i (length row))
          (aset row i (+ (if (and (< i (length state)) (aref state i)
                                  (or (= i node) (not (< left i right))
                                      (member (aref state i) parents))) 1 0)
                         (if (and (< i (length next)) (aref next i)
                                  (or (= i node) (not (< left i right))
                                      (member (aref next i) parents))) 2 0)
                         (if (< left i (1+ right)) 4 0)
                         (if (< (1- left) i right) 8 0)
                         (if (= i node) (+ mark (if gap 64 0)) 0))))
        (cons next row))))))

(provide 'vc-log-lanes)
;;; vc-log-lanes.el ends here
