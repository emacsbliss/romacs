;;; romacs-agent-wake-state.el --- Order delegated results -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;; Purity: core

;;; Commentary:
;; The order a child's results go to its parent in, and what holds one back.
;; The callers own the receipts, claims, workers and the table of barriers.

;;; Code:

(defun romacs-agent-tools--in-order (ends)
  "ENDS, each (CHILD . END), with each child's in the order of their seqs,
in the places its ends had: one given back to wait after a later end of
its child came (`romacs-agent-tools--wake-still') still goes first."
  (let ((sorted (make-hash-table :test #'eq)))
    (dolist (end ends) (push end (gethash (car end) sorted)))
    (maphash (lambda (child list) (puthash child (sort list (lambda (a b) (< (cadr a) (cadr b)))) sorted)) sorted)
    (mapcar (lambda (end) (pop (gethash (car end) sorted))) ends)))

(defun romacs-agent--ends-after (ends handed)
  "Those of ENDS, newest first, whose seq is past HANDED, oldest first.
The walk stops at the first end that is not."
  (let ((new nil))
    (while (and ends (> (car (car ends)) handed))
      (push (car ends) new)
      (setq ends (cdr ends)))
    new))

(defun romacs-agent--wake-barrier-step (end oldest superseded claim)
  "What holds END back, the first that does, or nil when nothing can.
`behind': OLDEST, the seq of its child's oldest blocked end or nil, is
older.  `superseded': a later turn finished, as SUPERSEDED says.
`claimed': a wait's reply has CLAIM on its child.  `worker': END is an
interim result, held only if its worker still works."
  (cond ((and oldest (< oldest (car end))) 'behind)
        (superseded 'superseded)
        (claim 'claimed)
        ((nth 4 end) 'worker)))

(defun romacs-agent-tools--wake-held-p (limited replaying)
  "Whether a child's ends wait to go to its parent, the one rule: at its
usage limit (LIMITED, `romacs-agent-limited'), it waits to move on
\=(`:moving', for a bounded time: `romacs-agent-tools--hand-over'), or its
records are still REPLAYING, so whether it moves is not yet known (till
it catches up or its attachment goes: `romacs-agent-tools--on-event')."
  (and limited (or (plist-get limited :moving) replaying) t))

(defun romacs-agent-tools--reply-wakes-p (rule)
  "Whether a successful, non-quiet reply wakes the parent under RULE."
  (not (member rule '("none" "failure"))))

(provide 'romacs-agent-wake-state)
;;; romacs-agent-wake-state.el ends here
