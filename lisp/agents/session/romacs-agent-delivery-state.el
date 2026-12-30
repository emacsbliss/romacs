;;; romacs-agent-delivery-state.el --- Decide delivery from plain values -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;; Purity: core

;;; Commentary:
;; Decide which messages may join a turn, how drafts are recognized,
;; and what evidence permits another attempt.  Callers own the queue,
;; the write reservation and all persistent state.

;;; Code:
(require 'cl-lib)

(defun romacs-agent--delivery-turn-p (state input-seq completed-seq)
  "Whether STATE or an INPUT-SEQ past COMPLETED-SEQ indicates an open turn."
  (or (memq state '(running waiting-approval))
      (> (or input-seq 0) completed-seq)))

(defun romacs-agent--result-messages-p (messages)
  "Return t if any of MESSAGES delivers a delegated result, nil otherwise."
  (and (cl-some (lambda (m) (plist-get m :wake)) messages) t))

(defun romacs-agent--steer-candidate-p (state messages item-turn turns)
  "Allow results while running or an explicit steer of the current turn."
  (or (and (eq state 'running) (romacs-agent--result-messages-p messages))
      (eql item-turn turns)))

(defun romacs-agent--queue-position (front boundary now)
  "Place an item before the head if FRONT, else after the tail.
BOUNDARY is nil for an empty queue.  A prepend there also needs NOW."
  (cond ((null boundary) now)
        (front (- boundary 1e-3))
        (t (max now (+ boundary 1e-3)))))

(defun romacs-agent--queued-id-set (ids)
  "Index queued message IDS for lookup by value, or return nil for none."
  (when ids
    (let ((known (make-hash-table :test #'equal)))
      (dolist (id ids known) (puthash id t known)))))

(defun romacs-agent--draft-key (session-id intent)
  "What distinguishes INTENT for SESSION-ID, including attachment order."
  (list session-id (plist-get intent :text) (plist-get intent :attachments)))

(defun romacs-agent--draft-retry (state old-session old-digest session-id digest)
  "Check draft identity before deciding how to repeat its answer."
  (cond ((not (and (equal old-session session-id) (equal old-digest digest))) 'conflict)
        ((eq state 'pending) 'wait)
        ((eq state 'unconfirmed) 'unconfirmed)
        ((eq state 'command) 'command)
        (t 'accepted)))

(defun romacs-agent--write-error-action (echoed same-connection)
  "An exact echo confirms a write even if the send reported an error."
  (cond (echoed 'confirmed)
        (same-connection 'raise)
        (t 'interrupted)))

(defun romacs-agent--absence-proven-p (request ring evidence)
  "Whether the RING counter or complete journal scan rules out REQUEST."
  (and request (if ring (and evidence (< evidence request)) (equal '(t) evidence))))

(defun romacs-agent--reactivate-p (user messages settled inactive)
  "Only user input and inter-session messages undo explicit settlement."
  (and (or user messages) (eql settled inactive)))

(provide 'romacs-agent-delivery-state)
;;; romacs-agent-delivery-state.el ends here
