;;; romacs-agent-run-state.el --- Decide a session's run state from plain values -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;; Purity: core

;;; Commentary:
;; What a session's events and cursors say of the turn it runs.  The callers
;; read the facts, write the session and tell its observers.

;;; Code:
(require 'cl-lib)

(defun romacs-agent--answered (messages)
  "The id of the message among MESSAGES, one input's, its turn answers:
its parent's last, else the first from someone other than itself."
  (plist-get (or (cl-find-if (lambda (m) (equal (plist-get m :kind) "parent")) messages :from-end t)
                 (cl-find-if-not (lambda (m) (equal (plist-get m :kind) "self")) messages))
             :id))

(defconst romacs-agent--limit-continue "limit-continue"
  "The romacsOwn value of the turn that goes on from a turn stopped at
its usage limit, once it has moved or its limit has reset.")

(defconst romacs-agent--fallback-continue "fallback-continue"
  "The romacsOwn value of the turn that goes on, under another harness,
from a turn a cybersecurity filter stopped.")

(defun romacs-agent--turn-answers (own messages answering)
  "The id of the message a turn begun with MESSAGES answers: a limit's
or fallback's continuation (OWN) still answers ANSWERING, what the turn it
goes on from answered; any other its MESSAGES' own
\=(`romacs-agent--answered')."
  (if (member own (list romacs-agent--limit-continue romacs-agent--fallback-continue)) answering (romacs-agent--answered messages)))

(defun romacs-agent--compaction-input-p (prompt text)
  "Whether TEXT starts with the compaction PROMPT as a whole command."
  (let ((case-fold-search t))
    (and prompt (string-match-p (concat "\\`[ \t\n]*" (regexp-quote prompt)
                                       "\\(?:[ \t\n]\\|\\'\\)")
                               (or text ""))
         t)))

(defun romacs-agent--input-transition (event input-seq done-seq driver-state compact-prompt answering)
  "Compute input EVENT's changes from the previous turn and driver state.
ANSWERING is what the previous turn answered.  A turn an exit cut is told
as an end (DONE-SEQ), but goes on resumed: EVENT's :steer says it is open."
  (let ((steer (or (plist-get event :steer) (> (or input-seq 0) done-seq))))
    (list :begins (not steer)
          :answering (unless steer (romacs-agent--turn-answers (plist-get event :own) (plist-get event :messages)
                                                              answering))
          :seq (or (plist-get event :seq) input-seq)
          :compact-turn (if (or compact-prompt (plist-member driver-state :compact-turn))
                            (or (and steer (plist-get driver-state :compact-turn))
                                (romacs-agent--compaction-input-p compact-prompt (plist-get event :text)))
                          :absent))))

(defun romacs-agent--ready-state (state input-seq completed-seq turn-open)
  "Derive the ready state from STATE, INPUT-SEQ and COMPLETED-SEQ.
TURN-OPEN also counts a replayed turn with no local input."
  (if (and (memq state '(starting running)) (not turn-open) (<= (or input-seq 0) completed-seq))
      'idle
    state))

(defun romacs-agent--attached-state (approvals-p input-seq completed-seq &optional turn-open)
  "Derive state from APPROVALS-P, INPUT-SEQ, COMPLETED-SEQ and TURN-OPEN.
The cursors alone miss harness-initiated turns and writes awaiting echo."
  (cond (approvals-p 'waiting-approval)
        ((or turn-open (> (or input-seq 0) completed-seq)) 'running)
        (t 'idle)))

(provide 'romacs-agent-run-state)
;;; romacs-agent-run-state.el ends here
