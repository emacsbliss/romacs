;;; romacs-agent-summary-cache.el --- Cached session summaries  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The session, its journal and its views share the same summary.
;; A stream increment changes its timestamp alone.  Other events
;; discard the entry until a view asks for a new one.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-core)
(require 'romacs-agent-source)

(cl-defstruct (romacs-agent-summary (:type list) :named
                                    (:constructor romacs-agent-summary--make)
                                    (:copier nil))
  "What a session's views read of it, as plain data (`romacs-agent-summary')."
  ;; Its store row's (`romacs-agent-store--row-of').
  id dir harness provider model title cwd parent effort plan resume-at state
  last-time cost input-seq done-seq seen-seq settled-seq failed
  permission-mode context-used context-window
  ;; What goes on now: what it does (`romacs-agent-doing'); when its
  ;; running turn began; its workers as the header's line and counted, as
  ;; (:all N :live N :threads N), those delegated that are live the last:
  ;; their rows are read when asked, never kept
  ;; (`romacs-agent-summary-children-rows'); the model or effort switch under
  ;; way; its live requests, as MCP's pendingApproval counts them; the
  ;; messages queued; whether its supervisor acknowledged the attachment.
  activity turn-start children-summary crew pending-selection
  waiting-count queue-length attached
  ;; The plan it offers to proceed with, by its event's seq, in plan
  ;; mode only (`romacs-agent-plan-offered'); what waits on its user,
  ;; `approval', `question', `plan' or `queue-edit', and how many; its state's key
  ;; (`romacs-agent-ui--states'); the unit it watches; the tool its
  ;; running turn called last; the model it is to run (else the one it
  ;; runs), and the effort its harness reported for the model it runs.
  ;; The model's catalogue default effort is read when asked, never kept
  ;; (`romacs-agent-summary-default-effort').
  plan-offer user-wait-kind user-wait-count state-key watch-unit active-tool
  selected-model reported-effort
  ;; As a task record says it (`romacs-agent-tools--task'): whether the
  ;; plan it offers waits on its user (`romacs-agent-plan-offer-waits');
  ;; its turns, its last reply (the record's own string, not copied:
  ;; `romacs-agent-summary--shared'), whether it was cancelled; the role,
  ;; worktree and branch it was delegated with, its harness's name for its
  ;; conversation (`romacs-agent--native-id'), the model asked for, when
  ;; its end wakes its parent (`romacs-agent-tools--wake-rule'); its last
  ;; end at its instance's usage limit, the move to another account aside.
  ;; Where it could go on from there is read when asked, never kept
  ;; (`romacs-agent-summary-alternatives').  Whether its last end still
  ;; waits to be delivered to its parent (`romacs-agent-tools--wanted-p').
  ;; The messages other sessions sent it, with what became of each
  ;; (`romacs-agent-sent-of').  The units and files it watches
  ;; (`romacs-agent-watch-waits').  What waits in its queue
  ;; (`romacs-agent-sent-queued').  Whether its turns are its records'
  ;; tail's alone (`romacs-agent--turns-partial').  What it says it works
  ;; on now (`romacs-agent-set-objective').  What its last request still
  ;; open asks, (ID TOOL TEXT KIND) (`romacs-agent--ask-says').  When its round
  ;; began (romacs-agent-round.el).  The call it is in or made last this
  ;; turn, (STATE TEXT . SAID) (`romacs-agent-now').  These last: a peer's
  ;; older layout lacks them.
  plan-offer-waits turns reply cancelled role worktree branch conversation
  requested-model wake-rule limited undelivered messages watches queued
  turns-uncounted objective ask round-at call turn-confirmed)

;; Expanded where it is called, as `romacs-agent-summary--make' would look
;; for each of its keywords at every call.
(defmacro romacs-agent-summary--new (&rest slots)
  "A `romacs-agent-summary' of SLOTS, a plist of its slots' keywords and values."
  (let ((names (mapcar (lambda (slot) (intern (format ":%s" (car slot)))) (cdr (cl-struct-slot-info 'romacs-agent-summary)))))
    (cl-loop for (key) on slots by #'cddr unless (memq key names) do (error "No slot %s of a summary" key))
    `(list 'romacs-agent-summary ,@(mapcar (lambda (name) (plist-get slots name)) names))))

(defvar romacs-agent--summaries (make-hash-table :test #'equal)
  "Each session's summary as last made (`romacs-agent-summary'), by id:
\(STAMP KNOWN . SUMMARY), STAMP what it was made from, KNOWN what was
known of its parent.  Dropped when a fact of
the session changes (`romacs-agent--summary-stale'), and made again when
next read.")

(defvar romacs-agent-summary--remote (make-hash-table :test #'eq :weakness 'key)
  "Summary tables by remote source.  Session ids are local to a machine.")

(defun romacs-agent-summary--cache (source &optional existing)
  "Return SOURCE's summary table, using the local table for nil.
With EXISTING, return nil if SOURCE has no table yet."
  (cond ((or (null source) (romacs-agent-log-local-source-p source)) romacs-agent--summaries)
        (existing (gethash source romacs-agent-summary--remote))
        (t (with-memoization (gethash source romacs-agent-summary--remote)
             (make-hash-table :test #'equal)))))

(defun romacs-agent-summary-forget-ids (source changed &optional removed)
  "Forget SOURCE's summaries for CHANGED and REMOVED session ids."
  (when-let* ((cache (romacs-agent-summary--cache source t)))
    (dolist (id changed) (remhash id cache))
    (dolist (id removed) (remhash id cache))))

(defun romacs-agent-summary-forget-source (source)
  "Discard all summaries from remote SOURCE on detaching its client."
  (remhash source romacs-agent-summary--remote))

(defvar romacs-agent-summary--crews (make-hash-table :test #'eq :weakness 'key)
  "What the workers of each summary with some are read from, by summary:
\(CREW RANKED . ROWS), its session's crew, and ROWS last read of the list
RANKED, or nil.")

(defun romacs-agent--summary-stale (id)
  "Session ID's summary no longer says it: made again when next read."
  (remhash id romacs-agent--summaries))

(defvar romacs-agent-summary--made-under nil
  "What every summary kept (`romacs-agent--summaries') was made under: the
approval policy.")

(defun romacs-agent-summary--still ()
  "Drop every summary kept when what all of them were made under changed."
  (unless (and romacs-agent-summary--made-under
               (eq (car romacs-agent-summary--made-under) romacs-agent-approval-policy))
    (clrhash romacs-agent--summaries)
    (clrhash romacs-agent-summary--remote)
    (setq romacs-agent-summary--made-under (list romacs-agent-approval-policy))))

(defun romacs-agent-summary--retime (session)
  "Make SESSION's kept summary, if any, say its last time, all else as it
was: a stream's increment changes nothing more of what it says
\(`romacs-agent--increments').  A copy of it is kept in its place, so the
one a view may hold stays as it was, and none is made again
\(`romacs-agent-summary--of').  One made from another record of its id (a
replay's copy, a store row) is dropped instead, as any other event does."
  (let* ((id (romacs-agent-id session)) (time (romacs-agent-last-time session))
         (kept (gethash id romacs-agent--summaries)))
    (cond ((null kept))
          ((not (eq (car kept) session)) (romacs-agent--summary-stale id))
          ((not (eql (romacs-agent-summary-last-time (cddr kept)) time))
           (let ((summary (copy-sequence (cddr kept))))
             (setf (romacs-agent-summary-last-time summary) time)
             (when-let* ((crew (gethash (cddr kept) romacs-agent-summary--crews)))
               (puthash summary crew romacs-agent-summary--crews))
             (puthash id (cl-list* session (cadr kept) summary) romacs-agent--summaries))))))

(defun romacs-agent-summary-kept (id &optional source)
  "SOURCE session ID's summary as kept, not checked against what it was made
from, or nil when none is: for a view asked again between its draws (the
board's tick).  A loaded session's is dropped as it changes; one known by
a row alone changes only by that row, which a view draws again for."
  (when-let* ((cache (romacs-agent-summary--cache source t)))
    (cddr (gethash id cache))))

(provide 'romacs-agent-summary-cache)
;;; romacs-agent-summary-cache.el ends here
