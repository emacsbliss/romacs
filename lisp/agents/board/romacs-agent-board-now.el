;;; romacs-agent-board-now.el --- What a thread on the board does now  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What a row and the card beside the board say of a thread at work: its
;; call, its workers and the jobs it waits on.  All of it is read from
;; what is in memory: drawing never loads a session or its transcript.

;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'romacs-agent-summary)
(require 'romacs-agent-rows)
(require 'romacs-agent-status)
(require 'romacs-agent-log-core)
(require 'romacs-agent-log-threads)
(require 'romacs-truncate)

(defvar romacs-agent-board-source)

(defconst romacs-agent-board-held-keys '(waiting watching queued limited)
  "The states of a thread that something other than the user holds up.")
(defconst romacs-agent-board-active-keys (cons 'working romacs-agent-board-held-keys)
  "The states of a thread in which something goes on or holds it up.")

;;; Its call

(defun romacs-agent-board-call (summary)
  "The call SUMMARY's thread is in or made last, as (STATE TEXT . SAID)
as `romacs-agent-now' has it.  STATE is nil where only a tool's name is
known, as of a machine with an older Romacs."
  (or (romacs-agent-summary-call summary)
      (when-let* ((tool (romacs-agent-summary-active-tool summary))) (list nil (romacs-agent-rows-name tool t)))))

(defun romacs-agent-board--call-mark (state)
  "How a call that is over went by its STATE, or nil for one that runs."
  (pcase state ('completed "✓") ('failed "✗")))

;;; Its workers

(defun romacs-agent-board-workers (row)
  "ROW's workers still at it: threads it delegated and its harness's own
subagents, not the commands it runs, as rows of plain data."
  (seq-filter (lambda (worker)
                (and (memq (plist-get worker :key) romacs-agent-ui--live-keys)
                     (or (plist-get worker :id) (plist-get worker :subagent))))
              (romacs-agent-summary-children-rows (plist-get row :summary))))

(defun romacs-agent-board-worker-count (row)
  "How many workers of ROW are still at it.  Those of a thread not loaded
are known by their states alone."
  (let ((workers (length (romacs-agent-board-workers row))))
    (if (> workers 0) workers
      (cl-count-if (lambda (key) (memq key romacs-agent-ui--live-keys)) (plist-get row :children)))))

(defun romacs-agent-board--worker-title (worker)
  "WORKER's title on one line, or nil when it has none of its own."
  (let ((title (romacs-first-line (or (plist-get worker :title) ""))))
    (unless (member (downcase title) '("" "task" "subagent" "agent")) title)))

(defun romacs-agent-board-worker-names (row)
  "The names of ROW's workers in a line, each once, or nil."
  (when-let* ((names (seq-uniq (delq nil (mapcar #'romacs-agent-board--worker-title (romacs-agent-board-workers row))))))
    (string-join names ", ")))

(defun romacs-agent-board-worker-doing (worker)
  "What WORKER does, as (STATE TEXT) as `romacs-agent-board-call' has it.
What a harness told of its own is what it did last."
  (let* ((key (plist-get worker :key)) (id (plist-get worker :id))
         (summary (and id (eq key 'working) (romacs-agent-summary id romacs-agent-board-source)))
         (told (plist-get worker :activity)))
    (cond ((and summary (romacs-agent-summary-call summary)))
          (summary (list nil "thinking"))
          ((and (not id) (plist-get worker :heard) (stringp told) (not (string-blank-p told)))
           (list nil (concat "last: " (romacs-first-line told))))
          (t (list nil (pcase key
                         ((or 'approval 'question) "needs you")
                         ('waiting "waiting on workers")
                         ('watching "waiting on a job")
                         (_ (symbol-name key))))))))

;;; What it waits on

(defun romacs-agent-board-jobs (row)
  "The names of the units and files ROW's thread watches."
  (let* ((summary (plist-get row :summary)) (watches (romacs-agent-summary-watches summary))
         (unit (romacs-agent-summary-watch-unit summary)))
    (append (mapcar (lambda (unit) (string-remove-suffix ".service" unit))
                    (or (plist-get watches :units) (and unit (list unit))))
            (mapcar #'file-name-nondirectory (plist-get watches :files)))))

(defun romacs-agent-board--command (row)
  "The title of a command ROW's harness runs in the background, or nil."
  (cl-loop for worker in (romacs-agent-summary-children-rows (plist-get row :summary))
           thereis (and (eq (plist-get worker :key) 'working)
                        (not (or (plist-get worker :id) (plist-get worker :subagent)))
                        (romacs-agent-board--worker-title worker))))

;;; In a line

(defun romacs-agent-board-active-p (row)
  "Whether something goes on in ROW's thread, or in a worker of it."
  (or (memq (plist-get row :key) romacs-agent-board-active-keys)
      (> (romacs-agent-board-worker-count row) 0)))

(defun romacs-agent-board--over-p (row)
  "Whether ROW's turn is over, while the board still holds it at work."
  (and (plist-get row :return-at) t))

(defun romacs-agent-board-activity (row)
  "What ROW's thread does now, as (STATE TEXT) as `romacs-agent-board-call' has it."
  (pcase (plist-get row :key)
    ('working (cond ((romacs-agent-board--over-p row) '(nil "turn ended"))
                    ((romacs-agent-board-call (plist-get row :summary)))
                    (t '(nil "thinking"))))
    ('watching (let ((jobs (romacs-agent-board-jobs row)))
                 (list nil (concat "waiting: " (or (car jobs) "a job")
                                   (when (cdr jobs) (format " +%d" (length (cdr jobs))))))))
    ('queued (let ((count (or (romacs-agent-summary-queue-length (plist-get row :summary)) 0)))
               (list nil (if (> count 1) (format "%d queued" count) "queued"))))
    ('limited (list nil (propertize (downcase (romacs-agent-log-threads--limit
                                               (plist-get (romacs-agent-summary-limited (plist-get row :summary)) :resets) (float-time)))
                                    'face '(romacs-agent-limited romacs-agent-board-small))))
    ;; `waiting', or at rest with a worker still at it.
    (_ (list nil (or (romacs-agent-board-worker-names row) (romacs-agent-board--command row)
                     (if (> (romacs-agent-board-worker-count row) 0) "waiting on workers" "background work"))))))

(provide 'romacs-agent-board-now)
;;; romacs-agent-board-now.el ends here
