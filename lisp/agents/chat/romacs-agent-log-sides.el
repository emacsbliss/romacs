;;; romacs-agent-log-sides.el --- Asks and current task beside a chat -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Prompt motion, Imenu and the left side share one index of asks.
;;
;; The centre is the conversation.  Side columns add context.  Messages,
;; threads and subagent cards keep their place in the reading order as
;; the sides appear, resize or disappear.

;;; Code:

(require 'cl-lib)
(require 'imenu)
(require 'romacs-sides)
(require 'romacs-agent-log-activity)

(defvar-local romacs-agent-log-sides--visit nil
  "Chat action that visits a worker by its activity key.")

(defcustom romacs-agent-log-sides t
  "Show earlier prompts and the current task beside a centred chat."
  :type 'boolean :group 'romacs-agent :set #'romacs-sides-set-option)

(defvar-local romacs-agent-log-sides--index nil
  "Asks in transcript order, shared by every window on this chat.")

(defun romacs-agent-log-sides--changed (&optional prompts)
  "Update once after changes to workers or PROMPTS."
  (when (and prompts romacs-agent-log-sides--index)
    (setq romacs-agent-log-sides--index
          (and (integerp prompts)
               (vconcat romacs-agent-log-sides--index
                        (vector (cons (car romacs-agent-log--prompts) (copy-marker prompts t)))))))
  (setq imenu--index-alist nil)
  (when (and prompts romacs-agent-log-sides) (romacs-sides-refresh)))

(defun romacs-agent-log-sides--words (text)
  "First words of TEXT on one line, without bindings or empty labels."
  (when (stringp text)
    (let ((words (substring-no-properties text 0 (min 240 (length text)))))
      (unless (string-blank-p words)
        (replace-regexp-in-string "[[:space:]]+" " " words)))))

(defun romacs-agent-log-sides--title (text)
  "The label for a prompt or worker described by TEXT."
  (or (romacs-agent-log-sides--words text) "Attachment"))

(defun romacs-agent-log-sides--asks ()
  "Read prompt positions once per batch of asks, never for a streamed reply."
  (or romacs-agent-log-sides--index
      (setq romacs-agent-log-sides--index
            (save-restriction
              (widen)
              (let ((at (point-min)) (places nil))
                (dolist (text (reverse romacs-agent-log--prompts))
                  (when-let* ((start (text-property-any at romacs-agent-log--end 'romacs-agent-log-entry 'prompt)))
                    (push (cons text (copy-marker start t)) places)
                    (setq at (1+ start))))
                (vconcat (nreverse places)))))))

(defun romacs-agent-log-sides-move (n)
  "Go to the Nth prompt from point, backwards for a negative N."
  (unless (zerop n)
    (let* ((index (romacs-agent-log-sides--asks))
           (i (romacs-sides-current index (point)))
           (at (and (> (length index) 0) (cdr (aref index i))))
           (target (+ i n (cond ((or (not at) (< (point) at)) -1)
                                ((and (< n 0) (> (point) at)) 1)
                                (t 0)))))
      (unless (and (<= 0 target) (< target (length index))
                   (<= (point-min) (cdr (aref index target)) (point-max)))
        (user-error "No more prompts"))
      (goto-char (cdr (aref index target))))))

(defun romacs-agent-log-sides--workers ()
  "The sections the activity view has rows for, in order."
  (when (romacs-agent-log-activity-bounds)
    (let ((threads (unless (romacs-agent-log-threads-over-p romacs-agent-log-activity--threads)
                     (romacs-agent-log-threads-shown romacs-agent-log-activity--threads)))
          (agents (romacs-agent-log-activity-subagents)))
      (append (when threads (list (cons "Threads" threads)))
              (when agents (list (cons "Subagents" agents)))))))

(defun romacs-agent-log-sides--visit-item (_name _pos worker)
  "Follow WORKER from Imenu."
  (funcall romacs-agent-log-sides--visit worker))

(defun romacs-agent-log-sides--name (row)
  "Name the worker in ROW."
  (romacs-agent-log-sides--title (romacs-agent-log-threads-title row (and (plist-get row :tool) "Subagent"))))

(defun romacs-agent-log-sides--worker-items (rows)
  "Imenu entries for ROWS, distinguishing repeated labels by worker ID."
  (let ((counts (make-hash-table :test #'equal)) items)
    (dolist (row rows)
      (let* ((name (romacs-agent-log-sides--name row))
             (worker (romacs-agent-log-activity--id row))
             (id (if (consp worker) (cdr worker) worker))
             (short (romacs-agent--short id)))
        (cl-incf (gethash name counts 0))
        (cl-incf (gethash (cons name short) counts 0))
        (push (list name worker id short) items)))
    ;; Prefix the ID so Imenu truncates the title first.  Some harnesses
    ;; give every tool call the same eight-character prefix.
    (cl-loop for (name worker id short) in (nreverse items)
             for label = (cond ((= 1 (gethash name counts)) name)
                               ((= 1 (gethash (cons name short) counts)) (concat short " " name))
                               (t (concat id " " name)))
             collect (list label 0 #'romacs-agent-log-sides--visit-item worker))))

(defun romacs-agent-log-sides--imenu ()
  "Offer the same places by keyboard, even in a narrow window."
  ;; Imenu truncates its labels and detaches its markers on rescan.
  (append (mapcar (lambda (item) (cons (romacs-agent-log-sides--title (car item)) (copy-marker (cdr item)))) (romacs-agent-log-sides--asks))
          (cl-loop for (title . rows) in (romacs-agent-log-sides--workers)
                   collect (cons title (romacs-agent-log-sides--worker-items rows)))))

(defun romacs-agent-log-sides--task (objective width)
  "Show OBJECTIVE in at most four lines of WIDTH under a quiet heading."
  (let ((lines
         (cl-loop with rest = objective
                  repeat 3
                  for head = (romacs-truncate-head rest width)
                  while (length< head (length rest))
                  for space = (unless (eq (aref rest (length head)) ?\s) (cl-position ?\s head :from-end t))
                  for end = (or space (length head))
                  collect (substring head 0 end) into rows
                  do (setq rest (string-trim-left (substring rest end)))
                  finally return (append rows (list (romacs-truncate-words rest width))))))
    (concat (propertize "Current task" 'face 'romacs-ui-section-heading) "\n"
            (propertize (string-join lines "\n") 'face 'romacs-ui-muted 'help-echo objective))))

(defun romacs-agent-log-sides--view (_window room)
  "Show the prompt index and, where ROOM permits, the live local task."
  (when romacs-agent-log-sides
    (list (romacs-agent-log-sides--asks)
          (when-let* (((>= room romacs-sides-wide))
                      ((eq romacs-agent-log--source romacs-agent-log-local))
                      ((not romacs-agent-log--replaying))
                      (session romacs-agent-log--session)
                      ((romacs-agent-log--running-p session))
                      ((romacs-agent--live-p session))
                      (objective (romacs-agent-log-sides--words (plist-get (romacs-agent-options session) :objective))))
            (romacs-agent-log-sides--task (string-trim objective) room)))))

(defun romacs-agent-log-sides-setup (visit)
  "Follow asks and activity in this chat.  VISIT opens a worker."
  (setq-local romacs-agent-log-sides--visit visit
              romacs-agent-log-places-changed-function #'romacs-agent-log-sides--changed
              romacs-sides-label-function #'romacs-agent-log-sides--title
              imenu-create-index-function #'romacs-agent-log-sides--imenu)
  (romacs-sides-setup #'romacs-agent-log-sides--view))

(provide 'romacs-agent-log-sides)
;;; romacs-agent-log-sides.el ends here
