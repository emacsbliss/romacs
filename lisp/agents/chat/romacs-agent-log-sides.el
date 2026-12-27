;;; romacs-agent-log-sides.el --- Asks and workers beside a chat -*- lexical-binding: t; -*-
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
(require 'romacs-agent-log-work)

(defvar-local romacs-agent-log-sides--open nil
  "Function that visits a delegated chat by id.")

(defcustom romacs-agent-log-sides t
  "Show asks and active workers beside a centred chat."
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
  (when romacs-agent-log-sides (romacs-sides-refresh)))

(defun romacs-agent-log-sides--title (text)
  "First words of TEXT, in one line, without any of its bindings."
  (let ((words (substring-no-properties text 0 (min 240 (length text)))))
    (if (string-blank-p words) "Attachment"
      (replace-regexp-in-string "[[:space:]]+" " " words))))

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

(defun romacs-agent-log-sides--visit (worker)
  "Visit WORKER's thread or the subagent's call in this chat."
  (if (consp worker)
      (funcall romacs-agent-log-sides--open (cdr worker))
    (if-let* ((call (romacs-agent-log--block worker))
              (start (romacs-agent-log-call-start call)))
        (progn
          (unless (= start (romacs-agent-log-work-at start))
            (romacs-agent-log-work-toggle (romacs-agent-log-work-at start)))
          (romacs-sides-jump start))
      (user-error "This subagent has no open call in the transcript"))))

(defun romacs-agent-log-sides--visit-item (_name _pos worker)
  "Follow WORKER from Imenu."
  (romacs-agent-log-sides--visit worker))

(defun romacs-agent-log-sides--name (row)
  "Name the worker in ROW."
  (romacs-agent-log-sides--title (or (plist-get row :title) (plist-get row :tool) "Delegated thread")))

(defun romacs-agent-log-sides--imenu ()
  "Offer the same places by keyboard, even in a narrow window."
  ;; Imenu truncates its labels and detaches its markers on rescan.
  (append (mapcar (lambda (item) (cons (romacs-agent-log-sides--title (car item)) (copy-marker (cdr item)))) (romacs-agent-log-sides--asks))
          (cl-loop for (title . rows) in (romacs-agent-log-sides--workers)
                   collect (cons title (cl-loop for row in rows
                                                collect (list (romacs-agent-log-sides--name row) 0
                                                              #'romacs-agent-log-sides--visit-item
                                                              (romacs-agent-log-activity--id row)))))))

(defun romacs-agent-log-sides--row (row width)
  "One worker ROW, including any exceptional state, in WIDTH columns."
  (let* ((name (romacs-agent-log-sides--name row))
         (title (propertize name 'face 'romacs-ui-muted))
         (agent (plist-get row :tool))
         (mark (when (or agent (eq (romacs-agent-log-threads-key row) 'working))
                 (romacs-working-still 2)))
         (line (if agent (romacs-agent-log-threads-row mark title "" 0 width)
                 (romacs-agent-log-threads-line row mark width title))))
    (romacs-sides-link (string-remove-suffix "\n" line)
                       (if agent name (romacs-agent-log-activity--thread-help row mark))
                       #'romacs-agent-log-sides--visit (romacs-agent-log-activity--id row))))

(defun romacs-agent-log-sides--section (section width)
  "Draw SECTION in WIDTH columns."
  (let* ((rows (cdr section))
         (threads (and (equal (car section) "Threads") romacs-agent-log-activity--threads))
         (more (and threads (romacs-agent-log-threads-more threads width))))
    (concat (romacs-agent-log-threads-heading (car section) (if threads (romacs-agent-log-threads-total threads) (length rows)))
            (mapconcat (lambda (row) (romacs-agent-log-sides--row row width)) rows "\n")
            (and more (concat "\n" (string-remove-suffix "\n" more))))))

(defun romacs-agent-log-sides--view (_window room)
  "Asks and workers that fit in ROOM beside this window."
  (when romacs-agent-log-sides
    (let* ((index (romacs-agent-log-sides--asks))
           (groups (and (>= room romacs-sides-wide) (romacs-agent-log-sides--workers)))
           (bounds (and groups (romacs-agent-log-activity-worker-bounds))))
      (if (or (not bounds) (< (+ (length index) (cl-loop for group in groups sum (length (cdr group)))) 2))
          (list index)
        (list index (mapconcat (lambda (group) (romacs-agent-log-sides--section group room)) groups "\n\n")
              (car bounds) (cdr bounds))))))

(defun romacs-agent-log-sides--cover-changed ()
  "Restore the cursor and keep the end down after moving worker rows."
  (romacs-agent-log-activity--show-cursor)
  (romacs-agent-log-foot-keep-down))

(defun romacs-agent-log-sides-setup (open)
  "Follow asks and activity in this chat.  OPEN visits a thread by id."
  (setq-local romacs-agent-log-sides--open open
              romacs-agent-log-places-changed-function #'romacs-agent-log-sides--changed
              romacs-sides-cover-changed-function #'romacs-agent-log-sides--cover-changed
              romacs-sides-label-function #'romacs-agent-log-sides--title
              imenu-create-index-function #'romacs-agent-log-sides--imenu)
  (romacs-sides-setup #'romacs-agent-log-sides--view))

(provide 'romacs-agent-log-sides)
;;; romacs-agent-log-sides.el ends here
