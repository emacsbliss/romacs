;;; romacs-browser-questions.el --- Page questions and downloads  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Purity: core

;;; Commentary:
;; A page's ownership and privacy determine how to answer its questions.
;; Each download event and the previous record tell the downloads library
;; what to keep, release and announce.

;;; Code:

(require 'cl-lib)

(defun romacs-browser-dialogs--admit (released private question)
  "Return QUESTION with privacy attached, or nil for a RELEASED owner."
  (unless released
    (if private (append '(:private t) question) question)))

(defun romacs-browser-dialogs--route (question same-owner unattended prompt)
  "How to answer QUESTION given ownership, attendance and download policy."
  (cond ((not same-owner) 'deny)
        (unattended
         (pcase (plist-get question :type)
           ('alert 'accept)
           ('download (if prompt 'deny 'save))
           (_ 'deny)))
        ((plist-get question :private) 'ask-private)
        (t 'ask)))

(defun romacs-browser-dialogs--drop (queue prompt)
  "Return QUEUE without the question for PROMPT, still oldest first."
  (cl-loop for item in queue
           unless (eql (plist-get (cdr item) :prompt) prompt) collect item))

(defun romacs-browser-dialogs--schedule-p (queue scheduled asking)
  "Whether QUEUE needs a timer given one SCHEDULED or a question ASKING."
  (and queue (not scheduled) (not asking)))

(defun romacs-browser-dialogs--release-id (question failed)
  "Reservation to release when answering QUESTION has FAILED."
  (and failed (eq (plist-get question :type) 'download)
       (plist-get question :download)))

(defun romacs-browser-downloads--ended-p (download)
  "Whether DOWNLOAD has ended: completed, canceled or interrupted."
  (memq (plist-get download :status) '(complete canceled interrupted)))

(defun romacs-browser-downloads--plan (page event known private quiet)
  "Return (RECORD ACTION ANNOUNCE) before updating KNOWN with PAGE's EVENT.
Keep a PRIVATE source redacted after its owner disappears.  QUIET
suppresses both the first announcement and the final one."
  (let* ((hidden (or (and (eq page (plist-get known :page)) (plist-get known :private))
                     private))
         (record (append event (list :page page :private hidden)))
         (was-ended (romacs-browser-downloads--ended-p known))
         (ended (romacs-browser-downloads--ended-p record)))
    (list (if hidden (plist-put record :url "") record)
          (cond (ended 'release) ((and known (not was-ended)) 'update) (t 'start))
          (and (not quiet) (or (not known) (and ended (not was-ended)))))))

(provide 'romacs-browser-questions)
;;; romacs-browser-questions.el ends here
