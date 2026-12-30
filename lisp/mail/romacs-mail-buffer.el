;;; romacs-mail-buffer.el --- Which buffer shows a mail, and its name  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A mail or thread keeps one buffer, found by the mail's name and never by
;; the buffer's, also while a restored view has not been read.  The name is
;; for people: replies share a subject, so it says who wrote and when.

;;; Code:

(require 'subr-x)
(require 'romacs-mail-desktop)
(require 'romacs-mail-look)

(defvar romacs-mail-show--message-id)
(defvar romacs-mail-show--tree)

;;; Names

(defun romacs-mail-buffer-title (msg &optional sender)
  "What tells the mail MSG from others: subject and date, after its SENDER if non-nil."
  (let* ((subject (string-trim (or (gethash "subject" msg) "")))
         (subject (if (string-empty-p subject) "(no subject)" (romacs-mail-truncate-width subject 40)))
         (date (romacs-mail-full-date (gethash "date" msg)))
         (parts (if sender (list (romacs-mail-buffer--sender msg) date subject) (list subject date))))
    (string-join (seq-remove #'string-empty-p parts) " · ")))

(defun romacs-mail-buffer--sender (msg)
  "Who sent MSG, by name or else address, in at most 24 columns."
  (pcase-let ((`(,name . ,address) (romacs-mail-split-from (gethash "from" msg))))
    (romacs-mail-truncate-width (or name address "") 24)))

(defun romacs-mail-buffer-rename (placeholder label msg &optional sender)
  "Name this buffer `*LABEL: TITLE*' for MSG, with its SENDER if non-nil.
One that has neither that LABEL nor a PLACEHOLDER name keeps the name it was given."
  (let ((name (buffer-name)) (prefix (format "*%s: " label)))
    (when (or (string-prefix-p placeholder name) (string-prefix-p prefix name))
      (let ((target (concat prefix (romacs-mail-buffer-title msg sender) "*")))
        (unless (equal name target) (rename-buffer target t))))))

;;; Buffers

(defun romacs-mail-buffer--one ()
  "The name of the one mail this view shows, or shows once it is read, or nil."
  (when (derived-mode-p 'romacs-mail-show-mode)
    (pcase (romacs-desktop-view-recipe)
      ('nil romacs-mail-show--message-id)
      (`(,what . ,_) (cadr (romacs-mail-desktop-names what))))))

(defun romacs-mail-buffer-of-message (name)
  "The buffer that shows the mail NAME alone, or nil."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (when-let* ((one (romacs-mail-buffer--one))) (romacs-mail-desktop--member-p name (list one)))))
            (buffer-list)))

(defun romacs-mail-buffer-left-by-tree (names)
  "A message buffer showing one of NAMES that no tree has now, or nil.
A restart or a killed tree leaves these.  One in a window is someone's to read."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (not (buffer-live-p romacs-mail-show--tree))
                     (not (get-buffer-window buffer t))
                     (when-let* ((one (romacs-mail-buffer--one))) (romacs-mail-desktop--member-p one names)))))
            (seq-filter (lambda (buffer) (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'romacs-mail-show-mode))
                        (buffer-list))))

(defun romacs-mail-buffer-restored-name ()
  "The name of a mail this restored view is of while it is not read, or nil.
A thread's is the message point was on."
  (pcase (romacs-desktop-view-recipe)
    ((and `(,what . ,how) (guard (derived-mode-p 'romacs-mail-show-mode 'romacs-mail-tree-mode)))
     (or (romacs-mail-buffer--one) (plist-get how :row) (car (romacs-mail-desktop-names what))))))

(defun romacs-mail-buffer-for-tree (thread names)
  "The message buffer for a tree of THREAD, whose mails are NAMES: one left, else new."
  (or (romacs-mail-buffer-left-by-tree names)
      (generate-new-buffer (format "*romacs-mail-message: %s*" thread))))

(provide 'romacs-mail-buffer)
;;; romacs-mail-buffer.el ends here
