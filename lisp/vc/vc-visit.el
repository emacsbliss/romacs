;;; vc-visit.el --- Version control of a file nobody asked VC about  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A repository's configuration can name programs for its version control
;; program to run.  So opening, saving or reverting a file runs none, unless
;; `vc-check-on-visit' says so or a VC command already asked about the file.
;; Until then the buffer shows the branch its backend reads from files, by the
;; function `visit-head' (FILE): a string, nil when FILE is in no work tree.
;; Preloaded with vc-hooks.el.

;;; Code:

(defvar vc-dir-buffers)
(defvar vc-mode-line-map)

(defcustom vc-check-on-visit nil
  "Whether opening a file runs the version control program to learn its state.
A repository's own configuration can make that program run others, so by
default Romacs starts it only for a VC command, such as `vc-diff'.  After
one, saving and reverting that file keep its state current.
`vc-refresh-state' checks the current file alone."
  :type 'boolean
  :version "31.1"
  :group 'vc)
;; No file may opt in for its reader.
(put 'vc-check-on-visit 'risky-local-variable t)

(defun vc-visit-checked-p (file)
  "Whether VC may run its program on FILE without being asked.
It may when `vc-check-on-visit' is non-nil, when a VC command asked about
FILE before, or when a VC Directory buffer shows FILE's own work tree."
  (or vc-check-on-visit
      (and (vc-file-getprop file 'vc-backend) t)
      (seq-some (lambda (buffer)
                  (and (buffer-live-p buffer)
                       (vc-visit--same-tree-p file (buffer-local-value 'default-directory buffer))))
                (bound-and-true-p vc-dir-buffers))))

(defun vc-visit--same-tree-p (one other)
  "Whether the files ONE and OTHER lie in one work tree.  Runs no process."
  (when-let* ((backend (car (vc-visit-work-tree one)))
              ((eq backend (car (vc-visit-work-tree other)))))
    ;; By identity: a link to a directory gives one tree two names.
    (file-equal-p (vc-call-backend backend 'root one) (vc-call-backend backend 'root other))))

(defun vc-visit-work-tree (file)
  "The backend whose work tree FILE lies in and what is checked out there, as
\(BACKEND . HEAD), or nil.  Runs no process."
  (unless (string-match-p vc-ignore-dir-regexp (or (file-name-directory file) ""))
    (seq-some (lambda (backend)
                (when-let* ((function (vc-find-backend-function backend 'visit-head))
                            (head (with-demoted-errors "VC: %S" (funcall function file))))
                  (cons backend head)))
              vc-handled-backends)))

(defun vc-visit-mode-line-string (text echo)
  "TEXT as `vc-mode' shows it, with ECHO and the menu on its mouse button."
  (concat " " (propertize text 'mouse-face 'mode-line-highlight
                          'help-echo (concat echo "\nmouse-1: Version Control menu")
                          'local-map vc-mode-line-map)))

(defun vc-visit--show (backend head)
  "Show that the current buffer's file lies in a BACKEND work tree at HEAD."
  (let ((name (symbol-name backend)))
    (setq vc-mode
          (if (or (null vc-display-status) (equal head "")) (concat " " name)
            (vc-visit-mode-line-string
             (propertize (concat (unless (eq vc-display-status 'no-backend) name) "-" head)
                         'face 'vc-state-base)
             (format "%s work tree at %s, file not checked" name head)))))
  (force-mode-line-update))

(defun vc-visit-follow-link (type refresh)
  "When the current buffer visits a link into a work tree, act on
`vc-follow-symlinks'.  TYPE is a function giving the backend of a file or
nil.  After following call REFRESH in the real file's buffer; return t."
  (when-let* ((truename (and buffer-file-truename (expand-file-name buffer-file-truename)))
              ((not (equal buffer-file-name truename)))
              (backend (funcall type truename)))
    (cond
     ((not vc-follow-symlinks)
      (message "Warning: symbolic link to %s-controlled source file" backend)
      nil)
     ((or (not (eq vc-follow-symlinks 'ask))
          ;; No one to ask: yes.
          noninteractive
          (and (daemonp) (null (cdr (frame-list))) (eq (selected-frame) terminal-frame))
          ;; Following this link before answered for it.
          (get-file-buffer (abbreviate-file-name (file-chase-links buffer-file-name)))
          (yes-or-no-p (format "Symbolic link to %s-controlled source file; follow link? " backend)))
      (vc-follow-link)
      (message "Followed link to %s" buffer-file-name)
      (funcall refresh)
      t)
     (t (message "Warning: editing through the link bypasses version control")
        nil))))

(defun vc-visit-refresh ()
  "Show the version control of the current buffer's file, unasked.
Check its state as `vc-refresh-state' does only when `vc-visit-checked-p',
else show what is checked out where it lies, without running a program."
  (cond
   ((null buffer-file-name) (setq vc-mode nil))
   ((vc-visit-checked-p buffer-file-name) (vc-refresh-state))
   (t
    (setq vc-mode nil)
    (add-hook 'vc-mode-line-hook #'vc-mode-line nil t)
    (unless (vc-visit-follow-link #'vc-visit--other-tree #'vc-visit-refresh)
      (when-let* ((tree (vc-visit-work-tree buffer-file-name)))
        (vc-visit--show (car tree) (cdr tree))
        ;; Tracked or not: only the program could tell.
        (unless vc-make-backup-files (setq-local backup-inhibited t)))))))

(defun vc-visit--other-tree (file)
  "The backend of FILE's work tree unless the current buffer's file is in it."
  (unless (vc-visit--same-tree-p file buffer-file-name)
    (car (vc-visit-work-tree file))))

(defun vc-visit-checked (file visit)
  "Call VISIT, such as `find-file', on FILE for a VC command.
Then check FILE's state, whether or not a buffer already visited it."
  (funcall visit file)
  (vc-refresh-state))

(add-hook 'find-file-hook #'vc-visit-refresh)

(provide 'vc-visit)
;;; vc-visit.el ends here
