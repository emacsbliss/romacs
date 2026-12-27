;;; auto-save.el --- fileio.c Fdo_auto_save's loop  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; The Lisp half of the `do-auto-save' subr (prims/autosave.rs), evaluated
;; once per VM with its prelude (prims/mod.rs `PRELUDES'), or by the subr
;; on first use in a VM without one.  The source buffer binding supplies
;; write-region with auto-save coding, creation mode and lock policy.

;;; Code:

(progn
(defvar romacs--auto-save-write nil
  "During an auto-save, the source buffer and creation mode as (BUFFER . MODE).
The native `write-region' uses this binding only in BUFFER.")

(defvar romacs--auto-save-warned nil
  "The (TICK . NAME) whose failed auto-save was already reported here.")
(make-variable-buffer-local 'romacs--auto-save-warned)

(defun romacs--auto-save-replace (file modes &optional text)
  "Install a plain recovery copy or list TEXT at FILE with creation MODES.
The prelude runs without files.el.  Auto-save can create the sibling
exclusively with the right modes while streaming the entire source."
  (when (directory-name-p file) (signal 'file-error (list "Is a directory" file)))
  (let* ((target (expand-file-name file))
         (temp (format "%s.romacs-%d-%x.tmp" (file-name-directory target)
                       (emacs-pid) (random most-positive-fixnum)))
         (romacs--auto-save-write (cons (current-buffer) modes))
         ours)
    (unwind-protect
        (progn
          (setq ours t)
          (condition-case err (write-region text nil temp nil 'lambda nil 'excl)
            (file-already-exists (setq ours nil) (signal (car err) (cdr err))))
          (rename-file temp target t)
          (setq ours nil))
      (when ours (condition-case nil (delete-file temp) (file-error nil))))))

(defun romacs--write-auto-save-list (file text)
  "Publish a complete list TEXT or leave the previous list at FILE."
  (with-temp-buffer (romacs--auto-save-replace file #o600 text)))

(defun romacs--auto-save-1 (name)
  (let ((modes (romacs--auto-save-modes))
        (bytes (and (boundp 'files--contents-buffer) files--contents-buffer
                    (files--contents-bytes))))
    (when (and bytes (equal name buffer-file-name))
      (error "A file view needs a separate recovery file"))
    (if (or auto-save-visited-file-name (equal name buffer-file-name)
            (find-file-name-handler name 'write-region))
        (let ((romacs--auto-save-write (cons (current-buffer) modes)))
          (write-region bytes nil name nil (if auto-save-visited-file-name t 'lambda) nil nil))
      (romacs--auto-save-replace name (or (file-modes name) modes) bytes))))

(defun romacs--auto-save-list-file ()
  "`auto-save-list-file-name' expanded, its directory made private when it
is missing (do_auto_save_make_dir, its failure ignored)."
  (let* ((file (expand-file-name auto-save-list-file-name))
         (dir (file-name-directory file)))
    (unless (file-directory-p dir)
      (condition-case nil
          (let ((umask (default-file-modes)))
            (unwind-protect
                (progn (set-default-file-modes #o700) (make-directory dir t))
              (set-default-file-modes umask)))
        (t nil)))
    file))

(defun romacs--auto-save-list-entry (b)
  (let ((name (buffer-local-value 'buffer-auto-save-file-name b)))
    (if (stringp name)
        (concat (or (buffer-local-value 'buffer-file-name b) "") "\n" name "\n")
      "")))

(defun romacs--auto-save-candidates (current-only)
  "Return each candidate once, those with write handlers last."
  (let (plain handled)
    (dolist (b (if current-only (list (current-buffer)) (buffer-list)))
      (let ((name (buffer-local-value 'buffer-auto-save-file-name b)))
        (when (and (stringp name) (eq t (buffer-modified-p b)))
          (if (find-file-name-handler name 'write-region)
              (push (cons b name) handled)
            (push (cons b name) plain)))))
    (nconc (nreverse plain) (nreverse handled))))

(defun romacs--auto-save-failed-recently-p (now)
  "Whether the current buffer's auto-save failed less than 20 minutes
before NOW, in seconds."
  (let ((failure (romacs--auto-save-failure-time)))
    (and (> failure 0) (< (- now failure) 1200))))

(defun romacs--auto-save-shrunk-p (saved-size no-message)
  "Whether the current buffer, visiting a file, shrank too much since its
SAVED-SIZE to be auto-saved over it; never with NO-MESSAGE."
  (and (not auto-save-include-big-deletions)
       ;; A generated listing can be much smaller than the file we read.
       (not (and (boundp 'files--contents-buffer) files--contents-buffer))
       (> saved-size 5000)
       (< (* 4 (buffer-size)) (* 3 saved-size))
       buffer-file-name
       (not no-message)))

(defun romacs--auto-save-attempt (name)
  (let ((b (current-buffer)) (tick (buffer-modified-tick))
        (visited buffer-file-name))
    (condition-case err
        (progn
          (romacs--auto-save-1 name)
          ;; An unlock or file handler can edit or retarget B.
          (when (buffer-live-p b)
            (with-current-buffer b
              (when (and (= tick (buffer-modified-tick))
                         (equal name buffer-auto-save-file-name)
                         (equal visited buffer-file-name))
                (romacs--auto-saved-tick)
                (setq buffer-saved-size (buffer-size) romacs--auto-save-warned nil))))
          'saved)
      ((error quit)
       (when (buffer-live-p b)
         (with-current-buffer b
           (unless (equal romacs--auto-save-warned (cons tick name))
             (setq romacs--auto-save-warned (cons tick name))
             (ding)
             (display-warning 'auto-save
                              (format "Auto-saving %s: %s" (buffer-name) (error-message-string err))
                              :error))))
       'failed))))

(defun romacs--auto-save-buffer (name no-message announce)
  "Recheck eligibility when the turn reaches this buffer."
  (let ((before (time-convert nil 'integer)))
    (when (and (equal name buffer-auto-save-file-name)
               (eq t (buffer-modified-p))
               (fixnump buffer-saved-size) (>= buffer-saved-size 0)
               (not (romacs--auto-save-failed-recently-p before)))
      (if (romacs--auto-save-shrunk-p buffer-saved-size no-message)
          (progn
            (message "Buffer %s has shrunk a lot; auto save disabled in that buffer until next real save"
                     (buffer-name))
            (setq buffer-saved-size -1)
            (sleep-for 1)
            nil)
        (when announce (message "Auto-saving..."))
        (let ((b (current-buffer)) (result (romacs--auto-save-attempt name))
              (after (time-convert nil 'integer)))
          (when (and (buffer-live-p b) (> (- after before) 60))
            (with-current-buffer b (romacs--auto-save-failure-time after)))
          result)))))

(defun romacs--auto-save-say-done (old-message error-occurred)
  "Say the auto-save is done, unless ERROR-OCCURRED; or give OLD-MESSAGE,
the message it replaced, back, unlogged (restore_message's message3_nolog),
once ours had time to be read."
  (if old-message
      (progn (sit-for 1) (let ((message-log-max nil)) (message "%s" old-message)))
    (unless error-occurred (message "Auto-saving...done"))))

(defvar romacs--auto-save-list-warned nil
  "The session list whose write failure was reported since the last success.")

(defun romacs--do-auto-save (no-message current-only)
  "Save eligible buffers, then publish the whole session list."
  (let* ((oquit quit-flag)
         (no-message (or no-message (> (minibuffer-depth) 0)))
         (old-message (and (not no-message) (current-message)))
         attempted failed)
    (unwind-protect
        (progn
          (setq quit-flag nil)
          (romacs--safe-run-hooks 'auto-save-hook)
          (dolist (entry (romacs--auto-save-candidates current-only))
            (when (buffer-live-p (car entry))
              (with-current-buffer (car entry)
                (let ((result (romacs--auto-save-buffer (cdr entry) no-message
                                                       (not (or attempted no-message)))))
                  (when result (setq attempted t))
                  (when (eq result 'failed) (setq failed t))))))
          (when (stringp auto-save-list-file-name)
            (condition-case err
                (progn
                  (romacs--write-auto-save-list
                   (romacs--auto-save-list-file)
                   (mapconcat #'romacs--auto-save-list-entry (buffer-list) ""))
                  (setq romacs--auto-save-list-warned nil))
              (error
               (setq failed t)
               (unless (equal romacs--auto-save-list-warned auto-save-list-file-name)
                 (setq romacs--auto-save-list-warned auto-save-list-file-name)
                 (display-warning 'auto-save
                                  (format "Auto-save list %s: %s" auto-save-list-file-name
                                          (error-message-string err)) :error)))))
          (when (and attempted (not no-message))
            (romacs--auto-save-say-done old-message failed)))
      (when oquit (setq quit-flag oquit)))
    nil))
)
