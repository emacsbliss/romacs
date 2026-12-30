;;; gnosis-journal-draft.el --- Journal capture drafts  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Keep interrupted thoughts and todos in ordinary recovery buffers.
;; Each read borrows one draft, so a nested read cannot consume it.

;;; Code:

(require 'seq)
(require 'subr-x)
(autoload 'romacs-input-read-string "romacs-input-read")
(defvar romacs-input-mode-hook nil)

(defvar-local gnosis-journal--draft-prompt nil
  "Non-nil in the transient input for a journal capture.")

(defvar gnosis-journal--drafts nil
  "Pairs of journal destination keys and recovery buffers, newest first.")

(defun gnosis-journal--take-draft (key)
  "Take the newest live draft matching KEY out of circulation."
  (setq gnosis-journal--drafts
        (seq-filter (lambda (pair) (buffer-live-p (cdr pair))) gnosis-journal--drafts))
  (let ((pair (assoc key gnosis-journal--drafts)))
    (setq gnosis-journal--drafts (delq pair gnosis-journal--drafts))
    (cdr pair)))

(defun gnosis-journal--keep-draft (key text)
  "Keep TEXT for KEY and return the name of its recovery buffer."
  (with-current-buffer (generate-new-buffer "*Gnosis journal recovery*")
    (insert text)
    (setq-local header-line-format "Journal draft — resume with the same capture command")
    (push (cons key (current-buffer)) gnosis-journal--drafts)
    (buffer-name)))

(defun gnosis-journal--read-draft (role initial retain cleared)
  "Read ROLE with INITIAL.  RETAIN edits and call CLEARED on manual erasure."
  ;; An unchanged initial draft and an erased draft both omit ON-ABANDON.
  ;; Observe only this prompt, even if it admits a nested capture.
  (let* ((outer (and gnosis-journal--draft-prompt (current-buffer)))
         (first t)
         (romacs-input-mode-hook
          (cons (lambda ()
                  (when first
                    (setq first nil)
                    (setq-local gnosis-journal--draft-prompt t)
                    (when initial
                      (add-hook 'after-change-functions
                                (lambda (&rest _) (funcall cleared (zerop (buffer-size))))
                                nil t))))
                romacs-input-mode-hook)))
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (when (and first initial)
                (add-hook 'minibuffer-exit-hook
                          (lambda () (funcall cleared (string-empty-p (minibuffer-contents-no-properties))))
                          -60 t)))
          (romacs-input-read-string
           (if (eq role 'thoughts) "Journal thought" "Journal todo")
           :initial initial :on-abandon retain :history t
           :hints '((romacs-input-submit . "submit")
                    (electric-newline-and-maybe-indent . "newline")
                    (romacs-input-cancel . "cancel"))))
      ;; Focus returns to the workspace.  Retire the displaced capture
      ;; through its own cancellation path, preserving its draft too.
      (when (buffer-live-p outer) (kill-buffer outer)))))

(defun gnosis-journal--draft-error (err name)
  "Resignal ERR with the recovery buffer NAME."
  (let ((notice (format "Journal draft kept in %s" name)))
    (if (memq 'quit (get (car err) 'error-conditions))
        (progn (run-at-time 0 nil #'message "%s" notice) (signal (car err) (cdr err)))
      (signal (car err) (append (cdr err) (list notice))))))

(defun gnosis-journal--with-draft (key note write)
  "Pass NOTE or a resumed draft for KEY to WRITE.  Recover refused text."
  (let* ((draft (unless note (gnosis-journal--take-draft key)))
         (initial (when draft (with-current-buffer draft (buffer-string))))
         cleared text)
    (unwind-protect
        (condition-case err
            (progn
              (setq text (or note (gnosis-journal--read-draft
                                   (car key) initial (lambda (value) (setq text value))
                                   (lambda (empty) (setq cleared empty)))))
              (when (string-blank-p text) (user-error "Journal note is empty"))
              (funcall write text))
          ((error quit)
           (cond ((and text (not (string-blank-p text)))
                  (gnosis-journal--draft-error err (gnosis-journal--keep-draft key text)))
                 ((and (not text) draft (not cleared) (buffer-live-p draft))
                  (gnosis-journal--draft-error err (buffer-name draft)))
                 (t (signal (car err) (cdr err))))))
      (when (buffer-live-p draft)
        (if (or (not (or text cleared))
                (not (equal initial (with-current-buffer draft (buffer-string)))))
            (push (cons key draft) gnosis-journal--drafts)
          (kill-buffer draft))))))

(provide 'gnosis-journal-draft)
;;; gnosis-journal-draft.el ends here
