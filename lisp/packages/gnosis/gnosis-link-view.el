;;; gnosis-link-view.el --- Return from a source to a review  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A review temporarily owns the return hint in the visited buffer.
;; A later visit or a view that redraws its header can outlive that review.

;;; Code:

(require 'romacs-key-hint)

(defvar gnosis-link-view--entry nil
  "Entry occurrence consumed by the next source-view initialization.")

(defvar-local gnosis-link-view--owner nil
  "Current visit, a buffer followed by (VARIABLE INSTALLED . PREVIOUS) settings.
PREVIOUS holds the old local value in a list, or nil if it was inherited.")

(defun gnosis-link-view--install (variable value)
  "Set VARIABLE locally to VALUE, remembering what this visit replaced."
  (let ((old (and (local-variable-p variable) (list (symbol-value variable)))))
    (push (cons variable (cons value old)) (cdr gnosis-link-view--owner))
    (set (make-local-variable variable) value)))

(defun gnosis-link-view--refresh-line (_window)
  "Keep the hint before a header line redrawn by a late reply."
  (let* ((line (assq 'header-line-format (cdr gnosis-link-view--owner)))
         (installed (cadr line)))
    (when (and installed (not (eq header-line-format installed)))
      ;; With pane headers off the line is our only setting.  The new
      ;; line belongs to the source and must survive the visit.
      (when (eq (car-safe header-line-format) (car installed))
        (setq header-line-format (cadr header-line-format)))
      (setcdr gnosis-link-view--owner nil)
      (gnosis-link-view--install 'header-line-format (list (car installed) header-line-format)))))

(defvar romacs-pane-header)
(defvar romacs-pane-header--derived)
(defvar romacs-pane-header-header-line)

(defun gnosis-link-view--pane-policy ()
  "Resolve this buffer's pane header policy while pane headers are on."
  (if (eq romacs-pane-header 'auto)
      (or romacs-pane-header--derived
          (if header-line-format romacs-pane-header-header-line 'embed))
    romacs-pane-header))

(defun gnosis-link-view--show-header ()
  "Keep the return binding visible even in views with floating headers."
  (let ((hint (concat (romacs-key-hints '((gnosis-link-view--exit . "back")) 'romacs-ui-muted) "  ")))
    (if (bound-and-true-p romacs-pane-header-mode)
        (progn
          (when (memq (gnosis-link-view--pane-policy) '(nil float replace))
            (gnosis-link-view--install 'romacs-pane-header 'embed))
          (gnosis-link-view--install 'romacs-pane-header-return hint))
      (gnosis-link-view--install 'header-line-format (list hint header-line-format))
      (add-hook 'pre-redisplay-functions #'gnosis-link-view--refresh-line nil t))))

(defun gnosis-link-view--restore-header ()
  "Restore only settings this visit still owns."
  (when gnosis-link-view--owner
    (remove-hook 'pre-redisplay-functions #'gnosis-link-view--refresh-line t)
    (gnosis-link-view--refresh-line nil)
    (pcase-dolist (`(,variable ,installed . ,old) (cdr gnosis-link-view--owner))
      (when (eq (symbol-value variable) installed)
        (if old (set variable (car old)) (kill-local-variable variable))))
    (setq gnosis-link-view--owner nil)))

(defun gnosis-link-view--cleanup (owner)
  "Disable only the source-view occurrence identified by OWNER."
  (when (buffer-live-p (car owner))
    (with-current-buffer (car owner)
      (when (eq owner gnosis-link-view--owner)
        (gnosis-link-view-mode -1)))))

(defun gnosis-link-view--exit ()
  "Exit link view mode."
  (interactive nil gnosis-link-view-mode)
  (gnosis-link-view-mode -1)
  (jump-to-register :gnosis-link-view)
  (exit-recursive-edit))

(defvar-keymap gnosis-link-view-mode-map
  :doc "Keymap for `gnosis-link-view-mode'."
  "C-c C-c" #'gnosis-link-view--exit)

(define-minor-mode gnosis-link-view-mode "Gnosis Link View."
  :interactive nil
  :lighter " Gnosis Link View"
  :keymap gnosis-link-view-mode-map
  (if gnosis-link-view-mode
      (let ((owner (or gnosis-link-view--entry (list (current-buffer)))))
        ;; Nested mode hooks must create their own occurrence.
        (setq gnosis-link-view--entry nil)
        (gnosis-link-view--restore-header)
        (setq gnosis-link-view--owner owner)
        (gnosis-link-view--show-header))
    (gnosis-link-view--restore-header)))

(provide 'gnosis-link-view)
;;; gnosis-link-view.el ends here
