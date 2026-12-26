;;; romacs-buffer-switch.el --- Buffer selection -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; Buffer selection for Romacs over window.el's, with a previous-buffer
;; default.  `switch-to-buffer' returns to where the window last was in the
;; buffer, `romacs-select-buffer' goes to the buffer's own point.

;;; Code:
(declare-function window--switch-to-buffer-interactive "window" (&optional default-function))
(declare-function window--switch-to-buffer "window" (buffer-or-name norecord force-same-window))
(declare-function pop-to-buffer-same-window "window" (buffer &optional norecord))

(defvar romacs-buffer--previous nil)

(defun romacs-buffer--select (display target norecord &rest args)
  "Call DISPLAY on TARGET with NORECORD and ARGS and return its buffer.
Unless NORECORD, the buffer it replaces is the next previous-buffer default."
  (let* ((old (window-buffer))
         (result (apply display target norecord args)))
    (when (and (eq result (window-buffer)) (not norecord) (not (eq old result)))
      (setq romacs-buffer--previous old))
    result))

(defun romacs-select-buffer (buffer &optional norecord)
  "Display live BUFFER at its own point, preferring the selected window.
NORECORD preserves the previous-buffer default and buffer list ordering."
  (unless (buffer-live-p buffer)
    (signal 'error (list "Cannot select a dead buffer" buffer)))
  (let ((position (with-current-buffer buffer (point-marker))))
    (unwind-protect
        (let ((result (romacs-buffer--select #'pop-to-buffer-same-window buffer norecord)))
          (when (and (eq result (window-buffer)) (eq (marker-buffer position) result))
            (set-window-point (selected-window) position))
          result)
      (set-marker position nil))))

(defun romacs-buffer-default ()
  "Return the last live displayed buffer, or another ordinary live buffer."
  (if (and (buffer-live-p romacs-buffer--previous)
           (not (eq romacs-buffer--previous (current-buffer))))
      romacs-buffer--previous
    (let ((buffers (buffer-list)) (found nil))
      (while (and buffers (not found))
        (let ((buffer (car buffers)))
          (when (and (not (eq buffer (current-buffer)))
                     (not (equal (substring (buffer-name buffer) 0 1) " ")))
            (setq found buffer)))
        (setq buffers (cdr buffers)))
      (or found (current-buffer)))))

(defun switch-to-buffer (buffer-or-name &optional norecord force-same-window)
  "Display BUFFER-OR-NAME, creating a named buffer if needed.
A window that showed the buffer before returns to its place there
\(`switch-to-buffer-preserve-window-point').
Nil selects the previous live buffer.  NORECORD preserves the previous-buffer
default.  If FORCE-SAME-WINDOW is non-nil, require the selected window unless
display actions apply.  Interactively, respect
`switch-to-buffer-in-dedicated-window'."
  (interactive (window--switch-to-buffer-interactive #'romacs-buffer-default))
  (romacs-buffer--select #'window--switch-to-buffer
                         (or buffer-or-name (romacs-buffer-default))
                         norecord force-same-window))

(provide 'romacs-buffer-switch)

;;; romacs-buffer-switch.el ends here
