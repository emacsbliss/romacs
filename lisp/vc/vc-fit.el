;;; vc-fit.el --- Text fitted to its windows, again as they change  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A buffer whose rows are cut to its narrowest window asks `vc-fit-columns'
;; as it draws them, and `vc-fit-watch' to have them fitted again, in place,
;; once its windows give it other columns.  At the same width nothing runs.

;;; Code:

(require 'romacs-list)

(defvar-local vc-fit--function nil "What fits the buffer's text to its windows again.")
(defvar-local vc-fit--drawn nil "The columns the buffer's text was last fitted to.")

(defun vc-fit-columns ()
  "The columns the current buffer's rows have now: its narrowest window's,
or, while none shows it, those they were last fitted to, if they were."
  ;; Measuring a window selects it, which moves the buffer's point to its:
  ;; a draw under way goes on where it was.
  (save-excursion
    (setq vc-fit--drawn (if (or (null vc-fit--drawn) (romacs-list-windows (current-buffer)))
                            (romacs-list-columns (current-buffer))
                          vc-fit--drawn))))

(defun vc-fit--again ()
  "Fit the buffer's text again if a window shows it in other columns."
  (let ((drawn vc-fit--drawn))
    (when (and vc-fit--function drawn (not (eql drawn (vc-fit-columns))))
      (funcall vc-fit--function))))

(defun vc-fit--sized (window)
  "Fit the buffer's text again if WINDOW, whose size or buffer changed, shows it."
  (when (eq (window-buffer window) (current-buffer)) (vc-fit--again)))

(defun vc-fit-watch (function)
  "Call FUNCTION in the current buffer once its windows give it other columns
than `vc-fit-columns' last said; with nil, no more."
  (setq vc-fit--function function vc-fit--drawn nil)
  (pcase-dolist (`(,hook . ,run) '((window-size-change-functions . vc-fit--sized)
                                   (window-buffer-change-functions . vc-fit--sized)
                                   (romacs-window-left-hook . vc-fit--again)
                                   (text-scale-mode-hook . vc-fit--again)))
    (if function (add-hook hook run nil t) (remove-hook hook run t))))

(provide 'vc-fit)
;;; vc-fit.el ends here
