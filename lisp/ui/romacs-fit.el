;;; romacs-fit.el --- Text fitted to its windows, again as they change  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A buffer whose rows are cut to its narrowest window asks `romacs-fit-columns'
;; as it draws a part of them, draws all of them in `romacs-fit-draw', and asks
;; `romacs-fit-watch' to have them fitted again once its windows give it other
;; columns.  At the same width nothing runs.

;;; Code:

(require 'romacs-list)

(declare-function romacs--claim-text "crates/romacs-vm/src/prims/turn_claims.rs" ())

(defvar-local romacs-fit--function nil "What fits the buffer's text to its windows again.")
(defvar-local romacs-fit--drawn nil "The columns the buffer's text was last fitted to, nil before it was
drawn, or `unfinished' where that stopped midway.")

(defun romacs-fit-columns ()
  "The columns the current buffer's rows have now: its narrowest window's,
or, while none shows it, those they were last fitted to, if they were."
  ;; Measuring a window selects it, which moves the buffer's point to its:
  ;; a draw under way goes on where it was.
  (save-excursion
    (if (and (integerp romacs-fit--drawn) (null (romacs-list-windows (current-buffer)))) romacs-fit--drawn
      (romacs-list-columns (current-buffer)))))

(defun romacs-fit-draw (function)
  "Call FUNCTION with the columns the buffer's text is to fit in.
Only once it returns are they what the text fits: one that a quit or an
error stops is called for again."
  (let ((columns (romacs-fit-columns)))
    (setq romacs-fit--drawn 'unfinished)
    (prog1 (funcall function columns) (setq romacs-fit--drawn columns))))

(defun romacs-fit--due-p ()
  "Whether a window shows the buffer's text in other columns than it fits."
  (and romacs-fit--function romacs-fit--drawn (not (eql romacs-fit--drawn (romacs-fit-columns)))))

(defun romacs-fit--again ()
  "Fit the buffer's text again if a window shows it in other columns: all of
it, what a narrowing leaves out too.  A command waiting in the buffer goes on
first: it leaves point where it wants it, and may leave nothing to fit."
  (when (and (romacs-fit--due-p) (progn (romacs--claim-text) (romacs-fit--due-p)))
    (save-restriction
      (widen)
      (romacs-fit-draw romacs-fit--function))))

(defun romacs-fit--sized (window)
  "Fit the buffer's text again if WINDOW, whose size or buffer changed, shows it."
  (when (eq (window-buffer window) (current-buffer)) (romacs-fit--again)))

(defun romacs-fit-watch (function)
  "Call FUNCTION in the current buffer, with the columns, once its windows
give it others than `romacs-fit-draw' last drew its text for; with nil, no more."
  (setq romacs-fit--function function romacs-fit--drawn nil)
  (pcase-dolist (`(,hook . ,run) '((window-size-change-functions . romacs-fit--sized)
                                   (window-buffer-change-functions . romacs-fit--sized)
                                   (romacs-window-left-hook . romacs-fit--again)
                                   (text-scale-mode-hook . romacs-fit--again)))
    (if function (add-hook hook run nil t) (remove-hook hook run t))))

(provide 'romacs-fit)
;;; romacs-fit.el ends here
