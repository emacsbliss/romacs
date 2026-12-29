;;; vc-fit.el --- Text fitted to its windows, again as they change  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A buffer whose rows are cut to its narrowest window asks `vc-fit-columns'
;; as it draws a part of them, draws all of them in `vc-fit-draw', and asks
;; `vc-fit-watch' to have them fitted again once its windows give it other
;; columns.  At the same width nothing runs.

;;; Code:

(require 'romacs-list)

(declare-function romacs--claim-text "crates/romacs-vm/src/prims/turn_claims.rs" ())

(defvar-local vc-fit--function nil "What fits the buffer's text to its windows again.")
(defvar-local vc-fit--drawn nil "The columns the buffer's text was last fitted to, nil before it was
drawn, or `unfinished' where that stopped midway.")

(defun vc-fit-columns ()
  "The columns the current buffer's rows have now: its narrowest window's,
or, while none shows it, those they were last fitted to, if they were."
  ;; Measuring a window selects it, which moves the buffer's point to its:
  ;; a draw under way goes on where it was.
  (save-excursion
    (if (and (integerp vc-fit--drawn) (null (romacs-list-windows (current-buffer)))) vc-fit--drawn
      (romacs-list-columns (current-buffer)))))

(defun vc-fit-draw (function)
  "Call FUNCTION with the columns the buffer's text is to fit in.
Only once it returns are they what the text fits: one that a quit or an
error stops is called for again."
  (let ((columns (vc-fit-columns)))
    (setq vc-fit--drawn 'unfinished)
    (prog1 (funcall function columns) (setq vc-fit--drawn columns))))

(defun vc-fit--due-p ()
  "Whether a window shows the buffer's text in other columns than it fits."
  (and vc-fit--function vc-fit--drawn (not (eql vc-fit--drawn (vc-fit-columns)))))

(defun vc-fit--again ()
  "Fit the buffer's text again if a window shows it in other columns: all of
it, what a narrowing leaves out too.  A command waiting in the buffer goes on
first: it leaves point where it wants it, and may leave nothing to fit."
  (when (and (vc-fit--due-p) (progn (romacs--claim-text) (vc-fit--due-p)))
    (save-restriction
      (widen)
      (vc-fit-draw vc-fit--function))))

(defun vc-fit--sized (window)
  "Fit the buffer's text again if WINDOW, whose size or buffer changed, shows it."
  (when (eq (window-buffer window) (current-buffer)) (vc-fit--again)))

(defun vc-fit-watch (function)
  "Call FUNCTION in the current buffer, with the columns, once its windows
give it others than `vc-fit-draw' last drew its text for; with nil, no more."
  (setq vc-fit--function function vc-fit--drawn nil)
  (pcase-dolist (`(,hook . ,run) '((window-size-change-functions . vc-fit--sized)
                                   (window-buffer-change-functions . vc-fit--sized)
                                   (romacs-window-left-hook . vc-fit--again)
                                   (text-scale-mode-hook . vc-fit--again)))
    (if function (add-hook hook run nil t) (remove-hook hook run t))))

(provide 'vc-fit)
;;; vc-fit.el ends here
