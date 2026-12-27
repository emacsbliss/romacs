;;; romacs-list-rows-wait.el --- A list whose rows are still to come  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What a list of a source's rows (romacs-list-rows.el) shows from when others
;; are asked for until they are drawn: the rows before, which are no rows to
;; any command, dim once that takes long, and that they are looked for.

;;; Code:

(require 'romacs-list)
(require 'romacs-list-rows-spot)

(defconst romacs-list-rows--patience 0.2 "The seconds rows no longer asked for show before they are dim.")

(defvar-local romacs-list-rows--waiting nil
  "What dims the rows that show while `romacs-list-pending': a timer, then
the overlay.")

(defun romacs-list-rows--pend ()
  "Have no row until a page of what is asked for now is drawn.
What shows until then is dim, but not at once: most pages come within a key."
  (setq romacs-list-pending t)
  (unless romacs-list-rows--waiting
    (setq romacs-list-rows--waiting (run-at-time romacs-list-rows--patience nil #'romacs-list-rows--dim (current-buffer)))))

(defun romacs-list-rows--dim (buffer)
  "Dim the rows of BUFFER's list, none of them selected, until others come."
  (when (and (buffer-live-p buffer) (buffer-local-value 'romacs-list-rows--waiting buffer))
    (with-current-buffer buffer
      (setq romacs-list-rows--waiting (make-overlay (romacs-list-rows--from) (romacs-list-rows--to)))
      (overlay-put romacs-list-rows--waiting 'face 'romacs-list-pending)
      (force-mode-line-update)
      (romacs-list-highlight))))

(defun romacs-list-rows-dim-p ()
  "Whether the rows that show are dim: those asked for take long."
  (overlayp romacs-list-rows--waiting))

(defun romacs-list-rows--arrive ()
  "Have rows again: those drawn are what was asked for."
  (pcase (prog1 romacs-list-rows--waiting (setq romacs-list-rows--waiting nil romacs-list-pending nil))
    ((and (pred timerp) timer) (cancel-timer timer))
    ((and (pred overlayp) overlay) (delete-overlay overlay) (force-mode-line-update))))

(defun romacs-list-rows--lighter (filter)
  "How the list shows FILTER, and that rows it matches are looked for still."
  (and filter (append (romacs-list-filter-lighter filter) '((:eval (and (romacs-list-rows-dim-p) " searching…"))))))

(defvar-local romacs-list-filter-lighter-function #'romacs-list-rows--lighter
  "How a list of a source's rows shows its filter in `mode-line-process',
a function of it or nil.  `ignore' where the header says it.")

(defun romacs-list-rows--say-reading (what rows)
  "Say that every row is read for WHAT, ROWS of them so far."
  (let (message-log-max)
    (message "Reading every row %s, %d so far…  %s" what rows (substitute-command-keys "\\[keyboard-quit] stops")))
  ;; Only a wait shows a message.
  (sit-for 0.001))

(provide 'romacs-list-rows-wait)
;;; romacs-list-rows-wait.el ends here
