;;; flymake.el --- Package interface to Problems  -*- lexical-binding: t; -*-

;; Copyright (C) 2003-2026 Free Software Foundation, Inc.

;; Author: Pavel Kobyakov <pk_at_work@yahoo.com>
;; Maintainer: Spencer Baugh <sbaugh@janestreet.com>
;; Version: 1.4.7
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(defgroup flymake nil
  "Universal on-the-fly syntax checker."
  :version "23.1"
  :link '(custom-manual "(flymake) Top")
  :group 'tools)

(add-to-list 'customize-package-emacs-version-alist
             '(Flymake ("1.3.4" . "30.1")
                       ("1.3.5" . "30.1")
                       ("1.3.6" . "30.1")
                       ("1.4.6" . "31.1")))

(defvaralias 'flymake-list-only-diagnostics 'romacs-problems-list-only)
(require 'romacs-problems-mode)

(defun flymake-switch-to-log-buffer ()
  "Go to the *Flymake log* buffer."
  (interactive)
  (switch-to-buffer "*Flymake log*"))

;;;###autoload
(defmacro flymake-log (level msg &rest args)
  "Log, at level LEVEL, the message MSG formatted with ARGS.
LEVEL is passed to `display-warning', which is used to display
the warning.  If this form is included in a file,
the generated warning contains an indication of the file that
generated it."
  (let* ((file (if (fboundp 'macroexp-file-name)
                   (macroexp-file-name)
                 (and (not load-file-name)
                      (bound-and-true-p byte-compile-current-file))))
         (sublog (if (stringp file)
                     (intern
                      (file-name-nondirectory
                       (file-name-sans-extension file))))))
    `(flymake--log-1 ,level ',sublog ,msg ,@args)))

(defun flymake-error (text &rest args)
  "Format TEXT with ARGS and signal an error for Flymake."
  (let ((msg (apply #'format-message text args)))
    (flymake-log :error "%s" msg)
    (error (concat "[Flymake] " msg))))

;;;###autoload
(defun flymake-make-diagnostic (locus beg end type info &optional data overlay-properties)
  "Make a diagnostic of TYPE for LOCUS from BEG to END.
For a buffer use positions.  For a file name use (LINE . COLUMN)
pairs and optionally nil for END to infer the region on visit.
INFO is a message or (ORIGIN CODE MESSAGE).  ORIGIN and CODE can be
nil, and CODE may be numeric.  DATA is returned unchanged by
`flymake-diagnostic-data'.  OVERLAY-PROPERTIES overrides the mark
properties of TYPE, including `flymake-overlay-control'."
  (romacs-problems-diagnostic locus beg end type info data overlay-properties))

;;;###autoload
(defun flymake-diagnostics (&optional beg end)
  "Get Flymake diagnostics in region determined by BEG and END.

If neither BEG or END is supplied, use whole accessible buffer,
otherwise if BEG is non-nil and END is nil, consider only
diagnostics at BEG."
  (romacs-problems beg end))

(defalias 'flymake--project-diagnostics #'romacs-problems-project-diagnostics)
(defalias 'flymake--lookup-type-property #'romacs-problems--type-property)
(defalias 'flymake--severity #'romacs-problems--severity)
(defalias 'flymake-diagnostic-type #'romacs-problem-type)
(defalias 'flymake-diagnostic-backend #'romacs-problem-source)
(defalias 'flymake-diagnostic-origin #'romacs-problem-origin)
(defalias 'flymake-diagnostic-code #'romacs-problem-code)
(defalias 'flymake-diagnostic-message #'romacs-problem-message)
(defalias 'flymake-diagnostic-data #'romacs-problem-data)
(defalias 'flymake-diagnostic-beg #'romacs-problem-beg)
(defalias 'flymake-diagnostic-end #'romacs-problem-end)
(defalias 'flymake-diagnostic-buffer #'romacs-problem-locus)
(defalias 'flymake-diagnostic-text #'romacs-problems-diagnostic-text)
(defalias 'flymake-diagnostic-oneliner #'romacs-problems-diagnostic-oneliner)
(defalias 'flymake-eldoc-function #'romacs-problems-eldoc)
(make-obsolete 'flymake-diagnostic-oneliner
               "use `flymake-diagnostic-text' instead." "Flymake package version 1.4.0")

;;;###autoload
(defun flymake-diag-region (buffer line &optional col)
  "Compute BUFFER's region (BEG . END) corresponding to LINE and COL.
If COL is nil, return a region just for LINE.  Return nil if the
region is invalid.  This function saves match data."
  (condition-case-unless-debug _err
      (romacs-problems-region buffer line col)
    (error (flymake-log :warning "Invalid region line=%s col=%s" line col)
           nil)))

(defalias 'flymake-start #'romacs-problems-start)
(defalias 'flymake-make-report-fn #'romacs-problems-make-report-fn)
(defun flymake-is-running () (romacs-problems-running))
(defalias 'flymake-running-backends #'romacs-problems-running)
(defalias 'flymake-disabled-backends #'romacs-problems-disabled)
(defalias 'flymake-reporting-backends #'romacs-problems-reporting)

(defalias 'flymake-goto-next-error #'romacs-problems-goto-next-error)
(defalias 'flymake-goto-prev-error #'romacs-problems-goto-prev-error)
(defalias 'flymake-show-diagnostic #'romacs-problems-show-diagnostic)
(defalias 'flymake-goto-diagnostic #'romacs-problems-goto-diagnostic)
(defalias 'flymake-show-buffer-diagnostics #'romacs-problems-show-buffer-diagnostics)
(defalias 'flymake-show-project-diagnostics #'romacs-problems-show-project-diagnostics)
(define-obsolete-function-alias 'flymake-show-diagnostics-buffer
  'flymake-show-buffer-diagnostics "1.2.1")

;; Register the existing mode variable, hooks, lighter and map only once.
;;;###autoload
(define-minor-mode flymake-mode
  "Toggle automatic checks and display the problems they find.
Checkers in `flymake-diagnostic-functions' report to Problems.  See
`flymake-start-on-flymake-mode', `flymake-no-changes-timeout' and
`flymake-start-on-save-buffer' for when checks run.

Visit marks with `flymake-goto-next-error' and `flymake-goto-prev-error'.
Use `flymake-show-buffer-diagnostics' or `flymake-show-project-diagnostics'
to list them.  See `flymake-inline-diagnostics' for display options.

Inspect `flymake-running-backends', `flymake-disabled-backends',
`flymake-reporting-backends' and the *Flymake log* buffer for status."
  :group 'flymake :lighter flymake-mode-line-format :keymap flymake-mode-map
  (romacs-problems--toggle))

;;;###autoload
(defun flymake-mode-on ()
  "Turn Flymake mode on."
  (flymake-mode 1))

;;;###autoload
(defun flymake-mode-off ()
  "Turn Flymake mode off."
  (flymake-mode -1))

(make-obsolete 'flymake-mode-on 'flymake-mode "26.1")
(make-obsolete 'flymake-mode-off 'flymake-mode "26.1")

(defun flymake-kill-buffer-hook ()
  "Stop checking this buffer before its local state is discarded."
  (flymake-mode -1))

(defun flymake-find-file-hook ()
  (unless (or flymake-mode
              (null flymake-diagnostic-functions))
    (flymake-mode)
    (flymake-log :warning "Turned on in `flymake-find-file-hook'")))

(provide 'flymake)
;;; flymake.el ends here
