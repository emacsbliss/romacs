;;; romacs-problems-mode.el --- Run checkers and present their status  -*- lexical-binding: t; -*-

;; Copyright (C) 2003-2026 Free Software Foundation, Inc.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; `flymake-mode': its options, hooks, menu and mode-line counts.
;; Adapted from GNU flymake.el.

;;; Code:

(require 'romacs-problems-display)
(require 'romacs-problems-list)
(require 'mwheel)

;; Keep the option and hook names saved by packages and pane headers.
(make-obsolete-variable 'flymake-start-syntax-check-on-newline
		        "can check on newline in post-self-insert-hook"
                        "27.1")

(defcustom flymake-no-changes-timeout 0.5
  "Time to wait after last change before automatically checking buffer.
If nil, never start checking buffer automatically like this."
  :group 'flymake
  :type '(choice (number :tag "Timeout in seconds")
                 (const :tag "No check on timeout" nil)))

(defcustom flymake-gui-warnings-enabled t
  "Enables/disables GUI warnings."
  :group 'flymake
  :type 'boolean)
(make-obsolete-variable 'flymake-gui-warnings-enabled
			"it no longer has any effect." "26.1")

(define-obsolete-variable-alias 'flymake-start-syntax-check-on-find-file
  'flymake-start-on-flymake-mode "26.1")

(defcustom flymake-start-on-flymake-mode t
  "If non-nil, start syntax check when `flymake-mode' is enabled.
Specifically, start it when the buffer is actually displayed."
  :group 'flymake
  :version "26.1"
  :type 'boolean)

(defcustom flymake-start-on-save-buffer t
  "If non-nil, start syntax check when a buffer is saved.
Specifically, start it when the saved buffer is actually displayed."
  :group 'flymake
  :version "27.1"
  :type 'boolean)

(defcustom flymake-log-level -1
  "Obsolete and ignored variable."
  :group 'flymake
  :type 'integer)
(make-obsolete-variable 'flymake-log-level
			"it is superseded by `warning-minimum-log-level.'"
                        "26.1")

(defcustom flymake-wrap-around t
  "If non-nil, moving to errors wraps around buffer boundaries."
  :group 'flymake
  :version "26.1"
  :type 'boolean)

(defcustom flymake-suppress-zero-counters :warning
  "Control appearance of zero-valued diagnostic counters in mode line.

If set to t, suppress all zero counters.  If set to a severity
symbol like `:warning' (the default) suppress zero counters less
severe than that severity, according to `warning-numeric-level'.
If set to nil, don't suppress any zero counters."
  :group 'flymake
  :type 'symbol)

(defun romacs-problems--refresh-display (changed)
  "Refresh listings and lines whose text moved without changing marks.
Buffers in CHANGED already refreshed their lines on the mark change."
  (when (and flymake-mode (not (memq (current-buffer) changed)))
    (romacs-problems--annotate-lines))
  (romacs-problems--refresh-lists (current-buffer) changed))

(defun romacs-problems--marks-changed ()
  "Show annotations for the new marks, including ones from other buffers."
  (when flymake-mode (romacs-problems--annotate-lines)))

(add-hook 'romacs-problems-before-check-hook #'romacs-problems--prepare-display)
(add-hook 'romacs-problems-prepare-functions #'romacs-problems--settle-looks)
(add-hook 'romacs-problems-reported-functions #'romacs-problems--refresh-display)
(add-hook 'romacs-problems-changed-hook #'romacs-problems--marks-changed)

(defun romacs-problems--check-clone ()
  "Have this buffer, a clone, ask for checks apart from the one it is of.
The timer it has is that one's.  What was marked stays until a check."
  (setq flymake-timer nil)
  (romacs-problems-clear-annotations t)
  (romacs-problems--await-change))

(defvar flymake-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map
                `[,flymake-fringe-indicator-position mouse-1]
                #'flymake-show-buffer-diagnostics)
    map)
  "Keymap for `flymake-mode'")

(defun romacs-problems--toggle ()
  "Apply this buffer's new `flymake-mode' setting."
  (dolist (entry '((after-save-hook . flymake-after-save-hook)
                   (kill-buffer-hook . flymake-kill-buffer-hook)
                   (change-major-mode-hook . flymake-kill-buffer-hook)
                   (clone-indirect-buffer-hook . romacs-problems--check-clone)
                   (clone-buffer-hook . romacs-problems--check-clone)
                   (eldoc-documentation-functions . flymake-eldoc-function)))
    (if flymake-mode
        (add-hook (car entry) (cdr entry) (and (eq (car entry) 'eldoc-documentation-functions) -50) t)
      (remove-hook (car entry) (cdr entry) t)))
  (if flymake-mode
      (progn
        (romacs-problems--await-change)
        (when (and (eq flymake-indicator-type 'margins) flymake-autoresize-margins)
          (romacs-problems--resize-margins))
        (romacs-problems-show)
        (when flymake-start-on-flymake-mode (flymake-start t)))
    (remove-hook 'after-change-functions 'flymake-after-change-function t)
    (romacs-problems--restore-margins)
    (when flymake-timer (cancel-timer flymake-timer) (setq flymake-timer nil))
    (romacs-problems-hide)
    (romacs-problems--follow-annotations nil)
    (romacs-problems-clear-annotations))
  (romacs-problems--refresh-lists (current-buffer)))

(easy-menu-define flymake-menu flymake-mode-map "Flymake menu."
  '("Flymake"
    [ "Go to next problem"      flymake-goto-next-error t ]
    [ "Go to previous problem"  flymake-goto-prev-error t ]
    [ "Check now"               flymake-start t ]
    [ "List all problems"       flymake-show-buffer-diagnostics t ]
    "--"
    [ "Go to log buffer"        flymake-switch-to-log-buffer t ]
    [ "Turn off Flymake"        flymake-mode t ]))

(defcustom flymake-mode-line-format
  '(" " flymake-mode-line-title flymake-mode-line-exception
    flymake-mode-line-counters)
  "Mode line construct for customizing Flymake information."
  :group 'flymake
  :type '(repeat (choice string symbol)))

(defcustom flymake-mode-line-counter-format
  '("["
    flymake-mode-line-error-counter
    flymake-mode-line-warning-counter
    flymake-mode-line-note-counter "]")
  "Mode-line construct for formatting Flymake diagnostic counters.
This is a suitable place for placing the `flymake-mode-line-error-counter',
`flymake-mode-line-warning-counter' and `flymake-mode-line-note-counter'
constructs.
Separating each of these with space is not necessary."
  :group 'flymake
  :type '(repeat (choice string symbol)))

(defcustom flymake-mode-line-lighter "Flymake"
  "The string to use in the Flymake mode line."
  :group 'flymake
  :type 'string
  :version "29.1")

(defvar flymake-mode-line-title '(:eval (romacs-problems--mode-line-title))
  "Mode-line construct to show Flymake's mode name and menu.")

(defvar flymake-mode-line-exception '(:eval (romacs-problems--mode-line-exception))
  "Mode-line construct to report on exceptional Flymake status.")

(defvar flymake-mode-line-counters '(:eval (romacs-problems--mode-line-counters))
  "Mode-line construct for counting Flymake diagnostics.
The counters are only placed if some Flymake backend initialized
correctly.")

(defvar flymake-mode-line-error-counter
  '(:eval (romacs-problems--mode-line-counter :error))
  "Mode line count of errors in this buffer.")
(defvar flymake-mode-line-warning-counter
  '(:eval (romacs-problems--mode-line-counter :warning))
  "Mode line count of warnings in this buffer.")
(defvar flymake-mode-line-note-counter
  '(:eval (romacs-problems--mode-line-counter :note))
  "Mode line count of notes in this buffer.")

(put 'flymake-mode-line-format 'risky-local-variable t)
(put 'flymake-mode-line-title 'risky-local-variable t)
(put 'flymake-mode-line-exception 'risky-local-variable t)
(put 'flymake-mode-line-counters 'risky-local-variable t)
(put 'flymake-mode-line-error-counter 'risky-local-variable t)
(put 'flymake-mode-line-warning-counter 'risky-local-variable t)
(put 'flymake-mode-line-note-counter 'risky-local-variable t)

(defun romacs-problems--mode-line-title ()
  `(:propertize
    ,flymake-mode-line-lighter
    mouse-face mode-line-highlight
    help-echo
    ,(lambda (w &rest _)
       (with-current-buffer (window-buffer w)
         (concat
          (when-let* ((runs (romacs-problems--runs)))
            (concat
             (format "%s known backends\n"  (hash-table-count runs))
             (format "%s running\n" (length (romacs-problems-running)))
             (format "%s disabled\n" (length (romacs-problems-disabled)))))
          "mouse-1: Display minor mode menu\n"
          "mouse-2: Show help for minor mode")))
    keymap
    ,(let ((map (make-sparse-keymap)))
       (define-key map [mode-line down-mouse-1]
         flymake-menu)
       (define-key map [mode-line down-mouse-3]
         flymake-menu)
       (define-key map [mode-line mouse-2]
         (lambda ()
           (interactive)
           (describe-function 'flymake-mode)))
       map)))

(defun romacs-problems--mode-line-exception ()
  "Helper for `flymake-mode-line-exception'."
  (let* ((runs (romacs-problems--runs))
         (running (romacs-problems-running))
         (waiting (cl-set-difference running (romacs-problems-reporting)))
         (status (cond ((or (null runs) (zerop (hash-table-count runs)))
                        '("?" nil "No known backends"))
                       (waiting
                        `("Wait" compilation-mode-line-run
                          ,(format "Waiting for %s running backend(s)" (length waiting))))
                       ((and (null running) (romacs-problems-disabled))
                        '("!" compilation-mode-line-run "All backends disabled")))))
    (when status
      (pcase-let ((`(,ind ,face ,explain) status))
        `(":" (:propertize ,ind face ,face help-echo ,explain
                           keymap ,(let ((map (make-sparse-keymap)))
                                     (define-key map [mode-line mouse-1] 'flymake-switch-to-log-buffer)
                                     map)))))))

(defun romacs-problems--mode-line-counters ()
  (when (romacs-problems-running) flymake-mode-line-counter-format))

(defun romacs-problems--scroll (event step)
  "Visit the next problem of the counter under EVENT, moving by STEP."
  (let* ((start (event-start event))
         (string (posn-string start))
         (type (get-text-property (cdr string) 'flymake--diagnostic-type (car string))))
    (with-selected-window (posn-window start)
      (romacs-problems-goto-next-error step (list type) t))))

(defun romacs-problems--scroll-prev (event)
  "Visit the previous problem matching the counter under EVENT."
  (interactive "e" flymake-mode)
  (romacs-problems--scroll event -1))

(defun romacs-problems--scroll-next (event)
  "Visit the next problem matching the counter under EVENT."
  (interactive "e" flymake-mode)
  (romacs-problems--scroll event 1))

(defvar romacs-problems--mode-line-counter-map
  (let ((map (make-sparse-keymap)))
    ;; BEWARE: `mouse-wheel-UP-event' corresponds to `wheel-DOWN' events
    ;; and vice versa!!
    (with-no-warnings
      (define-key map (vector 'mode-line mouse-wheel-down-event)
                  #'romacs-problems--scroll-prev)
      (define-key map [mode-line wheel-down]
                  #'romacs-problems--scroll-next)
      (define-key map (vector 'mode-line mouse-wheel-up-event)
                  #'romacs-problems--scroll-next)
      (define-key map [mode-line wheel-up]
                  #'romacs-problems--scroll-prev))
    (define-key map [mode-line mouse-1]
                  #'flymake-show-buffer-diagnostics)
    map))

(defun romacs-problems--mode-line-counter (type)
  "Show TYPE's count from the same tally as the pane header."
  (let ((count (nth (pcase type (:error 0) (:warning 1) (_ 2)) (romacs-problems-counts)))
        (face (romacs-problems--type-property type 'mode-line-face 'compilation-error)))
    (when (or (cl-plusp count)
              (cond ((eq flymake-suppress-zero-counters t)
                     nil)
                    (flymake-suppress-zero-counters
                     (>= (romacs-problems--severity type)
                         (warning-numeric-level
                          flymake-suppress-zero-counters)))
                    (t t)))
      `(,(if (eq type :error) "" '(:propertize " "))
        (:propertize
         ,(format "%d" count)
         face ,face
         mouse-face mode-line-highlight
         help-echo ,(format "Number of %s; scroll mouse to view."
                            (cond
                             ((eq type :error) "errors")
                             ((eq type :warning) "warnings")
                             ((eq type :note) "notes")
                             (t (format "%s diagnostics" type))))
         flymake--diagnostic-type ,type
         keymap ,romacs-problems--mode-line-counter-map)))))

(provide 'romacs-problems-mode)
;;; romacs-problems-mode.el ends here
