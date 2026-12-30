;;; romacs-view-keys.el --- A view's keys in its pane header  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Show live key bindings in the pane header for commands registered by
;; romacs-mode-menu.el.  Keep any buffer-local header-line-format, even
;; nil, and leave a non-nil default in place.

;;; Code:

(require 'romacs-key-hint)
(require 'seq)

(defvar romacs-view-keys--modes nil
  "Alist of major modes and their header hints, most important first.")

(defvar romacs-view-keys-menu nil
  "Default menu hint to append to each view's keys.")

(defun romacs-view-keys-register (mode keys &optional menu)
  "Show KEYS in MODE's pane header, followed by the key for MENU.
Pass a MENU command if MODE has its own way to open the menu.
KEYS are command and label pairs as in `romacs-key-hints'.  A derived
mode inherits the nearest registration unless it sets its own header."
  (setf (alist-get mode romacs-view-keys--modes)
        (append keys (if menu (list (cons menu "keys")) romacs-view-keys-menu))))

(defun romacs-view-keys--current ()
  (seq-some (lambda (mode) (alist-get mode romacs-view-keys--modes))
            (derived-mode-all-parents major-mode)))

(defun romacs-view-keys--room (columns status-width taken)
  "Room for hints in COLUMNS beside STATUS-WIDTH and TAKEN indicator columns."
  ;; Match pane_header/cut.rs embedded_name_budget and render.rs PROCESS_MAX.
  ;; Leave two columns between tab and status, and two before the hints.
  (max 0 (- columns (max 18 (/ (* columns 48) 100)) (min 24 status-width) taken 4)))

(defun romacs-view-keys--header ()
  ;; Wdired changes the mode and map in place.
  (when-let* ((keys (romacs-view-keys--current)))
    (let* ((room (when (and mode-line-process (zerop (window-header-line-height)))
                   (romacs-view-keys--room
                    (window-width) (string-width (format-mode-line mode-line-process))
                    (if (mode-line-window-selected-p)
                        (+ (string-width (or (bound-and-true-p romacs-pane-header--seg-editing) ""))
                           ;; Selection icon, spaces and a count like "2L 39c".
                           (if (region-active-p) 10 0))
                      0))))
           (hints (romacs-key-hints keys nil room)))
      (unless (equal hints "")
        (romacs-key-hint-escape-percent hints)))))

(defun romacs-view-keys--setup ()
  (unless (or (local-variable-p 'header-line-format)
              (default-value 'header-line-format))
    (when (romacs-view-keys--current)
      (setq-local header-line-format '(:eval (romacs-view-keys--header))))))

(add-hook 'after-change-major-mode-hook #'romacs-view-keys--setup)

(declare-function romacs-list-highlight "romacs-list-select" ())

(defun romacs-view-keys--next-error ()
  ;; From a source window the list gets no post-command hook.
  (when (and (buffer-live-p next-error-last-buffer)
             (fboundp 'romacs-list-highlight))
    (with-current-buffer next-error-last-buffer
      (romacs-list-highlight))))

(add-hook 'next-error-hook #'romacs-view-keys--next-error)

(provide 'romacs-view-keys)
;;; romacs-view-keys.el ends here
