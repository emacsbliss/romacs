;;; romacs-view-keys.el --- A view's keys in its pane header  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Show live key bindings in the pane header for commands registered by
;; romacs-mode-menu.el.  Keep any buffer-local header-line-format, even
;; nil, and leave a non-nil default in place.

;;; Code:

(require 'cl-lib)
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
  ;; Match pane_header/cut.rs embedded_name_budget and process_budget.
  ;; A status reaching half the pane already leaves no hint room below 80.
  ;; Leave two columns between tab and status, and two before the hints.
  (max 0 (- columns (max 18 (/ (* columns 48) 100)) (min 40 status-width) taken 4)))

(defun romacs-view-keys--hints (keys room)
  "Keep the last hint, the menu, as long as it fits in ROOM."
  (let* ((menu (romacs-key-hints (last keys) 'romacs-ui-muted))
         (gap (propertize " · " 'face 'romacs-ui-muted))
         (limit (and room (- room (string-width menu) (if (equal menu "") 0 3))))
         (actions (romacs-key-hints (butlast keys) 'romacs-ui-muted limit)))
    (if (and room (> (string-width menu) room)) ""
      (string-join (delete "" (list actions menu)) gap))))

(defvar compilation-locs)

(defun romacs-view-keys--build (keys)
  "Offer actions from KEYS that apply to the build so far."
  (let* ((proc (get-buffer-process (current-buffer)))
         (running (and proc (process-live-p proc)))
         (omit (unless (and (hash-table-p compilation-locs) (> (hash-table-count compilation-locs) 0))
                 '(compile-goto-error grep-change-to-grep-edit-mode))))
    (when running (push 'recompile omit))
    (let ((actions (if omit (seq-remove (lambda (key) (memq (car key) omit)) keys) keys)))
      (if running (cons '(kill-compilation . "stop") actions) actions))))

(defun romacs-view-keys--taken ()
  "Space occupied by indicators in the focused pane."
  (if (mode-line-window-selected-p)
      (+ (string-width (or (bound-and-true-p romacs-pane-header--seg-editing) ""))
         ;; Selection icon, spaces and a count like "2L 39c".
         (if (region-active-p) 10 0))
    0))

(defun romacs-view-keys--back ()
  (if (mode-line-window-selected-p)
      (string-width (or (bound-and-true-p romacs-pane-header-return) ""))
    0))

(defun romacs-view-keys-status (outcome counts)
  "Keep OUTCOME beside the menu key, then as many whole COUNTS as fit."
  (let* ((shared (zerop (window-header-line-height)))
         (keys (and shared (equal header-line-format '(:eval (romacs-view-keys--header)))
                    (romacs-view-keys--current)))
         (menu (if keys (string-width (romacs-key-hints (last keys) 'romacs-ui-muted)) 0))
         (room (min 40 (romacs-view-keys--room
                        (window-width) 0 (+ menu (romacs-view-keys--taken) (romacs-view-keys--back)))))
         (text outcome))
    (catch 'full
      (dolist (count counts)
        (let ((next (concat text " · " count)))
          (when (> (string-width next) room) (throw 'full nil))
          (setq text next))))
    text))

(defun romacs-view-keys--header ()
  ;; Wdired changes the mode and map in place.
  (when-let* ((keys (romacs-view-keys--current)))
    (let* ((shared (zerop (window-header-line-height)))
           (room (if shared
                     (romacs-view-keys--room
                      (window-width) (if mode-line-process (string-width (format-mode-line mode-line-process)) 0)
                      (romacs-view-keys--taken))
                   (window-width)))
           (back (if shared (romacs-view-keys--back) 0))
           (actions (if (eq (caar keys) 'compile-goto-error) (romacs-view-keys--build keys) keys))
           (hints (romacs-view-keys--hints actions (- room back))))
      ;; Offer the menu key even when the tab needs less than its allowance.
      (when (equal hints "") (setq hints (romacs-view-keys--hints (last actions) room)))
      (unless (equal hints "")
        (romacs-key-hint-escape-percent hints)))))

;; A column line stays below the tab.  Give the renderer one segment
;; per hint so two windows can keep different subsets of the same keys.
(defvar-local romacs-view-keys-first nil "Primary action beside a column header.")
(defvar-local romacs-view-keys-second nil "Second action beside a column header.")
(defvar-local romacs-view-keys-third nil "Remaining actions beside a column header.")
(defvar-local romacs-view-keys-help nil "Menu key beside a column header.")
(defvar-local romacs-view-keys--generation nil)

(defun romacs-view-keys--columns (&rest _)
  "Refresh a column view's pane segments when its bindings change."
  (let ((generation (romacs-key-hint-generation)))
    (unless (eql generation romacs-view-keys--generation)
      (let* ((keys (romacs-view-keys--current))
             (menu (romacs-key-hints (last keys) 'romacs-ui-muted))
             (dot (unless (equal menu "") (propertize " ·" 'face 'romacs-ui-muted)))
             (hints (cl-loop for spec in (butlast keys)
                             for text = (romacs-key-hints (list spec) 'romacs-ui-muted)
                             unless (equal text "") collect text)))
        (setq romacs-view-keys--generation generation
              romacs-view-keys-first (when hints (concat "  " (pop hints) dot))
              romacs-view-keys-second (when hints (concat " " (pop hints) dot))
              romacs-view-keys-third (when hints (concat " " (string-join hints " ") dot))
              romacs-view-keys-help (unless (equal menu "") (concat " " menu)))))))

(defun romacs-view-keys--setup ()
  (when (romacs-view-keys--current)
    (cond
     ((and (boundp 'romacs-pane-header-column-modes)
           (apply #'derived-mode-p romacs-pane-header-column-modes))
      (add-hook 'pre-redisplay-functions #'romacs-view-keys--columns nil t))
     ((not (or (local-variable-p 'header-line-format) (default-value 'header-line-format)))
      (setq-local header-line-format '(:eval (romacs-view-keys--header)))))))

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
