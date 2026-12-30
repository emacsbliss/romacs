;;; grep-edit.el --- Edit grep results in their files  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 1985-1987, 1993-1999, 2001-2026 Free Software
;; Foundation, Inc.

;;; Commentary:
;; An edit of a hit in a Grep buffer is one of its file's line, as in an
;; Occur buffer.  Split from grep.el, which loads this.

;;; Code:

(require 'compile)
(require 'romacs-quantity)

(defun grep-edit--of-source-p (start marker)
  "Whether the row's text from START is still the line of MARKER."
  (let ((text (save-excursion (goto-char start) (buffer-substring-no-properties start (pos-eol)))))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (without-restriction
          (goto-char marker)
          (equal (string-remove-suffix "\r" text) (buffer-substring-no-properties (pos-bol) (pos-eol))))))))

(defun grep-edit--prepare-buffer ()
  "Mark relevant regions read-only, and add relevant occur text-properties.
A row that is not its file's line, as after a change there, stays read-only.
Return how many are."
  (save-excursion
    (goto-char (point-min))
    (let ((inhibit-read-only t)
          (dummy (make-marker))
          (kept 0) match)
      (while (setq match (text-property-search-forward 'compilation-annotation))
        (add-text-properties (prop-match-beginning match) (prop-match-end match)
                             '(read-only t front-sticky t)))
      (goto-char (point-min))
      (while (setq match (text-property-search-forward 'compilation-message))
        (add-text-properties (prop-match-beginning match) (prop-match-end match)
                             '( read-only t occur-prefix t
                                ;; Allow insertion of text right
                                ;; after prefix, but not before.
                                front-sticky t
                                rear-nonsticky t))
        (let ((loc (compilation--message->loc (prop-match-value match)))
              m)
          ;; Update the markers if necessary.
          (unless (and (compilation--loc->marker loc)
                       (marker-buffer (compilation--loc->marker loc)))
            (compilation--update-markers loc dummy compilation-error-screen-columns compilation-first-column))
          (setq m (compilation--loc->marker loc))
          (if (grep-edit--of-source-p (prop-match-end match) m)
              (add-text-properties (prop-match-beginning match)
                                   (or (next-single-property-change
                                        (prop-match-end match)
                                        'compilation-message)
                                       (1+ (pos-eol)))
                                   `(occur-target ((,m . ,m))))
            (cl-incf kept)
            (put-text-property (prop-match-end match) (min (point-max) (1+ (pos-eol))) 'read-only t))))
      kept)))

(defvar-keymap grep-edit-mode-map
  :doc "Keymap for `grep-edit-mode'."
  :parent text-mode-map
  "C-c C-c" #'grep-edit-save-changes)

(defvar grep-edit-mode-hook nil
  "Hooks run when changing to Grep-Edit mode.")

(defvar grep-edit-original-mode-map nil)

(defun grep-edit-mode ()
  "Major mode for editing *grep* buffers.
In this mode, changes to the *grep* buffer are applied to the
originating files.
\\<grep-edit-mode-map>
Type \\[grep-edit-save-changes] to exit Grep-Edit mode, return to Grep
mode.

The only editable texts in a Grep-Edit buffer are the match results."
  (interactive)
  (error "This mode can be enabled only by `grep-change-to-grep-edit-mode'"))
(put 'grep-edit-mode 'mode-class 'special)

(defun grep-change-to-grep-edit-mode ()
  "Switch to `grep-edit-mode' to edit *grep* buffer."
  (interactive)
  (unless (derived-mode-p 'grep-mode)
    (error "Not a Grep buffer"))
  (when (get-buffer-process (current-buffer))
    (error "Cannot switch when grep is running"))
  (setq-local grep-edit-original-mode-map (current-local-map))
  (use-local-map grep-edit-mode-map)
  (let ((kept (grep-edit--prepare-buffer)))
    (setq buffer-read-only nil)
    (setq major-mode 'grep-edit-mode)
    (setq mode-name "Grep-Edit")
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (setq buffer-undo-list nil)
    (add-hook 'after-change-functions #'occur-after-change-function nil t)
    (run-mode-hooks 'grep-edit-mode-hook)
    (message "%s%s" (substitute-command-keys
                     "Editing: Type \\[grep-edit-save-changes] to return to Grep mode")
             (if (zerop kept) ""
               (format ".  %s not as in the file: read-only" (romacs-counted kept "row"))))))

(defun grep-edit-save-changes ()
  "Switch back to Grep mode."
  (interactive)
  (unless (derived-mode-p 'grep-edit-mode)
    (error "Not a Grep-Edit buffer"))
  (remove-hook 'after-change-functions #'occur-after-change-function t)
  (use-local-map grep-edit-original-mode-map)
  (setq buffer-read-only t)
  (setq major-mode 'grep-mode)
  (setq mode-name "Grep")
  (force-mode-line-update)
  (buffer-disable-undo)
  (setq buffer-undo-list t)
  (message "Switching to Grep mode"))

(provide 'grep-edit)
;;; grep-edit.el ends here
