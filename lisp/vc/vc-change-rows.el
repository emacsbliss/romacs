;;; vc-change-rows.el --- The rows of change and status views  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A row is a section's heading line, but a hunk's: a file, a commit, a
;; stash, a worktree, or the heading over them.  What names one outlives a
;; refresh, which makes every section anew.  A file's fits the narrowest
;; window of its buffer, and is drawn again in place as that changes.

;;; Code:

(require 'romacs-sections)
(require 'romacs-list-select)
(require 'vc-change-marks)
(require 'vc-file-row)
(require 'vc-fit)
(require 'vc-icon)

;;;; What names a row

(defun vc-change-row-kind (section)
  "The kind of the top section SECTION is in, nil in a view without kinds."
  (plist-get (romacs-section-data (romacs-sections-top section)) :kind))

(defun vc-change-row-key (section)
  "What names SECTION over a refresh: (KIND . ID)."
  (let ((data (romacs-section-data section)))
    (cons (vc-change-row-kind section)
          (or (plist-get data :file)
              (plist-get (plist-get data :commit) :id)
              (plist-get (plist-get data :worktree) :path)
              (and (plist-get data :worktrees-more) 'more)))))

(defun vc-change-row-name ()
  "What names the row whose line starts at point, or nil: a hunk's lines
have their own colours."
  (when-let* ((section (romacs-sections-at))
              ((romacs-sections-heading-p section))
              ((not (plist-get (romacs-section-data section) :hunk))))
    (vc-change-row-key section)))

;;;; A file's row

(defvar-local vc-change--reviewed nil "Files marked reviewed: `vc-change--review-key' keys to t.")

(defun vc-change--reviewed-p (entry)
  "Whether ENTRY is marked reviewed."
  (and vc-change--reviewed (gethash (vc-change--review-key entry) vc-change--reviewed)))

(defun vc-change--file-layout (files &optional largest)
  "How FILES' rows are laid out in the buffer's windows as they are now, what
`vc-change--file-heading' takes after a file: (WIDTH LARGEST COLUMNS).
LARGEST is the bars' scale, by default the most lines one of FILES changed."
  (let ((columns (vc-fit-columns)) (largest (or largest (vc-file-row-largest files))))
    (list (vc-file-row-width files (- columns 2) largest) largest columns)))

(defun vc-change--file-heading (entry width largest &optional columns)
  "ENTRY's heading line in COLUMNS (`vc-file-row'), dimmed when marked reviewed."
  (let* ((reviewed (vc-change--reviewed-p entry))
         (line (concat (if reviewed (or (vc-icon 'check) "+") " ") " "
                       (vc-file-row entry width largest (and columns (- columns 2))))))
    (when reviewed (add-face-text-property 0 (length line) 'vc-change-reviewed t line))
    line))

(defun vc-change-fit-files (sections &optional largest)
  "Draw the rows of SECTIONS, a group of files', again for the buffer's
windows as they are now, each in place: its patch and fold stay.  LARGEST is
as for `vc-change--file-layout'."
  (let ((layout (vc-change--file-layout (mapcar #'romacs-section-data sections) largest)))
    (dolist (section sections)
      (romacs-sections-set-heading section (apply #'vc-change--file-heading (romacs-section-data section) layout)))
    (romacs-list-highlight)))

(provide 'vc-change-rows)
;;; vc-change-rows.el ends here
