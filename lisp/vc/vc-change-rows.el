;;; vc-change-rows.el --- The rows of change and status views  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A row is a section's heading line, but a hunk's: a file, a commit, a
;; stash, a worktree, or the heading over them.  What names one outlives a
;; refresh, which makes every section anew.

;;; Code:

(require 'romacs-sections)
(require 'romacs-list-select)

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

(provide 'vc-change-rows)
;;; vc-change-rows.el ends here
