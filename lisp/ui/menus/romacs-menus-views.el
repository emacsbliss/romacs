;;; romacs-menus-views.el --- Menus for list views  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Build each menu on the view's current map.  The popup resolves the
;; commands when it opens, so a rebound key follows the user's map.

;;; Code:

(require 'keymap-popup)
(require 'romacs-view-keys)

(defun romacs-menus-views--map (title groups)
  (let ((map (make-sparse-keymap)) (local (current-local-map)) specs)
    (set-keymap-parent map local)
    (while groups
      (let* ((cmd (pop groups)) (label (pop groups))
             (keys (unless (keywordp cmd)
                     (seq-filter #'romacs-key-hint-typed-p (where-is-internal cmd (list local))))))
        (if (cdr keys)
            (progn
              (push (keymap-popup-alias-key (mapcar #'key-description keys)
                                            (romacs-view-keys-binding cmd)) specs)
              (push (list label cmd) specs))
          (push cmd specs)
          (push label specs))))
    (keymap-popup-attach map (nreverse specs) :description title :exit-key "C-g" :flow t)))

(defun romacs-menus-views-xref ()
  "Return the current cross-reference list's menu."
  (romacs-menus-views--map
   "Xref"
   '(:group "Results"
     xref-goto-xref "Open match"
     xref-show-location-at-point "Preview match"
     xref-quit-and-goto-xref "Open match, close view"
     xref-query-replace-in-results "Replace in matches"
     xref-change-to-xref-edit-mode "Edit matches"
     :group "Navigate"
     xref-next-line "Next match"
     xref-prev-line "Previous match"
     xref-next-group "Next group"
     xref-prev-group "Previous group"
     xref-quit-and-pop-marker-stack "Go back and close"
     :group "List"
     revert-buffer "Refresh matches"
     describe-mode "Describe mode"
     quit-window "Close view")))

(defun romacs-menus-views-proced ()
  "Return the current process list's menu."
  (romacs-menus-views--map
   "Proced"
   '(:group "Processes"
     proced-send-signal "Send signal"
     proced-renice "Change priority"
     proced-omit-processes "Hide processes"
     :group "Mark"
     proced-mark "Mark process"
     proced-mark-all "Mark all"
     proced-mark-children "Mark children"
     proced-mark-parents "Mark parents"
     proced-toggle-marks "Invert marks"
     :group "Unmark"
     proced-unmark "Unmark process"
     proced-unmark-backward "Unmark previous"
     proced-unmark-all "Clear marks"
     :group "View"
     proced-filter-interactive "Choose filter"
     proced-refine "Filter by value"
     proced-toggle-tree "Toggle process tree"
     proced-format-interactive "Choose columns"
     :group "Sort"
     proced-sort-pcpu "Sort by CPU"
     proced-sort-pmem "Sort by memory"
     proced-sort-pid "Sort by process ID"
     proced-sort-start "Sort by start time"
     proced-sort-time "Sort by CPU time"
     proced-sort-user "Sort by user"
     proced-sort-interactive "Choose sort field"
     :group "List"
     revert-buffer "Refresh processes"
     quit-window "Close view")))

(defun romacs-menus-views-bookmarks ()
  "Return the current bookmark list's menu."
  (romacs-menus-views--map
   "Bookmark List"
   '(:group "Open"
     bookmark-bmenu-this-window "Open bookmark"
     bookmark-bmenu-other-window "Open in other window"
     bookmark-bmenu-switch-other-window "Preview bookmark"
     bookmark-bmenu-other-frame "Open in other frame"
     bookmark-bmenu-select "Open marked bookmarks"
     :group "Find"
     bookmark-jump "Jump by name"
     bookmark-bmenu-search "Search bookmarks" bookmark-bmenu-locate "Show location"
     bookmark-bmenu-toggle-filenames "Toggle file names"
     :group "Edit"
     bookmark-bmenu-rename "Rename bookmark"
     bookmark-bmenu-relocate "Change location"
     bookmark-bmenu-save "Save bookmarks" bookmark-bmenu-load "Load bookmarks"
     :group "Notes"
     bookmark-bmenu-show-annotation "Show note" bookmark-bmenu-show-all-annotations "Show all notes"
     bookmark-bmenu-edit-annotation "Edit note"
     :group "Mark"
     bookmark-bmenu-mark "Mark bookmark" bookmark-bmenu-mark-all "Mark all"
     bookmark-bmenu-unmark "Unmark bookmark" bookmark-bmenu-backup-unmark "Unmark previous"
     bookmark-bmenu-unmark-all "Clear marks"
     :group "Delete"
     bookmark-bmenu-delete "Flag for deletion"
     bookmark-bmenu-delete-backwards "Flag previous"
     bookmark-bmenu-execute-deletions "Delete flagged bookmarks"
     bookmark-bmenu-delete-all "Flag all for deletion"
     :group "Windows"
     bookmark-bmenu-1-window "Open in one window"
     bookmark-bmenu-2-window "Open beside previous buffer"
     :group "List"
     tabulated-list-sort "Sort by column"
     tabulated-list-widen-current-column "Widen column"
     tabulated-list-narrow-current-column "Narrow column"
     revert-buffer "Refresh list"
     quit-window "Close view")))

(defun romacs-menus-views-problems ()
  "Return the project diagnostics menu."
  (romacs-menus-views--map
   "Project problems"
   '(:group "Problems"
     flymake-goto-diagnostic "Open location"
     flymake-show-diagnostic "Preview location"
     next-error-this-buffer-no-select "Preview next problem"
     previous-error-this-buffer-no-select "Preview previous problem"
     :group "List"
     tabulated-list-filter "Filter problems"
     tabulated-list-sort "Sort by column"
     tabulated-list-widen-current-column "Widen column"
     tabulated-list-narrow-current-column "Narrow column"
     revert-buffer "Refresh problems"
     quit-window "Close view")))

(provide 'romacs-menus-views)
;;; romacs-menus-views.el ends here
