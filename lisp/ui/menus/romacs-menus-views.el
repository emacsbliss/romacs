;;; romacs-menus-views.el --- Menus for list views  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Build each menu on the view's current map.  The popup resolves the
;; commands when it opens, so a rebound key follows the user's map.

;;; Code:

(require 'cl-lib)
(require 'keymap-popup)
(require 'romacs-view-keys)

(defun romacs-menus-views--keys (command local)
  "Return the typed keys of COMMAND in LOCAL."
  (seq-filter #'romacs-key-hint-typed-p (where-is-internal command (list local))))

(defun romacs-menus-views--row (command label local)
  "Return the binding and row of COMMAND, named LABEL, for its keys in LOCAL."
  (let ((keys (romacs-menus-views--keys command local)))
    (if (cdr keys)
        (list (keymap-popup-alias-key (mapcar #'key-description keys)
                                      (romacs-view-keys-binding command))
              (list label command))
      (list command label))))

(defun romacs-menus-views--commands (groups)
  "Return the commands that GROUPS name, those of a submenu too."
  (let (commands)
    (while groups
      (let ((item (pop groups)))
        (if (consp item) (setq commands (nconc (romacs-menus-views--commands (cdr item)) commands))
          (unless (keywordp item) (push item commands))
          (pop groups))))
    commands))

(defun romacs-menus-views--prefix (commands all local)
  "Return the key in LOCAL, a vector, that most of COMMANDS are right under.
It opens a menu, which takes all that is under it: nothing else of ALL the
commands is there.  Return nil if no key is so.  A menu cannot open at two."
  (let ((counts (make-hash-table)) (taken (make-hash-table)) (most 1) best)
    (dolist (command all)
      (dolist (key (romacs-menus-views--keys command local))
        (unless (or (length= key 1) (and (length= key 2) (memq command commands)))
          (puthash (aref key 0) t taken))))
    (dolist (command commands (and best (vector best)))
      (dolist (first (seq-uniq (cl-loop for key in (romacs-menus-views--keys command local)
                                        when (length= key 2) collect (aref key 0))))
        (when (and (not (gethash first taken)) (> (cl-incf (gethash first counts 0)) most))
          (setq most (gethash first counts) best first))))))

(defun romacs-menus-views--under (groups prefix local)
  "Split GROUPS into those of the commands under PREFIX in LOCAL and the rest."
  (cl-loop for (item label) on groups by #'cddr
           if (or (keywordp item)
                  (seq-some (lambda (key) (equal (seq-subseq key 0 -1) prefix))
                            (romacs-menus-views--keys item local)))
           nconc (list item label) into under
           else nconc (list item label) into rest
           finally return (cons under rest)))

(defun romacs-menus-views--submenu (label groups all local)
  "Return the rows of LABEL, whose GROUPS LOCAL binds under a prefix.
Commands the user bound under another prefix have a menu there, where
`romacs-menus-views--prefix' finds one.  The others have rows of their own."
  (if-let* ((commands (romacs-menus-views--commands groups))
            (prefix (romacs-menus-views--prefix commands all local)))
      (pcase-let ((`(,under . ,rest) (romacs-menus-views--under groups prefix local)))
        (append (list (key-description prefix)
                      (list label :keymap (romacs-menus-views--map label under (lookup-key local prefix))))
                (romacs-menus-views--submenu label rest all local)))
    (cl-loop for (item name) on groups by #'cddr
             unless (keywordp item)
             append (romacs-menus-views--row item (format "%s: %s" label name) local))))

(defun romacs-menus-views--map (title groups &optional local)
  "Return the menu TITLE of GROUPS on the keymap LOCAL, by default the view's.
GROUPS holds commands and their labels, and `:group' and a group's name.
A list (LABEL . GROUPS) is a submenu of the commands under one prefix."
  (let ((map (make-sparse-keymap)) (local (or local (current-local-map)))
        (all (romacs-menus-views--commands groups)) specs)
    (set-keymap-parent map local)
    (while groups
      (let ((item (pop groups)))
        (push (cond ((consp item) (romacs-menus-views--submenu (car item) (cdr item) all local))
                    ((keywordp item) (list item (pop groups)))
                    (t (romacs-menus-views--row item (pop groups) local)))
              specs)))
    (keymap-popup-attach map (apply #'append (nreverse specs)) :description title :exit-key "C-g" :flow t)))

(defun romacs-menus-views-xref ()
  "Return the current cross-reference list's menu."
  (romacs-menus-views--map
   "Xref"
   '(:group "Results"
     xref-goto-xref "Open match"
     xref-show-location-at-point "Preview"
     xref-quit-and-goto-xref "Open and close"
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
     quit-window "Close")))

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
     quit-window "Close")))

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
     quit-window "Close")))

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
     quit-window "Close")))

;;; Packages and files

(defun romacs-menus-views-packages ()
  "Return the current package list's menu."
  (romacs-menus-views--map
   "Packages"
   '(:group "Open"
     package-menu-describe-package "Describe package"
     package-browse-url "Open website"
     package-report-bug "Report a bug"
     :group "Mark"
     package-menu-mark-install "Mark to install"
     package-menu-mark-delete "Mark to delete"
     package-menu-mark-upgrades "Mark all upgrades"
     package-menu-mark-obsolete-for-deletion "Mark obsolete to delete"
     package-menu-mark-unmark "Unmark package"
     package-menu-backup-unmark "Unmark previous"
     package-menu-execute "Install or delete"
     :group "Show"
     ("Filter"
      :group "Text"
      package-menu-filter-by-name "Name"
      package-menu-filter-by-description "Description"
      package-menu-filter-by-name-or-description "Name or description"
      package-menu-filter-by-keyword "Keyword"
      :group "Package"
      package-menu-filter-by-archive "Archive"
      package-menu-filter-by-status "Status"
      package-menu-filter-by-version "Version"
      :group "Marks and upgrades"
      package-menu-filter-marked "Marked only"
      package-menu-filter-upgradable "Upgrades only"
      package-menu-clear-filter "All packages")
     package-menu-toggle-hiding "Toggle hidden packages"
     package-menu-hide-package "Hide by name"
     :group "List"
     tabulated-list-sort "Sort by column"
     tabulated-list-widen-current-column "Widen column"
     tabulated-list-narrow-current-column "Narrow column"
     revert-buffer "Refresh packages"
     package-menu-quick-help "Show main keys"
     quit-window "Close")))

(defun romacs-menus-views-recent-files ()
  "Return the current list of recent files' menu.
The digits stand beside the files in the list; the first is here for all."
  (romacs-menus-views--map
   "Recent files"
   '(:group "Open"
     recentf-list-open "Open file"
     recentf-open-most-recent-file-1 "Open by number"
     recentf-list-toggle "Fold or unfold"
     :group "Mark"
     recentf-list-mark "Mark file"
     recentf-list-unmark "Unmark file"
     recentf-list-remove "Remove from list"
     :group "Move"
     romacs-list-next "Next file"
     romacs-list-previous "Previous file"
     :group "List"
     recentf-list-filter "Filter files"
     revert-buffer "Refresh files"
     describe-mode "Describe mode"
     quit-window "Close")))

;;; Version control

(defun romacs-menus-views-log ()
  "Return the current commit log's menu, in the words of VC status."
  (romacs-menus-views--map
   "Log"
   '(:group "Commit"
     vc-log-graph-show-commit "Show commit"
     vc-log-graph-describe "Describe commit"
     vc-log-graph-copy-id "Copy commit ID"
     vc-log-graph-mark "Mark or unmark"
     vc-log-graph-show-marked "Compare with marked"
     :group "History"
     vc-ops-branch-map-popup "Branch"
     vc-ops-merge-map-popup "Merge"
     vc-ops-rebase-map-popup "Rebase"
     vc-ops-cherry-pick-map-popup "Cherry-pick"
     vc-ops-revert-map-popup "Revert"
     vc-ops-reset-map-popup "Reset"
     vc-ops-tag-map-popup "Tag"
     vc-ops-bisect-map-popup "Bisect"
     vc-ops-stash-map-popup "Stash"
     :group "Remotes"
     vc-ops-fetch-map-popup "Fetch"
     vc-ops-pull-map-popup "Pull"
     vc-ops-push-map-popup "Push"
     :group "Move"
     romacs-list-next "Next commit"
     romacs-list-previous "Previous commit"
     :group "List"
     romacs-list-rows-filter "Filter commits"
     vc-log-filter-map-popup "Choose what is listed"
     vc-log-graph-refresh "Refresh log"
     describe-mode "Describe mode"
     quit-window "Close")))

(defun romacs-menus-views-reflog ()
  "Return the current reflog's menu, in the words of the log's."
  (romacs-menus-views--map
   "Reflog"
   '(:group "Commit"
     vc-reflog-show-commit "Show commit"
     vc-reflog-copy-id "Copy commit ID"
     :group "History"
     vc-ops-branch-map-popup "Branch"
     vc-ops-cherry-pick-map-popup "Cherry-pick"
     vc-ops-reset-map-popup "Reset"
     :group "Move"
     romacs-list-next "Next entry"
     romacs-list-previous "Previous entry"
     :group "List"
     romacs-list-rows-filter "Filter entries"
     vc-reflog-refresh "Refresh reflog"
     describe-mode "Describe mode"
     quit-window "Close")))

(defun romacs-menus-views-review ()
  "Return the current list of work in flight's menu."
  (romacs-menus-views--map
   "Review"
   '(:group "Open"
     vc-review-show "Show change"
     vc-review-show-uncommitted "Show uncommitted change"
     vc-review-log "Show log"
     vc-review-dired "Open directory"
     :group "Work"
     vc-review-work-map-popup "Land or drop"
     vc-review-describe "Show location"
     vc-review-copy-branch "Copy branch name"
     :group "Move"
     romacs-list-next "Next work"
     romacs-list-previous "Previous work"
     :group "List"
     vc-review-toggle-settled "Show or hide settled"
     vc-review-refresh "Refresh work"
     describe-mode "Describe mode"
     quit-window "Close")))

(defun romacs-menus-views-change ()
  "Return the current change's menu."
  (romacs-menus-views--map
   "Change"
   '(:group "Review"
     vc-change-visit "Open source"
     vc-change-toggle-reviewed "Mark file reviewed or not"
     vc-change-next-unreviewed "Next file to review"
     vc-change-revert "Revert at point"
     :group "Move"
     romacs-sections-forward "Next heading"
     romacs-sections-backward "Previous heading"
     romacs-sections-forward-sibling "Next of same level"
     romacs-sections-backward-sibling "Previous of same level"
     romacs-sections-up "Up a level"
     :group "Fold"
     romacs-sections-toggle "Fold or unfold"
     romacs-sections-toggle-all "Fold or unfold all"
     vc-change-toggle-message "Show or hide message"
     :group "View"
     vc-change-refresh "Refresh change"
     describe-mode "Describe mode"
     quit-window "Close")))

;;; Debugger

(defun romacs-menus-views-debugger ()
  "Return the debugger's menu."
  (romacs-menus-views--map
   "Debugger"
   '(:group "Run"
     debugger-continue "Continue"
     debugger-step-through "Step through"
     debugger-jump "Run until frame exits"
     debugger-return-value "Return a value"
     debugger-quit "Quit to top level"
     abort-recursive-edit "Abort this level"
     :group "Look"
     backtrace-toggle-locals "Show or hide locals"
     debugger-eval-expression "Evaluate expression"
     debugger-record-expression "Evaluate and record"
     backtrace-help-follow-symbol "Describe symbol"
     :group "Frame"
     debugger-frame "Stop when frame exits"
     debugger-frame-clear "Do not stop at exit"
     backtrace-forward-frame "Next frame"
     backtrace-backward-frame "Previous frame"
     debugger-list-functions "List debugged functions"
     :group "Print"
     backtrace-expand-ellipses "Expand \"...\""
     backtrace-multi-line "On many lines"
     backtrace-single-line "On one line"
     backtrace-toggle-print-circle "Show or hide shared parts"
     backtrace-toggle-print-gensym "Show or hide uninterned"
     :group "View"
     revert-buffer "Refresh backtrace"
     describe-mode "Describe mode")))

(provide 'romacs-menus-views)
;;; romacs-menus-views.el ends here
