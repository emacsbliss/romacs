;;; gnosis-dashboard-table.el --- Native rows for dashboard tables  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;; Copyright (C) 2023-2026  Free Software Foundation, Inc.

;; Author: Thanos Apollo <public@thanosapollo.org>
;; Keywords: extensions
;; URL: https://thanosapollo.org/projects/gnosis

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Weak notes and History use tabulated lists.  Project marks after every
;; print, including native sorts, filters and column width changes.

;;; Code:

(require 'tabulated-list)
(require 'romacs-list)

(defvar gnosis-dashboard-table-after-insert-functions nil
  "Hook run with the bounds BEG and END of rows just drawn.
Every print of the table runs it over the whole table, native commands'
too (sorting, filtering, widening a column), once the table was printed
by `gnosis-dashboard-table-print'.")

(defun gnosis-dashboard-table--drawn ()
  "Run the decoration hook over the whole table."
  (run-hook-with-args 'gnosis-dashboard-table-after-insert-functions (point-min) (point-max)))

(defun gnosis-dashboard-table-print (&optional remember-pos)
  "Print `tabulated-list-entries' anew, as `tabulated-list-print' does.
A function `tabulated-list-groups' is called first, so a view can refuse.
With REMEMBER-POS, point stays on its row and column.  This and every
later print of the table run `gnosis-dashboard-table-after-insert-functions'."
  (add-hook 'romacs-list-highlight-hook #'gnosis-dashboard-table--drawn nil t)
  (tabulated-list-print remember-pos))

(defun gnosis-dashboard-table-goto (id)
  "Move to the row of ID when it is shown; return non-nil if so.
IDs compare with `equal'."
  (if (or (fixnump id) (symbolp id))
      (when-let* ((at (text-property-any (point-min) (point-max) 'tabulated-list-id id)))
        (goto-char at))
    (romacs-list-goto id)))

(provide 'gnosis-dashboard-table)
;;; gnosis-dashboard-table.el ends here
