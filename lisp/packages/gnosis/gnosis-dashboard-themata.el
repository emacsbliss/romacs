;;; gnosis-dashboard-themata.el --- Themata view of the Gnosis dashboard  -*- lexical-binding: t; -*-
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

;; Browse, filter and edit themata in a dashboard table.

;;; Code:

(require 'gnosis-dashboard-rows)

(defun gnosis-dashboard-edit-thema ()
  "Edit the thema at point in the current database-owned view."
  (interactive)
  (gnosis-dashboard--command-owner)
  (gnosis-edit-thema (or (gnosis-dashboard--row-id) (user-error "No thema here"))))

(defun gnosis-dashboard-suspend-thema ()
  "Suspend or unsuspend themata.
With \\[universal-argument], unsuspend.  Without it, suspend.
For a single thema, toggle its current value even when marked.
Retain marks if confirmation is declined or the operation fails."
  (interactive nil gnosis-dashboard-themata-mode)
  (let* ((owner (gnosis-dashboard--command-owner))
         (ids (gnosis-dashboard--target-ids))
         (suspend-value (if (= (length ids) 1)
                            (if (gnosis-suspended-p (car ids)) 0 1)
                          (if current-prefix-arg 0 1)))
         (action (if (= suspend-value 1) "Suspend" "Unsuspend")))
    (when (y-or-n-p (if (= (length ids) 1)
                       (format "%s thema? " action)
                     (format "%s %d themata? " action (length ids))))
      (gnosis-dashboard--command-owner owner)
      (gnosis-toggle-suspend-themata ids suspend-value t)
      (gnosis-dashboard--clear-marks)
      (gnosis-dashboard--update-entries ids)
      (when (and (not current-prefix-arg) (> (length ids) 1))
        (message "Use %s to unsuspend."
                 (propertize "C-u s" 'face 'font-lock-constant-face))))))

(defun gnosis-dashboard-delete ()
  "Delete marked themata or thema at point."
  (interactive nil gnosis-dashboard-themata-mode)
  (let ((owner (gnosis-dashboard--command-owner))
        (ids (gnosis-dashboard--target-ids)))
    (when (y-or-n-p (format "Delete %d themata?" (length ids)))
      (gnosis-dashboard--command-owner owner)
      (gnosis-delete-themata ids)
      (gnosis-dashboard--clear-marks)
      (gnosis-dashboard--remove-entries ids))))

(defun gnosis-dashboard-search-thema (&optional str)
  "Search for themata with STR."
  (interactive)
  ;; Save current themata view and position to history
  ;; before showing new search results
  (when gnosis-dashboard-themata-current-ids
    (gnosis-dashboard--push-current-view))
  (gnosis-dashboard-output-themata
   (gnosis-collect-thema-ids
    :query (or str (read-string "Search for thema: ")))))

(defun gnosis-dashboard-filter-themata (&optional str ids)
  "Filter themata IDS by searching within them for STR.
If IDS is not provided, use current themata being displayed."
  (interactive)
  (let* ((owner (unless ids (gnosis-dashboard--command-owner)))
         (ids (or ids gnosis-dashboard-themata-current-ids))
         (query (or str (read-string "Filter current themata: "))))
    (when owner (gnosis-dashboard--command-owner owner))
    ;; Validate inputs
    (unless ids (user-error "No themata to filter"))
    (when (string-empty-p query) (user-error "Search query cannot be empty"))
    (let* ((matches (gnosis-collect-thema-ids :query query))
           (filtered (if (eq ids 'all) matches (gnosis-dashboard--keep ids matches))))
      (if filtered
          (progn
            ;; Save current position and IDs to history
            (gnosis-dashboard--push-current-view)
            (gnosis-dashboard-output-themata filtered))
        (message "No themata match the filter")))))

(defun gnosis-dashboard-themata-show-new (max-reviews)
  "Show themata with at most MAX-REVIEWS total reviews.
With prefix arg, prompt for count.  Default 0 (never reviewed)."
  (interactive (list (if current-prefix-arg
                         (read-number "Max reviews: " 0)
                       0)))
  (let ((ids (gnosis-get-themata-by-reviews max-reviews)))
    (if ids
        (progn
          (setq gnosis-dashboard--history nil)
          (gnosis-dashboard-output-themata ids))
      (message "No themata with at most %d reviews" max-reviews))))

(defun gnosis-dashboard-filter-themata-by-reviews (&optional max-reviews)
  "Filter current themata to those with at most MAX-REVIEWS total reviews.
With prefix arg, prompt for count.  Default 0 (never reviewed)."
  (interactive)
  (let* ((owner (gnosis-dashboard--command-owner))
         (max-reviews (or max-reviews
                          (if current-prefix-arg
                              (read-number "Max reviews: " 0)
                            0))))
    (gnosis-dashboard--command-owner owner)
    (unless gnosis-dashboard-themata-current-ids
      (user-error "No themata to filter"))
    (let ((filtered (gnosis-get-themata-by-reviews
                     max-reviews (unless (eq gnosis-dashboard-themata-current-ids 'all)
                                   gnosis-dashboard-themata-current-ids))))
      (if filtered
          (progn
            (gnosis-dashboard--push-current-view)
            (gnosis-dashboard-output-themata filtered))
	(message "No themata in current view with at most %d reviews"
		 max-reviews)))))

(defun gnosis-dashboard-themata-back ()
  "Go back to the previous themata view, nodes view, or main dashboard."
  (interactive)
  (gnosis-dashboard--back))

(keymap-popup-define gnosis-dashboard-themata-mode-map
  "Themata"
  :parent gnosis-dashboard-rows-common-map
  :description (lambda ()
                 (format "Themata (%s)"
                         (propertize
                          (if (eq gnosis-dashboard-themata-current-ids 'all) "All"
                            (number-to-string (length gnosis-dashboard-themata-current-ids)))
                          'face 'font-lock-type-face)))
  :group "Navigate"
  "q" ("Back" gnosis-dashboard-themata-back)
  "SPC" ("Search" gnosis-dashboard-search-thema)
  "l" ("Filter current" gnosis-dashboard-filter-themata)
  "n" ("Filter new/low reviews" gnosis-dashboard-filter-themata-by-reviews)
  "RET" ("Edit at point" gnosis-dashboard-edit-thema)
  :group "Edit"
  "e" ("Edit thema" gnosis-dashboard-edit-thema :stay-open t)
  "a" ("Add thema" gnosis-add-thema :stay-open t)
  "s" ("Suspend" gnosis-dashboard-suspend-thema :stay-open t)
  "d" ("Delete" gnosis-dashboard-delete :stay-open t)
  "b" ("Bulk link" gnosis-dashboard-bulk-link :stay-open t)
  "t" ("Modify tags" gnosis-dashboard-modify-tags :stay-open t))

(define-derived-mode gnosis-dashboard-themata-mode
  romacs-list-rows-table-mode "Gnosis Themata"
  "Major mode for gnosis dashboard themata output."
  :keymap gnosis-dashboard-themata-mode-map
  :interactive nil
  (gnosis-dashboard--rows-setup)
  (setq-local romacs-list-redraw-function #'gnosis-dashboard--themata-redraw))

(defconst gnosis-dashboard--link-regexp "\\[\\[[^]]+\\]\\[\\(.*?\\)\\]\\]"
  "An Org link, its description in group 1.")

(defun gnosis-dashboard--text-cell (value)
  "VALUE as one line of text, Org links shown by their description.
Newlines and tabs show as spaces."
  (let ((text (if (stringp value) value (format "%s" (or value "")))))
    (when (string-match-p "[\n\t]" text)
      (setq text (replace-regexp-in-string "[\n\t]" " " text t t)))
    (if (string-search "[[" text)
        (replace-regexp-in-string gnosis-dashboard--link-regexp "\\1" text)
      text)))

(defun gnosis-dashboard--list-cell (items)
  "ITEMS, a list, as one line: its nonblank elements joined by commas."
  (mapconcat #'identity
             (cl-loop for item in items
                      for text = (string-trim (gnosis-dashboard--text-cell item))
                      unless (string-empty-p text) collect text)
             ", "))

(defun gnosis-dashboard--type-cell (type)
  "Thema TYPE as `gnosis-thema-types' names it."
  (let ((type (format "%s" type)))
    (or (car (assoc-string type gnosis-thema-types t)) (capitalize type))))

(defun gnosis-dashboard--due-cell (suspended due-day reps today)
  "The Due cell of a thema: SUSPENDED, else new (no REPS), else DUE-DAY.
Dates before TODAY are overdue, dates on TODAY due now, later ones
scheduled."
  (cond ((eql suspended 1) (propertize "Suspended" 'face 'gnosis-dashboard-suspended))
        ((eql reps 0) (propertize "New" 'face 'gnosis-dashboard-new))
        ((not (integerp due-day)) "")
        (t (let ((date (apply #'format "%04d-%02d-%02d" (gnosis--int-to-date due-day))))
             (cond ((< due-day today) (propertize date 'face 'gnosis-dashboard-overdue))
                   ((= due-day today) (propertize date 'face 'gnosis-dashboard-due))
                   (t (propertize date 'face 'gnosis-dashboard-scheduled)))))))

(defun gnosis-dashboard--themata-cells (fields today)
  "Format the SQL FIELDS of a thema for the logical day TODAY."
  (pcase-let* ((`(,keimenon ,hypothesis ,answer ,tags ,type ,suspended ,due ,reps)
                (mapcar #'gnosis-sqlite--decode fields))
               (cells (list (gnosis-dashboard--text-cell keimenon)
                            (gnosis-dashboard--list-cell (ensure-list hypothesis))
                            (gnosis-dashboard--list-cell (ensure-list answer))
                            (gnosis-dashboard--list-cell (ensure-list tags))
                            (gnosis-dashboard--type-cell type))))
    (vconcat (if (eql suspended 1)
                 (mapcar (lambda (cell) (propertize cell 'face 'gnosis-dashboard-dim)) cells)
               cells)
             (list (gnosis-dashboard--due-cell suspended due reps today)))))

(defconst gnosis-dashboard--themata-tags
  "(SELECT '(' || GROUP_CONCAT(tag, ' ') || ')' FROM thema_tag WHERE thema_id = t.id)")

(defconst gnosis-dashboard--list-order
  (let ((size "CASE WHEN substr(rest,1,1) = '\"' THEN
                1 + instr(replace(replace(substr(rest,2), char(92,92), '__'), char(92,34), '__'), '\"')
              ELSE instr(rest || ' ', ' ') - 1 END"))
    ;; Mask escaped backslashes and quotes only while measuring a token.
    ;; Read the original text so a quoted \"nil\" stays distinct from nil.
    (format
     "(WITH RECURSIVE items(token,rest) AS (
         SELECT '', substr(v,2,length(v)-2)
         UNION ALL
         SELECT substr(rest,1,%s), ltrim(substr(rest,1+%s))
           FROM items WHERE rest <> '')
       SELECT coalesce(group_concat(nullif(trim(
                CASE WHEN substr(token,1,1) = '\"' THEN substr(token,2,length(token)-2)
                     ELSE token END), ''), ', '), '')
         FROM items WHERE token <> 'nil')" size size))
  "SQL for the nonblank elements of serialized list v, in display order.")

(defun gnosis-dashboard--text-order (column)
  "SQL key for a serialized string or string list in COLUMN.
Each step consumes one link, preserving bare links and using the label
of described links.  Only sorting uses this key."
  (format
   "(WITH RECURSIVE raw(v) AS (SELECT coalesce(%s, '')),
      cell(s) AS (
        SELECT CASE WHEN v = 'nil' THEN ''
                    WHEN substr(v,1,1) = '(' THEN %s
                    WHEN substr(v,1,1) = '\"' THEN substr(v,2,length(v)-2)
                    ELSE cast(v AS text) END FROM raw),
      plain(s) AS (
        SELECT replace(replace(s, char(92,34), char(34)), char(92,92), char(92)) FROM cell),
      labels(done,s) AS (
        SELECT '', replace(replace(s, char(10), ' '), char(9), ' ') FROM plain
        UNION ALL
        SELECT done || CASE WHEN instr(s,'[[') > 0
                             AND instr(s,'][') > instr(s,'[[')+2
                             AND instr(s,']]') >= instr(s,'][')+2
                        THEN substr(s,1,instr(s,'[[')-1) ||
                             substr(s,instr(s,'][')+2,instr(s,']]')-instr(s,'][')-2)
                        ELSE substr(s,1,instr(s,']]')+1) END,
               substr(s,instr(s,']]')+2)
          FROM labels WHERE instr(s,']]') > 0)
    SELECT done || s FROM labels WHERE instr(s,']]') = 0)"
   column gnosis-dashboard--list-order))

(defconst gnosis-dashboard--due-order
  "CASE WHEN s.suspended = 1 THEN 'Suspended' WHEN s.reps = 0 THEN 'New'
        WHEN s.due_day IS NULL THEN ''
        ELSE printf('%04d-%02d-%02d', s.due_day/10000, s.due_day/100%100, s.due_day%100) END")

(defun gnosis-dashboard--themata-query (db ids)
  "Read DB in primary key order for `all', or in the supplied order of IDS."
  (let* ((args (unless (eq ids 'all) (list (gnosis-dashboard--json-ids ids))))
         (sql (romacs-rows-sql
               db :id "t.id"
               :from (concat (when args
                               "(SELECT _sub.rowid AS _rank, _sub.value AS wanted
                                   FROM json_each(?) _sub) CROSS JOIN ")
                             "themata t JOIN scheduler_state s ON s.thema_id = t.id")
               :where (and args "t.id = wanted")
               :args args :order (and args '(("_rank" . asc)))
               :columns (list "t.keimenon" "t.hypothesis" "t.answer" gnosis-dashboard--themata-tags
                              "t.type" "s.suspended" "s.due_day" "s.reps"))))
    ;; A removed ID may be reused.  Keep the bound subset in step with deletions.
    (when args
      (setf (romacs-rows-source-change sql)
            (lambda (_changed)
              (unless (eq ids gnosis-dashboard-themata-current-ids)
                (setq ids gnosis-dashboard-themata-current-ids)
                (setcar args (gnosis-dashboard--json-ids ids))))))
    sql))

(defun gnosis-dashboard--existing-themata (db ids)
  "Keep the ordered IDS still in DB, independently of any display filter."
  (if (or (null ids) (eq ids 'all)) ids
    (mapcar #'car
            (sqlite-select db "SELECT j.value FROM json_each(?) j
                               CROSS JOIN themata t ON t.id = j.value
                               JOIN scheduler_state s ON s.thema_id = t.id
                               ORDER BY j.rowid"
                           (list (gnosis-dashboard--json-ids ids))))))

(defun gnosis-dashboard--themata-source (db ids marks)
  "Refresh the requested IDS and MARKS in DB, retaining hidden marks."
  (let* ((ids (gnosis-dashboard--existing-themata db ids))
         (query (gnosis-dashboard--themata-query db ids)))
    (list (gnosis-dashboard--sql-source query #'gnosis-dashboard--themata-cells)
          ids (if (eq ids 'all) (gnosis-dashboard--existing-themata db marks)
                (and marks (gnosis-dashboard--keep marks ids))))))

(defun gnosis-dashboard--update-entries (ids &optional spots)
  "Re-read changed IDS, respecting the current order and filter at SPOTS."
  (gnosis-dashboard--check-rendering)
  (romacs-rows-changed romacs-list-rows--source ids)
  (when spots
    (romacs-list-rows-show romacs-list-rows--source (romacs-list-rows-view) spots))
  (romacs-list-rows--freshen t))

(defun gnosis-dashboard--remove-entries (ids)
  "Remove deleted IDS from the requested subset and refresh the projection."
  (gnosis-dashboard--check-rendering)
  (if (eq gnosis-dashboard-themata-current-ids 'all)
      (gnosis-dashboard--update-entries ids)
    (let ((gone (make-hash-table :test 'equal))
          (order gnosis-dashboard-themata-current-ids)
          (spots (unless (plist-get (romacs-list-rows-view) :order) (romacs-list-rows-spots))))
      (dolist (id ids) (puthash id t gone))
      ;; Ranks shift in the default order.  Anchor each affected window
      ;; to its surviving successor before compacting the subset.
      (dolist (spot (cdr spots))
        (when (gethash (cadr spot) gone)
          (when-let* ((next (seq-find (lambda (id) (not (gethash id gone)))
                                      (cdr (member (cadr spot) order)))))
            (setcar (cdr spot) next))))
      (setq gnosis-dashboard-themata-current-ids (seq-remove (lambda (id) (gethash id gone)) order))
      (gnosis-dashboard--update-entries nil spots))))

(defun gnosis-dashboard-update-entry (id)
  "Update thema ID in the current themata view after `gnosis-save-hook'.
Other views read fresh data when next opened."
  (when (and (not buffer-file-name)
             (eq major-mode 'gnosis-dashboard-themata-mode)
             (eq gnosis-dashboard--database gnosis-db))
    (gnosis-dashboard--update-entries (list id))))

(add-hook 'gnosis-save-hook #'gnosis-dashboard-update-entry)

(defvar gnosis-dashboard-chunk-size 500
  "Obsolete cache-warming chunk size; rows are now read on demand.")
(make-obsolete-variable 'gnosis-dashboard-chunk-size
                        "Cache warming is no longer needed" "0.10.6")

(defun gnosis-dashboard-warm-cache ()
  "Do nothing; dashboard rows are now read on demand."
  (declare (obsolete "Rows are read on demand; no warming is needed" "0.10.6"))
  nil)

(define-obsolete-function-alias 'gnosis-dashboard-rebuild-cache
  #'gnosis-dashboard-return "0.10.6")

(defun gnosis-dashboard--compute-column-format (width)
  "Fit Themata into WIDTH, reserving the date before optional metadata.
Allow ten columns each for question and answer before adding Type,
Tags and Hypothesis.  In smaller windows share what remains."
  (let* ((gap (if (< width 32) 1 2))
         (room (- width 2 (* 2 gap)))
         (due (max 1 (min 11 (- room 2))))
         (avail (- room due))
         (full (- avail (* 3 gap)))
         ;; Type costs 5 + 2, then Tags and Hypothesis cost 10 + 2 each.
         (spare (- avail 20))
         (type (when (>= spare 7) (min 7 (max 5 (/ (* full 8) 100)))))
         (tags (when (>= spare 19) (min 22 (max 10 (/ (* full 17) 100)))))
         (hyp (when (>= spare 31) (min 14 (max 10 (/ (* full 15) 100)))))
         (main (- avail (cl-loop for size in (list type tags hyp) when size sum (+ size gap))))
         (ans (if (< main 20) (max 1 (/ main 2)) (max 10 (/ (* main 45) 100))))
         (keim (max 1 (- main ans))))
    (delq nil
          `(("Keimenon" 1 ,keim :gap ,gap :elide display :sort ,(gnosis-dashboard--text-order "t.keimenon"))
            ,(when hyp
               `("Hypothesis" 2 ,hyp :gap ,gap :elide display :face gnosis-dashboard-hypothesis
                 :sort ,(gnosis-dashboard--text-order "t.hypothesis")))
            ("Answer" 3 ,ans :gap ,gap :elide display :face gnosis-dashboard-answer
             :sort ,(gnosis-dashboard--text-order "t.answer"))
            ,(when tags
               `("Tags" 4 ,tags :gap ,gap :elide display :face gnosis-dashboard-tags
                 :sort ,(gnosis-dashboard--text-order gnosis-dashboard--themata-tags)))
            ,(when type
               `("Type" 5 ,type :gap ,gap :elide display :face gnosis-dashboard-type
                 :sort "trim(t.type, char(34))"))
            ("Due" 6 ,due :sort ,gnosis-dashboard--due-order)))))

(defun gnosis-dashboard--themata-redraw (&optional asked)
  "Refit columns on a width change and redraw, passing ASKED to the list.
Keep manual widths on other redraws, including explicit refreshes."
  (when romacs-list-rows--source
    (let ((width (romacs-list-columns (current-buffer))))
      (unless (eql width romacs-list-drawn-width)
        (setq romacs-list-rows-columns (gnosis-dashboard--compute-column-format width))))
    (romacs-list-rows-redraw asked)))

(defun gnosis-dashboard-output-themata (thema-ids &optional restore-id)
  "Display THEMA-IDS in first occurrence order, or `all' in ID order.
Select RESTORE-ID directly, even when it is beyond the first page."
  (cl-assert (or (listp thema-ids) (eq thema-ids 'all)))
  (let* ((db (gnosis--ensure-db))
         (ids (if (eq thema-ids 'all) 'all
                (gnosis-dashboard--existing-themata db (gnosis-dashboard--dedupe-ids thema-ids))))
         (query (gnosis-dashboard--themata-query db ids)))
    ;; Fail a locked or invalid query before replacing the previous view.
    (romacs-rows-ask query nil 'first 1 #'ignore)
    (pop-to-buffer-same-window (gnosis-dashboard--buffer))
    (delay-mode-hooks
      (gnosis-dashboard-themata-mode)
      (setq gnosis-dashboard--current '(:type themata)
            gnosis-dashboard-themata-current-ids ids
            gnosis-dashboard--database db
            gnosis-dashboard--rows-source-function #'gnosis-dashboard--themata-source
            romacs-list-rows-columns
            (gnosis-dashboard--compute-column-format (romacs-list-columns (current-buffer))))
      (romacs-list-rows-show
       (gnosis-dashboard--sql-source query #'gnosis-dashboard--themata-cells)
       nil (and restore-id (or (eq ids 'all) (member restore-id ids))
                (list restore-id (list restore-id) 0 0))))
    (run-mode-hooks)))

(defun gnosis-dashboard-view-all-themata ()
  "Display all themata and reset dashboard navigation history."
  (interactive)
  (gnosis-dashboard-output-themata 'all)
  (setq gnosis-dashboard--history nil))

(defun gnosis-dashboard-bulk-link ()
  "Bulk link string in marked or all displayed themata."
  (interactive nil gnosis-dashboard-themata-mode)
  (let* ((owner (gnosis-dashboard--command-owner))
         (ids (gnosis-dashboard--target-ids t))
         (string (read-string "String to replace: "))
         (_ (gnosis-dashboard--command-owner owner))
         (nodes (gnosis-study-topic-candidates))
         (node-title (gnosis-completing-read
                      "Select node: "
                      (mapcar #'car nodes) t))
         (node-id (cdr (assoc node-title nodes)))
         (_ (gnosis-dashboard--command-owner owner))
         (updated (gnosis-bulk-link-themata
                   ids string node-id
                   (lambda () (gnosis-dashboard--command-owner owner)))))
    (when updated
      (gnosis-dashboard--update-entries updated)
      (gnosis-dashboard--clear-marks))))

(defun gnosis-dashboard-modify-tags ()
  "Add or remove tags on marked or displayed thema at point.
Uses +tag/-tag syntax: +foo adds tag foo, -bar removes tag bar."
  (interactive nil gnosis-dashboard-themata-mode)
  (let* ((owner (gnosis-dashboard--command-owner))
         (ids (gnosis-dashboard--target-ids))
         (tags (gnosis-get-tags--unique))
         (candidates (cl-loop for tag in tags
                              nconc (list (concat "+" tag)
                                          (concat "-" tag))))
         (input (completing-read-multiple
                 "Modify tags (+add -remove): " candidates))
         (parsed (gnosis-tags--parse-filter input))
         (add-tags (car parsed))
         (remove-tags (cdr parsed)))
    (when (or add-tags remove-tags)
      (gnosis-dashboard--command-owner owner)
      (gnosis-modify-thema-tags ids add-tags remove-tags)
      (gnosis-dashboard--clear-marks)
      (gnosis-dashboard-return)
      (message "Modified tags on %d themata" (length ids)))))

(defun gnosis-dashboard-suffix-query (query)
  "Search for thema content for QUERY."
  (interactive "sSearch for thema content: ")
  (gnosis-dashboard-output-themata (gnosis-collect-thema-ids :query query)))

(defun gnosis-dashboard-themata-show-orphaned ()
  "Show themata with orphaned links (referencing deleted nodes)."
  (interactive nil gnosis-dashboard-themata-mode)
  (let* ((orphaned-rows (gnosis--orphaned-links))
         (thema-ids (when orphaned-rows
                      (cl-remove-duplicates (mapcar #'car orphaned-rows)))))
    (if thema-ids
        (progn
          (setq gnosis-dashboard--history nil)
          (gnosis-dashboard-output-themata thema-ids))
      (message "No themata with orphaned links"))))

(defun gnosis-dashboard-view-by-tags ()
  "Prompt for tags and display matching themata."
  (interactive)
  (let* ((filter (gnosis-tags-filter-prompt))
	 (ids (gnosis-filter-by-tags (car filter) (cdr filter))))
    (when ids
      (gnosis-dashboard--push-current-view
       (cons 'tags
             (mapcar #'car
                     (gnosis-sqlite-select
                      (gnosis--ensure-db)
                      "SELECT DISTINCT tag FROM thema_tag"))))
      (gnosis-dashboard-output-themata ids))))



(provide 'gnosis-dashboard-themata)
;;; gnosis-dashboard-themata.el ends here
