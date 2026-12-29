;;; gnosis-dashboard-rows.el --- Paged dashboard collections  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Code:

(require 'gnosis-dashboard-core)
(require 'gnosis-sqlite)
(require 'romacs-list-rows-columns)
(require 'json)

(defun gnosis-dashboard--dedupe-ids (ids)
  "Keep each ID in IDS once, in first occurrence order."
  (let ((seen (make-hash-table :test 'equal)) result)
    (dolist (id ids)
      (unless (gethash id seen)
        (puthash id t seen)
        (setq result (cons id result))))
    (nreverse result)))

(defun gnosis-dashboard--json-ids (ids)
  "Encode IDS as one SQLite JSON array parameter, including an empty array."
  (json-serialize (vconcat ids)))

(defun gnosis-dashboard--rows-owner (owner)
  "Check OWNER before consulting SQL, stopping only its own growth."
  (condition-case err
      (gnosis-dashboard--command-owner owner)
    (user-error
     (when (and (eq (current-buffer) (car owner))
                (eq major-mode (nth 1 owner))
                (eql gnosis-dashboard--load-generation (nth 2 owner))
                (eq gnosis-dashboard--database (nth 3 owner)))
       (romacs-list-rows-cancel))
     (signal (car err) (cdr err)))))

(defun gnosis-dashboard--sql-page (sql page day decode-id cells)
  "Turn SQL PAGE into decoded IDs, formatted CELLS and unmodified SQL keys.
CELLS takes the raw fields after the ID and the logical DAY."
  (let ((key (romacs-rows-source-key sql)))
    (plist-put page :stamp (cons day (plist-get page :stamp)))
    (plist-put page :rows
               (mapcar (lambda (row)
                         (let ((tail (funcall key row)))
                           (vconcat (list (funcall decode-id (car row)))
                                    (funcall cells (butlast (cdr row) (length tail)) day)
                                    (list tail))))
                       (plist-get page :rows)))))

(cl-defun gnosis-dashboard--sql-source (sql cells &key (encode-id #'identity) (decode-id #'identity))
  "Adapt a `romacs-rows-sql' source SQL to the current dashboard.
CELLS formats the raw fields for a logical day.  ENCODE-ID and DECODE-ID
translate only IDs, never the keys used to move between pages."
  (let ((owner (gnosis-dashboard--owner-snapshot)))
    (romacs-rows-source
     (lambda (view anchor n land)
       (gnosis-dashboard--rows-owner owner)
       (let* ((day (gnosis--today-int))
              (anchor (if (and (eq (car-safe anchor) 'at) (cadr anchor))
                          (cons 'at (cons (funcall encode-id (cadr anchor)) (cddr anchor)))
                        anchor))
              (page (romacs-rows-ask sql view anchor n land)))
         (gnosis-dashboard--sql-page sql page day decode-id cells)))
     :id 0 :filters nil :change (romacs-rows-source-change sql)
     :key (lambda (row &rest _) (aref row (1- (length row))))
     :nth (lambda (view n)
            (gnosis-dashboard--rows-owner owner)
            (let ((spot (funcall (romacs-rows-source-nth sql) view n)))
              (when spot (cons (funcall decode-id (car spot)) (cdr spot)))))
     :current (lambda (stamp read)
                (gnosis-dashboard--rows-owner owner)
                (and (equal (car-safe stamp) (gnosis--today-int))
                     (romacs-rows-current-p sql (cdr stamp) read))))))

(defun gnosis-dashboard--existing-themata (db ids)
  "Keep the ordered IDS still in DB, independently of any display filter."
  (if (or (null ids) (eq ids 'all)) ids
    (mapcar #'car
            (sqlite-select db "SELECT j.value FROM json_each(?) j
                               CROSS JOIN themata t ON t.id = j.value
                               JOIN scheduler_state s ON s.thema_id = t.id
                               ORDER BY j.rowid"
                           (list (gnosis-dashboard--json-ids ids))))))

(defun gnosis-dashboard--matching-ids ()
  "Read all IDs in the current order and filter without drawing more rows.
Dashboard SQL sources are synchronous.  Even an empty filtered page
can have a continuation key for the next group of candidates."
  (let ((source (romacs-list-rows-source))
        (view (romacs-list-rows-view))
        (size (max 1 romacs-list-rows-slice))
        (anchor 'first) stamp ids)
    (while anchor
      (let ((page (romacs-rows-ask source view anchor size #'ignore)))
        (unless stamp (setq stamp (plist-get page :stamp)))
        (unless (and (consp stamp) (equal stamp (plist-get page :stamp)))
          (user-error "Dashboard changed while reading rows, refresh and retry"))
        (dolist (row (plist-get page :rows))
          (push (romacs-rows-id source row) ids))
        (setq anchor (when (plist-get page :more)
                       `(after nil . ,(plist-get page :last))))))
    (unless (romacs-rows-current-p source stamp (float-time))
      (user-error "Dashboard changed while reading rows, refresh and retry"))
    (nreverse ids)))

(defun gnosis-dashboard--target-ids (&optional all id)
  "Return marked IDs matching the view, including those on unloaded pages.
Without marks, return all matches if ALL, otherwise ID or the row at point.
Refuse when the filter hides every mark.  Respect explicit narrowing."
  (let ((marks gnosis-dashboard--selected-ids))
    (or (cond
         ((not (or all marks)) (ensure-list (or id (gnosis-dashboard--row-id))))
         ;; Check an unfiltered selection without formatting the collection.
         ((and marks (not (buffer-narrowed-p)) (not (romacs-list-rows-filter-text))
               (romacs-list-rows-current-p))
          (let ((members (symbol-value (nth 2 (gnosis-dashboard--view)))))
            (if (eq members 'all)
                (gnosis-dashboard--existing-themata gnosis-dashboard--database marks)
              (gnosis-dashboard--keep marks members))))
         (t
          (let ((matches (if (buffer-narrowed-p) (gnosis-dashboard--shown-ids)
                           (gnosis-dashboard--matching-ids))))
            (if marks (gnosis-dashboard--keep marks matches) matches))))
        (user-error "No visible rows selected"))))

(defvar-local gnosis-dashboard--rows-source-function nil
  "Function of DB, requested IDs and marks returning (SOURCE IDS MARKS).")

(defun gnosis-dashboard--rows-revert (buffer mode &rest _args)
  "Refresh BUFFER in MODE, adopting a replacement database only after a read."
  (unless (and (eq buffer (current-buffer)) (eq mode major-mode))
    (user-error "Dashboard view changed; reopen it first"))
  (gnosis-dashboard--check-rendering t)
  (let* ((db (gnosis--ensure-db))
         (same (eq db gnosis-dashboard--database))
         (ids (nth 2 (gnosis-dashboard--view)))
         (generation (1+ gnosis-dashboard--load-generation))
         next)
    (gnosis-dashboard--check-rendering t)
    ;; Draw under the proposed owner.  The list restores its pending request
    ;; and positions on a failed read.  Subscribe only after the draw succeeds.
    (let ((gnosis-dashboard--database db)
          (gnosis-dashboard--load-generation generation))
      (setq next (funcall gnosis-dashboard--rows-source-function db (symbol-value ids)
                          (and same gnosis-dashboard--selected-ids)))
      (let ((gnosis-dashboard--selected-ids (nth 2 next)))
        (romacs-list-rows-replace-source (car next) same)))
    (setq gnosis-dashboard--database db
          gnosis-dashboard--load-generation generation
          gnosis-dashboard--selected-ids (nth 2 next))
    (set ids (nth 1 next))
    (unless same
      (setq gnosis-dashboard--history
            (seq-filter (lambda (item) (eq db (plist-get item :database)))
                        gnosis-dashboard--history)))))

(defun gnosis-dashboard--manual-widths (auto current manual)
  "Keep MANUAL overrides and include edits to CURRENT since the last AUTO fit.
A sort can temporarily fit a column at exactly its manual width."
  (cl-loop for column in current for fitted in auto
           when (or (assoc (car column) manual) (/= (caddr column) (caddr fitted)))
           collect (cons (car column) (caddr column))))

(defun gnosis-dashboard--fit-rows (columns)
  "Fit COLUMNS to width and order, keeping manual widths until a resize."
  (let ((auto (funcall columns (romacs-list-columns (current-buffer))))
        manual next overrides)
    (setq-local romacs-list-rows-columns auto
                romacs-list-rows-fit-columns-function
                (lambda (width)
                  (setq next (funcall columns width)
                        overrides (and (eql width romacs-list-drawn-width)
                                       (gnosis-dashboard--manual-widths
                                        auto romacs-list-rows-columns manual)))
                  (if (null overrides) next
                    (let ((fitted (mapcar #'copy-sequence next)))
                      (dolist (edit overrides fitted)
                        (setf (nth 2 (assoc (car edit) fitted)) (cdr edit)))))))
    (add-hook 'romacs-list-rows-after-install-functions
              (lambda (_stamp) (setq auto next manual overrides)) nil t)))

(defconst gnosis-dashboard--name-order
  "replace(replace(substr(label,2,length(label)-2),char(92,34),char(34)),char(92,92),char(92))"
  "SQL order of a printed Lisp string with quotes and backslashes unescaped.")

(defun gnosis-dashboard--count-sizes (counts room sorted)
  "Share ROOM among COUNTS, keeping space for the arrow on SORTED.
The last header is never truncated, so shorten earlier labels first."
  (let* ((sizes (mapcar (lambda (col) (+ 3 (length (car col)))) counts))
         ;; Reserve five cells for the title while the counts fit.
         (short (- (+ 5 (apply #'+ sizes)) room))
         active)
    (dolist (minimum '(label 3 1))
      ;; Use the last four title cells before reducing counts below three.
      (when (eq minimum 1) (cl-decf short 4))
      (cl-loop for col in counts for tail on sizes while (> short 0)
               if (equal sorted (cdr col)) do (setq active tail)
               else do
               (let* ((floor (if (eq minimum 'label) (length (car col)) minimum))
                      (cut (min short (- (car tail) floor))))
                 (cl-decf (car tail) cut)
                 (cl-decf short cut))))
    (when (and active (> short 0))
      (setcar active (max 1 (- (car active) short))))
    sizes))

(defun gnosis-dashboard--count-columns (width name counts &optional name-limit)
  "Fit NAME and right-aligned COUNTS into WIDTH, including the mark gutter.
COUNTS pairs headings with SQL keys.  Cap NAME at NAME-LIMIT when given."
  (let* ((n (length counts))
         (gap (if (< width 44) 1 2))
         (room (- width 2 (* n gap)))
         (sorted (caar (plist-get (romacs-list-rows-view) :order)))
         (sizes (gnosis-dashboard--count-sizes counts room sorted))
         (left (max 1 (min (or name-limit width) (- room (apply #'+ sizes))))))
    (cons (list name 1 left :gap gap :elide 'display :sort gnosis-dashboard--name-order)
          (cl-loop for (heading . key) in counts for size in sizes for index from 2
                   collect (list heading index size :gap (if (= index (1+ n)) 0 gap)
                                 :align 'right :elide 'display :sort key)))))

(defun gnosis-dashboard--count-cells (fields _day)
  "Decode the label of FIELDS and dim zero counts."
  (cons (gnosis-sqlite--decode (car fields))
        (mapcar (lambda (count)
                  (if (zerop count) (propertize "0" 'face 'gnosis-dashboard-dim)
                    (number-to-string count)))
                (cdr fields))))

(defun gnosis-dashboard--count-query (db ids from columns order)
  "Return the paged query and current membership of IDS from DB.
FROM yields a quoted id and label followed by numeric COLUMNS.
Keep only IDs for filters, history and popup counts.  ORDER is the default."
  (let* ((subset (unless (eq ids 'all) (gnosis-dashboard--dedupe-ids ids)))
         (args (unless (eq ids 'all)
                 (list (gnosis-dashboard--json-ids (gnosis-sqlite--encode-params subset)))))
         ;; An explicit Tags list has its own order until the user sorts.
         (from (if args (concat from " JOIN (SELECT key AS ordinal, value AS wanted
                                              FROM json_each(?)) ON id=wanted")
                 from))
         (order (or order (and args '(("ordinal" . asc)))))
         (members (mapcar (lambda (row) (gnosis-sqlite--decode (car row)))
                          (sqlite-select db (concat "SELECT id FROM " from) args))))
    (list (romacs-rows-sql db :from from :columns (cons "label" columns) :args args :order order)
          (if args (gnosis-dashboard--keep subset members) members))))

(defun gnosis-dashboard--count-source (query)
  "Adapt QUERY's quoted string IDs, label and counts to dashboard rows."
  (gnosis-dashboard--sql-source query #'gnosis-dashboard--count-cells
                                :encode-id #'gnosis-sqlite--encode-param
                                :decode-id #'gnosis-sqlite--decode))

(defun gnosis-dashboard--show-counts (type ids query order)
  "Open TYPE on IDS in ORDER, reusing QUERY for later refreshes."
  (pcase-let* ((`(,_ ,mode ,variable) (assq type gnosis-dashboard--views))
               (db (gnosis--ensure-db))
               (all (eq ids 'all))
               (`(,sql ,members) (funcall query db ids)))
    (romacs-rows-ask sql nil 'first 1 #'ignore)
    (pop-to-buffer-same-window (gnosis-dashboard--buffer))
    (delay-mode-hooks
      (funcall mode)
      (set variable members)
      (setq gnosis-dashboard--current (list :type type)
            gnosis-dashboard--database db
            gnosis-dashboard--rows-source-function
            (lambda (database subset marks)
              (pcase-let ((`(,fresh ,kept) (funcall query database (if all 'all subset))))
                (list (gnosis-dashboard--count-source fresh) kept
                      (and marks (gnosis-dashboard--keep marks kept))))))
      (romacs-list-rows-show (gnosis-dashboard--count-source sql) (list :order order)))
    (run-mode-hooks)))

(defun gnosis-dashboard--rows-sort (&optional column)
  "Sort the owned collection by COLUMN."
  (interactive "P")
  (gnosis-dashboard--check-rendering)
  (romacs-list-rows-sort column))

(defun gnosis-dashboard--rows-col-sort (event)
  "Sort the owned collection at header EVENT."
  (interactive "e")
  (with-current-buffer (window-buffer (posn-window (event-start event)))
    (gnosis-dashboard--check-rendering))
  (romacs-list-rows-col-sort event))

(defun gnosis-dashboard--rows-widen (count)
  "Widen the owned column by COUNT."
  (interactive "p")
  (gnosis-dashboard--check-rendering)
  (romacs-list-rows-widen-current-column count))

(defun gnosis-dashboard--rows-narrow (count)
  "Narrow the owned column by COUNT."
  (interactive "p")
  (gnosis-dashboard--rows-widen (- count)))

(defun gnosis-dashboard--rows-filter ()
  "Filter the owned collection."
  (interactive)
  (gnosis-dashboard--check-rendering)
  (romacs-list-rows-filter))

(defun gnosis-dashboard--rows-search ()
  "Search the owned collection."
  (interactive)
  (gnosis-dashboard--check-rendering)
  (romacs-list-rows-search))

(defvar-keymap gnosis-dashboard-rows-table-map
  :doc "Guard paged table commands before they change the view."
  :parent romacs-list-rows-table-mode-map
  "<remap> <romacs-list-rows-sort>" #'gnosis-dashboard--rows-sort
  "<remap> <romacs-list-rows-col-sort>" #'gnosis-dashboard--rows-col-sort
  "<remap> <romacs-list-rows-widen-current-column>" #'gnosis-dashboard--rows-widen
  "<remap> <romacs-list-rows-narrow-current-column>" #'gnosis-dashboard--rows-narrow
  "<remap> <romacs-list-rows-filter>" #'gnosis-dashboard--rows-filter
  "<remap> <isearch-forward>" #'gnosis-dashboard--rows-search
  "<remap> <romacs-list-rows-search>" #'gnosis-dashboard--rows-search)

(keymap-popup-define gnosis-dashboard-rows-common-map
  :parent gnosis-dashboard-rows-table-map
  :group "Common"
  "g" ("Refresh" gnosis-dashboard-return :stay-open t)
  :group "Mark"
  "m" ("Toggle mark" gnosis-dashboard-mark-toggle :stay-open t)
  "M" ("Mark all" gnosis-dashboard-mark-all :stay-open t)
  "u" ("Unmark" gnosis-dashboard-unmark :stay-open t)
  "U" ("Unmark all" gnosis-dashboard-unmark-all :stay-open t))

(provide 'gnosis-dashboard-rows)
;;; gnosis-dashboard-rows.el ends here
