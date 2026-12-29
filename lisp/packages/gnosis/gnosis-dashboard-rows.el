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
       (romacs-list-rows--cancel))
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
         (spots (and same (romacs-list-rows--window-spots)))
         (generation (1+ gnosis-dashboard--load-generation))
         next)
    (gnosis-dashboard--check-rendering t)
    ;; Draw under the proposed owner.  The list restores its pending request
    ;; and positions on a failed read.  Subscribe only after the draw succeeds.
    (let ((gnosis-dashboard--database db)
          (gnosis-dashboard--load-generation generation))
      (setq next (funcall gnosis-dashboard--rows-source-function db (symbol-value ids)
                          (and same gnosis-dashboard--selected-ids)))
      (let ((romacs-list-rows--source (car next))
            (gnosis-dashboard--selected-ids (nth 2 next)))
        (romacs-list-rows--set-view (romacs-list-rows-view) spots 'sort)))
    (when romacs-list-rows--source
      (romacs-rows-unlisten romacs-list-rows--source buffer))
    (setq gnosis-dashboard--database db
          gnosis-dashboard--load-generation generation
          romacs-list-rows--source (car next)
          gnosis-dashboard--selected-ids (nth 2 next))
    (set ids (nth 1 next))
    (romacs-rows-listen romacs-list-rows--source buffer
                        (apply-partially #'romacs-list-rows--changed buffer))
    (unless same
      (setq gnosis-dashboard--history
            (seq-filter (lambda (item) (eq db (plist-get item :database)))
                        gnosis-dashboard--history)))))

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
