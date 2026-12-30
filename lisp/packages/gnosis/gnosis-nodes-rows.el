;;; gnosis-nodes-rows.el --- Write settled note and journal rows  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Turn settled notes into rows and reconcile saved nodes, tags and links
;; with the Gnosis index inside the caller's transaction.

;;; Code:

(require 'gnosis-db)
(require 'romacs-link)

(defun gnosis-nodes--file-rows (info journal)
  "Return (NODES TAGS LINKS) for INFO, omitting relations for JOURNAL."
  (let (nodes tags links)
    (dolist (item (butlast info 2))
      (when-let* ((id (plist-get item :id)))
        (push (list id (plist-get item :title) (plist-get item :level)
                    (gnosis-sqlite--serialize (plist-get item :tags)))
              nodes)
        (unless journal
          (dolist (tag (plist-get item :tags)) (push (list id tag) tags))
          (when-let* ((master (plist-get item :master)) ((stringp master)))
            (push (list id (romacs-link-node-key master)) links)))))
    (unless journal
      (dolist (link (car (last info 2))) (push (list (cdr link) (car link)) links)))
    (list (nreverse nodes) (nreverse tags) (nreverse links))))

(defun gnosis-nodes--row-diff (old new)
  "Return (REMOVED . ADDED) between sets of OLD and NEW rows."
  (let ((seen (make-hash-table :test #'equal)) added)
    (dolist (row old) (puthash row 'old seen))
    (dolist (row new)
      (unless (gethash row seen) (push row added))
      (puthash row 'new seen))
    (cons (seq-filter (lambda (row) (eq (gethash row seen) 'old)) old)
          (nreverse added))))

(defun gnosis-nodes--write-relations (db file table column rows)
  "Reconcile ROWS of TABLE owned through COLUMN by FILE, or insert if FILE is nil."
  (let* ((name (gnosis-sqlite--ident table))
         (old (when file
                (gnosis-sqlite-select
                 db (format "SELECT * FROM %s WHERE %s IN (SELECT id FROM nodes WHERE file = ?)"
                            name column) (list file))))
         (diff (gnosis-nodes--row-diff old rows)))
    (dolist (pair (car diff))
      (gnosis-sqlite-execute
       db (format "DELETE FROM %s WHERE %s = ? AND %s = ?"
                  name column (if (eq table 'node-tag) "tag" "dest")) pair))
    (when (cdr diff)
      (gnosis-nodes--add-rows table (mapcar #'vconcat (cdr diff)) t))))

(defun gnosis-nodes--add-rows (table rows &optional ignore-duplicates)
  "Insert ROWS into TABLE in batches that fit the parameter limit."
  (when rows
    (let ((limit (gnosis-sqlite--max-variable-number (gnosis--ensure-db))))
      (dolist (batch (seq-partition rows (/ limit (length (car rows)))))
        (gnosis--insert-into table batch ignore-duplicates)))))

(defun gnosis-nodes--update-rows (db filename rows mtime hash)
  "Update retained nodes of FILENAME, returning just the new ROWS.
Only an ID that disappeared loses its tags and links by cascade."
  (let ((new (make-hash-table :test #'equal)) removed)
    (dolist (row rows) (puthash (car row) row new))
    (dolist (old (gnosis-select '[id title level tags] 'nodes `(= file ,filename)))
      (let* ((id (car old)) (row (gethash id new)))
        (cond ((null row) (push id removed))
              ((not (equal row old))
               (gnosis-sqlite-execute
                db "UPDATE nodes SET title = ?, level = ?, tags = ? WHERE id = ?"
                (append (cdr row) (list id)))))
        (remhash id new)))
    (gnosis-sqlite-execute-batch db "DELETE FROM nodes WHERE id IN (%s)" removed)
    (gnosis-sqlite-execute
     db "UPDATE nodes SET mtime = ?, hash = ? WHERE file = ? AND (mtime IS NOT ? OR hash IS NOT ?)"
     (list mtime hash filename mtime hash))
    (seq-filter (lambda (row) (gethash (car row) new)) rows)))

(defun gnosis-nodes--insert-file-data (table filename mtime info &optional existing)
  "Write settled INFO for FILENAME with MTIME to TABLE.
For an EXISTING note, retain unchanged rows and update file stamps together."
  (pcase-let* ((db (gnosis--ensure-db))
               (hash (car (last info)))
               (`(,rows ,tags ,links) (gnosis-nodes--file-rows info (eq table 'journal)))
               (added (if existing (gnosis-nodes--update-rows db filename rows mtime hash)
                        rows)))
    (gnosis-nodes--add-rows
     table (mapcar (pcase-lambda (`(,id ,title ,level ,encoded))
                     (vector id filename title level encoded mtime hash))
                   added))
    (when (eq table 'nodes)
      (gnosis-nodes--write-relations db (and existing filename) 'node-tag "node_id" tags)
      (gnosis-nodes--write-relations db (and existing filename) 'node-links "source" links))))

(provide 'gnosis-nodes-rows)
;;; gnosis-nodes-rows.el ends here
