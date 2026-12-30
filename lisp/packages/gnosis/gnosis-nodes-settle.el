;;; gnosis-nodes-settle.el --- Which note owns a node ID  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Pure functions over parsed notes, for `gnosis-nodes-index'.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defun gnosis-nodes--info-ids (info)
  "Return the node IDs in INFO, a value of `gnosis-nodes--file-info'."
  (delq nil (mapcar (lambda (item) (plist-get item :id)) (butlast info 2))))

(defun gnosis-nodes--settle-info (key info owners conflict)
  "Return INFO without the IDs that belong to a file other than KEY.
OWNERS maps an ID to its (KEY . USED) and learns the IDs taken here.
Call CONFLICT with each ID left out and the key of its owner."
  (let ((items (seq-filter
                (lambda (item)
                  (let* ((id (plist-get item :id))
                         (owner (gethash id owners)))
                    (cond ((null id) t)
                          ((and owner (or (cdr owner) (not (equal (car owner) key))))
                           (funcall conflict id (car owner))
                           nil)
                          (t (puthash id (cons key t) owners)))))
                (butlast info 2)))
        (links (seq-filter
                (lambda (link)
                  (let ((owner (gethash (cdr link) owners)))
                    (and owner (equal (car owner) key))))
                (car (last info 2)))))
    (append items (list links (car (last info))))))

(defun gnosis-nodes--settle-ids (parsed owners)
  "Give every ID in PARSED to one file.
PARSED is ((KEY . INFO) ...), the files to index.  OWNERS is ((ID KEY) ...),
the index before.  A file keeps the IDs it still has, so a copied note never
takes them, and an ID its note lost goes to the first file with it.
Return (SETTLED . PROBLEMS): PARSED without the IDs others own, and
\(KEY . REASON) for each ID left out."
  (let ((kept (make-hash-table :test #'equal))
        (table (make-hash-table :test #'equal))
        problems)
    (pcase-dolist (`(,key . ,info) parsed)
      (puthash key t kept)
      (dolist (id (gnosis-nodes--info-ids info))
        (puthash (cons key id) t kept)))
    (pcase-dolist (`(,id ,key) owners)
      (when (or (not (gethash key kept)) (gethash (cons key id) kept))
        (puthash id (list key) table)))
    (let ((settled
           (mapcar (pcase-lambda (`(,key . ,info))
                     (cons key
                           (gnosis-nodes--settle-info
                            key info table
                            (lambda (id owner)
                              (push (cons key (format "ID %s is already in %s" id owner))
                                    problems)))))
                   parsed)))
      (cons settled (nreverse problems)))))

(defun gnosis-nodes--settle-journal (kept entries problems owners)
  "Keep a journal file intact when one of its IDs is taken.
ENTRIES are (KEY MTIME INFO FILENAMES), OWNERS the journal's previous (ID KEY) rows.
Return (KEPT ENTRIES PROBLEMS) with conflicting files moved to KEPT.
Recheck survivors since a retained file gets all its old IDs back."
  (let ((keys (make-hash-table :test #'equal)) conflicts)
    (dolist (key kept) (puthash key key keys))
    (dolist (entry entries)
      (dolist (name (nth 3 entry)) (puthash name (car entry) keys)))
    (setq owners (cl-loop for (id name) in owners
                          for key = (gethash name keys)
                          when key collect (list id key)))
    (while (setq conflicts
                 (cdr (gnosis-nodes--settle-ids
                       (mapcar (lambda (entry) (cons (car entry) (nth 2 entry))) entries)
                       owners)))
      (setq entries (cl-loop for entry in entries
                             if (assoc (car entry) conflicts)
                             do (setq kept (append (nth 3 entry) kept))
                             else collect entry)
            problems (append conflicts problems)))
    (list kept entries problems)))

(provide 'gnosis-nodes-settle)
;;; gnosis-nodes-settle.el ends here
