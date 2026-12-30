;;; gnosis-agent-notes.el --- Check notes an agent wrote  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Agents edit notes as plain files.  `gnosis-agent-notes-sync' indexes what
;; they changed and answers what a careful author would look up next: which
;; nodes a note now has, what kept one out, which links lead nowhere, and how
;; many cards cite a node whose text may have moved on.

;;; Code:

(require 'gnosis-nodes-index)
(require 'gnosis-links)

(defconst gnosis-agent-notes--limit 50
  "Most notes one report describes.")

(defun gnosis-agent-notes--key (file)
  "Return the index filename of FILE, a path in or relative to the vault."
  (let ((path (expand-file-name file gnosis-nodes-dir)))
    (unless (file-in-directory-p path gnosis-nodes-dir)
      (user-error "%s is not under %s" file gnosis-nodes-dir))
    (gnosis-nodes--file-key path nil)))

(defun gnosis-agent-notes--nodes (key)
  "Return the nodes of index filename KEY, each with the count of cards citing it."
  (let* ((db (gnosis--ensure-db))
         (nodes (gnosis-sqlite-select db "SELECT id, title FROM nodes WHERE file = ? ORDER BY rowid"
                                      (list key)))
         (counts (gnosis-sqlite-select-batch
                  db "SELECT dest, COUNT(*) FROM thema_links WHERE dest IN (%s) GROUP BY dest"
                  (mapcar (lambda (node) (romacs-link-node-key (car node))) nodes))))
    (cl-loop for (id title) in nodes
             collect (list :id (romacs-link-node-key id) :title title
                           :cards (or (cadr (assoc (romacs-link-node-key id) counts)) 0)))))

(defun gnosis-agent-notes--broken-links (key nodes items)
  "Return links from index filename KEY with known missing targets."
  (cl-loop for (source dest) in
             (gnosis-sqlite-select
              (gnosis--ensure-db)
              "SELECT l.source, l.dest FROM node_links l JOIN nodes n ON n.id = l.source
               WHERE n.file = ?" (list key))
           when (gnosis-links-broken-p dest nodes items)
           collect (list :source (romacs-link-node-key source) :dest dest)))

(defun gnosis-agent-notes--unread (key)
  "Say why a sync does not read index filename KEY, or return nil."
  (let ((file (expand-file-name key gnosis-nodes-dir)))
    (cond ((not (file-exists-p file)) "No such file")
          ((not (gnosis-nodes--org-file-p file)) "Not an Org file")
          ((gnosis-nodes--journal-file-p file) "A journal file, not a note")
          ((string-suffix-p ".gpg" key)
           "Encrypted; M-x gnosis-nodes-db-sync indexes it"))))

(defun gnosis-agent-notes--note (key problems known items)
  "Describe the note with index filename KEY, given the sync's PROBLEMS."
  (let* ((nodes (gnosis-agent-notes--nodes key))
         (reasons (or (cl-loop for (file . reason) in problems
                               when (equal file key) collect reason)
                      (ensure-list (gnosis-agent-notes--unread key))
                      (unless nodes '("Not indexed: in .git, or another name of a note")))))
    (list :file key
          :nodes (vconcat nodes)
          :broken-links (vconcat (gnosis-agent-notes--broken-links key known items))
          :problems (vconcat reasons))))

(defun gnosis-agent-notes-sync (&optional files)
  "Index the notes that changed on disk and describe FILES.
FILES are paths in the vault, by default the notes indexed or left out now.
Return :indexed and :removed counts, and :notes, at most 50, each with :file,
:nodes (:id, :title and :cards, the count of cards that cite it),
:broken-links (:source node key and :dest key) and :problems.
:more counts the notes not described."
  (let* ((keys (mapcar #'gnosis-agent-notes--key files))
         (report (gnosis-nodes--refresh))
         (problems (plist-get report :problems))
         (keys (delete-dups
                (or keys (append (plist-get report :indexed) (mapcar #'car problems)))))
         (known (and keys (gnosis-links--nodes)))
         (items (make-hash-table :test #'equal)))
    (list :indexed (length (plist-get report :indexed))
          :removed (length (plist-get report :removed))
          :notes (vconcat (mapcar (lambda (key) (gnosis-agent-notes--note key problems known items))
                                  (seq-take keys gnosis-agent-notes--limit)))
          :more (max 0 (- (length keys) gnosis-agent-notes--limit)))))

(provide 'gnosis-agent-notes)
;;; gnosis-agent-notes.el ends here
