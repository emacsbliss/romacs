;;; gnosis-nodes-index.el --- Index of node files  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; Author: Thanos Apollo <public@thanosapollo.org>
;; Keywords: extensions

;;; Commentary:

;; The Org files under `gnosis-nodes-dir' are the notes.  The node tables
;; are an index of them, rebuilt from the files alone.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'gnosis-org)
(require 'gnosis-db)
(require 'gnosis-sqlite)
(declare-function gnosis-journal--dir "gnosis-journal")
(declare-function gnosis-journal--configured-file "gnosis-journal")
(declare-function gnosis-journal--file-p "gnosis-journal")
(declare-function gnosis-journal-db-sync "gnosis-journal")

(defgroup gnosis-nodes nil
  "Gnosis node management."
  :group 'gnosis)

(defcustom gnosis-nodes-dir (expand-file-name "Notes" "~")
  "Directory with gnosis nodes, including files in subdirectories."
  :type 'directory)

;;; Tables

(defun gnosis-nodes-select (value table &optional restrictions flatten)
  "Select VALUE from TABLE, optionally with RESTRICTIONS.
Optional argument FLATTEN, when non-nil, flattens the result.
Delegates to `gnosis-select'."
  (gnosis-select value table restrictions flatten))

(defun gnosis-nodes--insert-into (table values &optional or-ignore)
  "Insert VALUES to TABLE.
Delegates to `gnosis--insert-into' (unified DB).
When OR-IGNORE, skip rows that violate UNIQUE constraints."
  (gnosis--insert-into table values or-ignore))

(defun gnosis-nodes--delete (table value)
  "From TABLE use where to delete VALUE.
Delegates to `gnosis--delete' (unified DB)."
  (gnosis--delete table value))

(defun gnosis-nodes--purge-tables ()
  "Delete all rows from node and journal tables for full rebuild."
  (dolist (table '(nodes journal node-links node-tag))
    (gnosis--delete table)))

;;; Files

(defun gnosis-nodes-ensure-directories ()
  "Create node directories if they do not exist."
  (unless (file-directory-p gnosis-nodes-dir)
    (make-directory gnosis-nodes-dir t)))

(defun gnosis-nodes--journal-dir ()
  "Return the journal directory, loading its owning module on demand."
  (require 'gnosis-journal)
  (gnosis-journal--dir))

(defun gnosis-nodes--journal-file-p (file)
  "Return non-nil if FILE belongs to the configured journal."
  (and file
       (or (file-in-directory-p file (gnosis-nodes--journal-dir))
           (progn
             (require 'gnosis-journal)
             (gnosis-journal--file-p file)))))

(defun gnosis-nodes--file-key (file journal)
  "Return the index filename for FILE.
Retain the path relative to `gnosis-nodes-dir', or to the journal
directory when JOURNAL is non-nil.  A configured single journal file
may be outside that directory."
  (file-relative-name (expand-file-name file)
                      (if journal (gnosis-nodes--journal-dir)
                        gnosis-nodes-dir)))

(defun gnosis-nodes--org-file-p (file)
  "Return non-nil for regular Org FILE inputs, excluding Emacs lockfiles."
  (and (not (string-prefix-p ".#" (file-name-nondirectory file)))
       (string-match-p "\\.org\\(?:\\.gpg\\)?$" file)
       (file-regular-p file)))

(defvar-local gnosis-nodes--deleted-file nil
  "File and database of a deleted node retained in this recovery buffer.
The value is (FILE DATABASE), optionally followed by journal index
filenames and their rows before deletion.  The buffer no longer visits
FILE, so an ordinary save cannot silently recreate the deleted file.")

(defun gnosis-nodes--file-buffer (file)
  "Return FILE's visiting buffer or its detached deletion recovery buffer."
  (or (get-file-buffer file)
      (seq-find (lambda (buffer)
                  (with-current-buffer buffer
                    (and (not buffer-file-name)
                         (equal (seq-take gnosis-nodes--deleted-file 2)
                                (list (expand-file-name file) gnosis-db)))))
                (buffer-list))))

(defun gnosis-nodes--file-info (file &optional buffer)
  "Parse FILE, or the widened contents of BUFFER when non-nil."
  (if buffer
      (with-temp-buffer
        (insert (with-current-buffer buffer
                  (save-restriction (widen) (buffer-string))))
        (gnosis-org-get-buffer-info))
    (gnosis-org-get-file-info file)))

(defvar gnosis-nodes--owner-cache nil
  "Dynamically bound hash table mapping file identity to owner path during sync.")

(defun gnosis-nodes--file-identity (file)
  "Return a physical identity key for existing FILE, or nil if absent.
Uses (DEVICE . INODE) from `file-attributes', resolving symlink leaves
via `file-truename', with `file-truename' fallback when inode/device is nil."
  (when-let* ((attrs (file-attributes file)))
    (when (stringp (file-attribute-type attrs))
      (setq attrs (file-attributes (file-truename file))))
    (when attrs
      (let ((dev (file-attribute-device-number attrs))
            (ino (file-attribute-inode-number attrs)))
        (if (and dev ino)
            (cons dev ino)
          (file-truename file))))))

(defun gnosis-nodes--owner-table (&optional owners)
  "Return a hash table mapping physical file identity to retained owner path.
OWNERS defaults to distinct indexed filenames from the nodes table in order."
  (let ((rows (or owners
                  (gnosis-sqlite-select
                   (gnosis--ensure-db)
                   "SELECT DISTINCT file FROM nodes ORDER BY file")))
        (table (make-hash-table :test #'equal)))
    (dolist (row rows table)
      (let* ((owner (expand-file-name (car row) gnosis-nodes-dir))
             (id (gnosis-nodes--file-identity owner)))
        (when (and id (not (gethash id table)))
          (puthash id owner table))))))

(cl-defun gnosis-nodes--node-file-owner (file &optional owners)
  "Return the retained ordinary index pathname physically identical to FILE.
OWNERS may be a hash table from `gnosis-nodes--owner-table', a list of
index filename rows, or nil (using `gnosis-nodes--owner-cache' or querying
the current node index).  Without an indexed physical owner, return FILE
unchanged.  IDs alone never establish physical ownership."
  (let ((id (gnosis-nodes--file-identity file)))
    (cond
     ((null id) file)
     ((hash-table-p owners) (or (gethash id owners) file))
     ((and (null owners) (hash-table-p gnosis-nodes--owner-cache))
      (or (gethash id gnosis-nodes--owner-cache) file))
     (t
      (let ((rows (or owners
                      (gnosis-sqlite-select
                       (gnosis--ensure-db)
                       "SELECT DISTINCT file FROM nodes ORDER BY file"))))
        (or (cl-loop for row in rows
                     for owner = (expand-file-name (car row) gnosis-nodes-dir)
                     when (equal id (gnosis-nodes--file-identity owner))
                     return owner)
            file))))))

(defun gnosis-nodes--files ()
  "Return distinct physical Org sources, except journals.
Prefer retained indexed pathnames over newly discovered aliases."
  (require 'gnosis-journal)
  (let* ((owners (gnosis-nodes--owner-table))
         (journal-dir (gnosis-nodes--journal-dir))
         (journal-single (gnosis-journal--configured-file))
         (journal-single-id (and journal-single
                                 (not (file-directory-p journal-single))
                                 (gnosis-nodes--file-identity journal-single)))
         (seen (make-hash-table :test #'equal))
         result)
    (dolist (file (directory-files-recursively
                   gnosis-nodes-dir "\\.org\\(?:\\.gpg\\)?$" nil
                   (lambda (directory)
                     (not (gnosis-nodes--journal-file-p
                           (file-name-as-directory directory))))))
      (when (and (gnosis-nodes--org-file-p file)
                 (not (file-in-directory-p file journal-dir)))
        (let ((id (gnosis-nodes--file-identity file)))
          (unless (or (and journal-single
                           (or (equal (expand-file-name file) journal-single)
                               (and journal-single-id
                                    (equal id journal-single-id))))
                      (and id (gethash id seen)))
            (when id (puthash id t seen))
            (push (or (and id (gethash id owners)) file) result)))))
    (nreverse result)))

;;; Ownership

(defun gnosis-nodes--legacy-journal-ids (file ids)
  "Return legacy node IDs owned by journal FILE containing current IDS.
Legacy rows store only a basename and the hash of their whole file.
A surviving ID identifies that old snapshot, including removed headings.
Keep snapshots identified by the ordinary same-basename file.  If any
snapshot has no unambiguous owner, require an index-only full rebuild."
  (let* ((basename (file-name-nondirectory file))
         (rows (gnosis-nodes-select '[id hash] 'nodes `(= file ,basename)))
         (other-file (expand-file-name basename gnosis-nodes-dir)))
    (when rows
      (let* ((other-info (when (and (or (gnosis-nodes--file-buffer other-file)
                                         (file-exists-p other-file))
                                    (not (equal (expand-file-name file) other-file))
                                    (not (file-equal-p file other-file)))
                           (gnosis-nodes--file-info
                            other-file (gnosis-nodes--file-buffer other-file))))
             (other-ids (mapcar (lambda (item) (plist-get item :id))
                                (butlast other-info 2)))
             (hashes (delete-dups
                      (cl-loop for (id hash) in rows
                               when (member id ids) collect hash)))
             (other-hashes (delete-dups
                            (cl-loop for (id hash) in rows
                                     when (member id other-ids) collect hash))))
        (dolist (row rows)
          (let ((hash (cadr row)))
            (unless (and (stringp hash) (not (string-empty-p hash))
                         (if (member hash hashes)
                             (not (member hash other-hashes))
                           (member hash other-hashes)))
              (user-error "Ambiguous legacy journal index; run gnosis-nodes-db-force-sync"))))
        (cl-loop for (id hash) in rows
                 when (member hash hashes) collect id)))))

(defun gnosis-nodes--check-node-ownership (file &optional excluded cleanup)
  "Require unambiguous ordinary basename rows before acting on FILE.
EXCLUDED contains IDs already assigned to the configured journal.
Old descendant saves used basenames: a surviving root ID identifies its
whole snapshot, including removed headings.  Unidentified snapshots need
an explicit index-only rebuild, not a guess based on the requested path.
When CLEANUP is non-nil, permit missing-root index-only cleanup if no
same-basename source survives.  Never use a successor buffer as evidence."
  (let* ((basename (file-name-nondirectory file))
         (rows (seq-remove
                (lambda (row) (member (car row) excluded))
                (gnosis-nodes-select '[id hash] 'nodes `(= file ,basename)))))
    (when rows
      (let* ((root (expand-file-name basename gnosis-nodes-dir))
             (buffer (gnosis-nodes--file-buffer root))
             (info (when (or buffer (file-exists-p root))
                     (gnosis-nodes--file-info root buffer)))
             (ids (mapcar (lambda (item) (plist-get item :id))
                          (butlast info 2)))
             (hashes (cl-loop for (id hash) in rows
                              when (and (member id ids)
                                        (stringp hash)
                                        (not (string-empty-p hash)))
                              collect hash)))
        (unless (or (seq-every-p
                     (lambda (row)
                       (or (member (car row) ids)
                           (member (cadr row) hashes)))
                     rows)
                    (and cleanup (not info)
                         (equal (expand-file-name file) root)
                         (not (seq-some
                               (lambda (other)
                                 (equal (file-name-nondirectory other) basename))
                               (gnosis-nodes--files)))))
          (user-error "Unresolved basename node index; run gnosis-nodes-db-force-sync (index-only rebuild)"))))))

(defun gnosis-nodes--journal-ownership (file &optional info journal)
  "Resolve ordinary rows belonging to the journal affected by FILE.
Return (JOURNAL-FILE OWNED-IDS CURRENT-IDS), or nil if no related ordinary
rows exist.  INFO is FILE's parsed replacement, when available.
An explicit relative path owns its whole snapshot even after IDs change
or the file disappears.  Basename rows still need legacy owner evidence.
Use this same resolution before physical deletion and index cleanup.
JOURNAL retains FILE's journal classification across physical deletion."
  (let* ((journal-p (or journal (gnosis-nodes--journal-file-p file)))
         (journal-file
          (if journal-p file
            (when-let* ((single (progn
                                  (require 'gnosis-journal)
                                  (gnosis-journal--configured-file))))
              (when (equal (file-name-nondirectory file)
                           (file-name-nondirectory single))
                single)))))
    (when journal-file
      (let* ((basename (file-name-nondirectory journal-file))
             (key (gnosis-nodes--file-key journal-file nil))
             (explicit (unless (equal key basename)
                         (gnosis-nodes-select 'id 'nodes `(= file ,key) t))))
        (when (or explicit (gnosis-nodes-select 'id 'nodes `(= file ,basename)))
          (let* ((journal-info
                  (or (and journal-p info)
                      (when (or (gnosis-nodes--file-buffer journal-file)
                                (file-exists-p journal-file))
                        (gnosis-nodes--file-info
                         journal-file (gnosis-nodes--file-buffer journal-file)))))
                 (ids (mapcar (lambda (item) (plist-get item :id))
                              (butlast journal-info 2)))
                 (owned (append explicit
                                (gnosis-nodes--legacy-journal-ids journal-file ids))))
            (list journal-file owned ids)))))))

(defun gnosis-nodes--journal-indexed-file-p (file)
  "Return non-nil for journal FILE or its missing retained index path.
An exact index filename remains evidence after unlinking an external alias;
do not infer ownership from an ID shared with another physical file."
  (or (gnosis-nodes--journal-file-p file)
      (and file (not (file-exists-p file))
           (gnosis-nodes-select 'id 'journal
                                `(= file ,(gnosis-nodes--file-key file t))))))

(defun gnosis-nodes--journal-index-files (file)
  "Return index filenames owned by journal FILE, including physical aliases.
Keep FILE's own key even without rows, for cleanup after physical deletion.
Only filesystem identity, never shared IDs or hashes, establishes an alias."
  (let ((key (gnosis-nodes--file-key file t))
        (directory (gnosis-nodes--journal-dir)))
    (cons key
          (seq-filter
           (lambda (other)
             (and (not (equal key other))
                  (file-equal-p file (expand-file-name other directory))))
           (mapcar #'car (gnosis-sqlite-select
                          (gnosis--ensure-db) "SELECT DISTINCT file FROM journal"))))))

;;; Rows

(defun gnosis-nodes--insert-file-data (table filename mtime info)
  "Insert parsed INFO for FILENAME with MTIME into TABLE and its indexes."
  (let ((hash (car (last info))))
    (dolist (item (butlast info 2))
      (when-let* ((id (plist-get item :id)))
        (gnosis-nodes--insert-into
         table `([,id ,filename ,(plist-get item :title)
                      ,(plist-get item :level)
                      ;; Preserve the nested Lisp-string tag representation.
                      ,(gnosis-sqlite--serialize (plist-get item :tags))
                      ,mtime ,hash]))
        ;; The junction table references nodes, not journal entries.
        (when (eq table 'nodes)
          (dolist (tag (plist-get item :tags))
            (gnosis-nodes--insert-into 'node-tag `([,id ,tag]) t)))
        (when (and (eq table 'nodes) (stringp (plist-get item :master)))
          (gnosis-nodes--insert-into
           'node-links `([,id ,(plist-get item :master)]) t))))
    (when (eq table 'nodes)
      (dolist (link (car (last (butlast info))))
        (gnosis-nodes--insert-into
         'node-links `[,(cdr link) ,(car link)] t)))))

(defun gnosis-nodes--delete-file (&optional file preserve-incoming info journal-owner)
  "Delete contents for FILE in database.
Removes node rows, associated links, and tags.
When PRESERVE-INCOMING is non-nil, retain links from other files.
INFO, when non-nil, is FILE's parsed replacement for journal adoption.
JOURNAL-OWNER is (FILENAMES ROWS), captured before physical deletion.
Reconcile journal ownership and check ordinary basename ownership before
erasing evidence; refuse unresolved ownership without changing the index."
  (let* ((file (or file (buffer-file-name)))
         (journal-p (or journal-owner (gnosis-nodes--journal-indexed-file-p file))))
    (gnosis-sqlite-with-transaction (gnosis--ensure-db)
      (let* ((ownership (gnosis-nodes--journal-ownership file info journal-p))
             ;; Ownership parsing can run Org hooks.  Resolve aliases afterward.
             (filenames (if journal-p
                            (or (car journal-owner) (gnosis-nodes--journal-index-files file))
                          (list (gnosis-nodes--file-key file nil)))))
        (when (and journal-owner
                   (not (equal (cadr journal-owner)
                               (gnosis-nodes-select '* 'journal
                                                    `(in file ,(vconcat filenames))))))
          (user-error "Journal index changed since deletion; sync surviving files"))
        (pcase ownership
          (`(,journal-file ,owned ,ids)
           (if journal-p
               (dolist (id owned)
                 ;; Tags and outgoing links cascade; only survivors keep backlinks.
                 (gnosis-nodes--delete 'nodes `(= id ,id))
                 (unless (and preserve-incoming (member id ids))
                   (gnosis-nodes--delete 'node-links `(= dest ,id))))
             (when owned
               ;; Use the index operation, never the journal's TODO save hook.
               (gnosis-nodes--update-file
                journal-file t (gnosis-nodes--file-buffer journal-file))))))
        ;; Resolve rows only after adoption, so an ordinary namesake cannot
        ;; delete the journal rows or their surviving incoming links.
        (unless journal-p
          (gnosis-nodes--check-node-ownership file nil (not info)))
        (dolist (node (gnosis-nodes-select
                      'id (if journal-p 'journal 'nodes)
                      `(in file ,(vconcat filenames)) t))
          (gnosis-nodes--delete (if journal-p 'journal 'nodes) `(= id ,node))
          (gnosis-nodes--delete 'node-tag `(= node-id ,node))
          (gnosis-nodes--delete 'node-links `(= source ,node))
          (unless preserve-incoming
            (gnosis-nodes--delete 'node-links `(= dest ,node))))))))

(defun gnosis-nodes--update-file (file &optional journal buffer)
  "Replace the index of FILE atomically, preserving incoming links.
If JOURNAL is non-nil, index journal entries instead of regular nodes.
When BUFFER is non-nil, parse its widened contents instead of reading FILE.
Signal parsing or storage errors without changing the previous index."
  (let* ((info (gnosis-nodes--file-info file buffer))
         (full-path (let ((path (expand-file-name
                                 file (if journal (gnosis-nodes--journal-dir)
                                        gnosis-nodes-dir))))
                      (if journal path (gnosis-nodes--node-file-owner path))))
         (mtime (format-time-string
                 "%s" (file-attribute-modification-time
                       (file-attributes full-path)))))
    (gnosis-sqlite-with-transaction (gnosis--ensure-db)
      (gnosis-nodes--delete-file full-path t info)
      (gnosis-nodes--insert-file-data
       (if journal 'journal 'nodes) (gnosis-nodes--file-key full-path journal)
       mtime info))
    (when (and (not journal) (hash-table-p gnosis-nodes--owner-cache))
      (when-let* ((id (gnosis-nodes--file-identity full-path)))
        (unless (gethash id gnosis-nodes--owner-cache)
          (puthash id full-path gnosis-nodes--owner-cache))))))

(defun gnosis-nodes-update-file (&optional file index-only)
  "Update contents of FILE in database.
Removes all contents of FILE in database, adding them anew.
When FILE is the current buffer's file, parses the buffer directly
instead of re-reading from disk (avoids re-decrypting .gpg files).
INDEX-ONLY is accepted for compatibility and ignored; journal
saves never complete external tasks.
Unresolved basename ownership requires `gnosis-nodes-db-force-sync'."
  (ignore index-only)
  (let* ((file (or file (buffer-file-name)))
	 (journal-p (gnosis-nodes--journal-file-p file))
	 (buf (and file (find-buffer-visiting file))))
    (gnosis-nodes--update-file file journal-p buf)))

;;; Sync

(defun gnosis-nodes--file-changed-p (file table &optional hashes)
  "Return non-nil if FILE's contents differ from its index in TABLE.
TABLE is either \\='nodes or \\='journal.  Compare hashes even when mtimes
agree: retained timestamps and some filesystems have only second precision.
When HASHES is a hash table mapping relative filenames to stored hashes,
look up FILE there instead of querying SQLite.
Reading errors propagate so sync cannot silently accept an unreadable file."
  (let* ((filename (gnosis-nodes--file-key file (eq table 'journal)))
         (db-hash (if hashes
                      (gethash filename hashes)
                    (caar (gnosis-nodes-select
                           'hash table `(= file ,filename))))))
    (or (not db-hash)
        (not (equal (gnosis-org--file-hash file) db-hash)))))

(defun gnosis-nodes--node-hashes ()
  "Return a hash table mapping indexed node filenames to stored hashes."
  (let ((table (make-hash-table :test #'equal)))
    (pcase-dolist (`(,file ,hash)
                   (gnosis-sqlite-select
                    (gnosis--ensure-db) "SELECT DISTINCT file, hash FROM nodes"))
      (when (and file hash (not (gethash file table)))
        (puthash file hash table)))
    table))

(defun gnosis-nodes-db-update-files (&optional force source-files)
  "Sync node files with progress reporting.
Normally index changed files from disk, leaving visiting buffers untouched.
When FORCE, rebuild all files using visiting contents when available.
Only rebuild indexes; do not complete journal TODOs.
SOURCE-FILES, when non-nil, retains discovery made before a forced purge."
  (gnosis-nodes-ensure-directories)
  (let* ((all-files (or source-files (gnosis-nodes--files)))
         (files (if force
                    all-files
                  (let ((hashes (gnosis-nodes--node-hashes)))
                    (with-temp-buffer
                      (let ((gnosis-org--hash-buffer (current-buffer)))
                        (cl-remove-if-not
                         (lambda (file)
                           (gnosis-nodes--file-changed-p file 'nodes hashes))
                         all-files)))))))
    (if (zerop (length files))
        (message "No files to sync")
      (let ((gnosis-nodes--owner-cache (gnosis-nodes--owner-table))
            (progress (make-progress-reporter
                       (format "Processing %d/%d files..."
                               (length files)
                               (length all-files))
                       0 (length files))))
        (gnosis-org-with-parse-buffer
          (cl-loop for file in files
                   for i from 0
                   do (progn
                        ;; External sync indexes disk.  Explicit rebuilds retain
                        ;; the live-buffer recovery behavior of the save writer.
                        (if force
                            (gnosis-nodes-update-file file t)
                          (gnosis-nodes--update-file file))
                        (progress-reporter-update progress i))))
        (progress-reporter-done progress)))))

;;;###autoload
(defun gnosis-nodes-db-sync (&optional force)
  "Sync node database with progress reporting.
When FORCE (prefix arg), rebuild from scratch."
  (interactive "P")
  (let ((gc-cons-threshold most-positive-fixnum))
    (gnosis-nodes-ensure-directories)
    (message "Syncing nodes database...")
    (let ((source-files (gnosis-nodes--files)))
     (gnosis-sqlite-with-transaction (gnosis--ensure-db)
      (when force
	(gnosis-nodes--purge-tables)
	(message "Purged all node/journal tables for rebuild."))
      ;; Reconcile legacy journal snapshots before ordinary basename-wide
      ;; updates can erase their ownership evidence.  Keep both in this
      ;; transaction so ambiguous ownership leaves the entire index unchanged.
      (message "Syncing journal files...")
      (require 'gnosis-journal)
      (gnosis-journal-db-sync force)
      (gnosis-nodes-db-update-files force source-files)))
    (message "Node sync complete!")))

;;;###autoload
(defun gnosis-nodes-db-force-sync ()
  "Force rebuild node data from files."
  (interactive)
  (when (y-or-n-p "Force rebuild node database from files?")
    (gnosis-nodes-db-sync 'force)))

(provide 'gnosis-nodes-index)
;;; gnosis-nodes-index.el ends here
