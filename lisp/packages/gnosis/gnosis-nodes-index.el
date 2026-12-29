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
(declare-function gnosis-journal--directory "gnosis-journal")
(declare-function gnosis-journal--configured-file "gnosis-journal")
(declare-function gnosis-journal--file-p "gnosis-journal")
(declare-function gnosis-journal-db-sync "gnosis-journal")
(declare-function gnosis-journal--source-files "gnosis-journal")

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

;;; Files

(defun gnosis-nodes-ensure-directories ()
  "Create node directories if they do not exist."
  (unless (file-directory-p gnosis-nodes-dir)
    (make-directory gnosis-nodes-dir t)))

(defun gnosis-nodes--journal-dir ()
  "Return the journal directory, loading its owning module on demand."
  (require 'gnosis-journal)
  (gnosis-journal--directory))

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

(defun gnosis-nodes--attributes (file)
  "Return the attributes of the file FILE leads to, or nil if there is none."
  (when-let* ((attributes (file-attributes file)))
    (if (stringp (file-attribute-type attributes))
        (file-attributes (file-truename file))
      attributes)))

(defun gnosis-nodes--file-identity (file)
  "Return a physical identity key for existing FILE, or nil if absent.
Uses (DEVICE . INODE), or `file-truename' where the filesystem has neither."
  (when-let* ((attributes (gnosis-nodes--attributes file)))
    (let ((device (file-attribute-device-number attributes))
          (inode (file-attribute-inode-number attributes)))
      (if (and device inode)
          (cons device inode)
        (file-truename file)))))

(defun gnosis-nodes--node-file-owner (file)
  "Return the indexed note path physically identical to FILE, or FILE.
IDs alone never establish physical ownership."
  (or (when-let* ((id (gnosis-nodes--file-identity file)))
        (cl-loop for (key) in (gnosis-sqlite-select
                               (gnosis--ensure-db)
                               "SELECT DISTINCT file FROM nodes ORDER BY file")
                 for owner = (expand-file-name key gnosis-nodes-dir)
                 when (equal id (gnosis-nodes--file-identity owner))
                 return owner))
      file))

(defun gnosis-nodes--walk ()
  "Return Org files under `gnosis-nodes-dir'.
Leave out hidden directories, such as .git, and the journal directory."
  (unless (file-in-directory-p gnosis-nodes-dir (gnosis-nodes--journal-dir))
    (seq-filter #'gnosis-nodes--org-file-p
                (directory-files-recursively
                 gnosis-nodes-dir "\\.org\\(?:\\.gpg\\)?\\'" nil
                 (lambda (directory)
                   (not (or (string-prefix-p "." (file-name-nondirectory directory))
                            (gnosis-nodes--journal-file-p
                             (file-name-as-directory directory)))))))))

(defun gnosis-nodes--files (&optional indexed)
  "Return one path for each physical note, leaving out the journal.
Of several names for one file, keep the one in INDEXED, a hash table keyed
by index filename (default the current index)."
  (let* ((indexed (or indexed (gnosis-nodes--node-hashes)))
         (single (progn (require 'gnosis-journal) (gnosis-journal--configured-file)))
         (single-id (and single (not (file-directory-p single))
                         (gnosis-nodes--file-identity single)))
         (names (make-hash-table :test #'equal))
         ids)
    (dolist (file (gnosis-nodes--walk))
      ;; A file can go between the walk and this look.
      (when-let* ((id (gnosis-nodes--file-identity file))
                  ((not (or (equal id single-id)
                            (and (file-symlink-p file)
                                 (gnosis-nodes--journal-file-p file))))))
        (let ((other (gethash id names)))
          (unless other (push id ids))
          (when (or (not other)
                    (and (gethash (gnosis-nodes--file-key file nil) indexed)
                         (not (gethash (gnosis-nodes--file-key other nil) indexed))))
            (puthash id file names)))))
    (mapcar (lambda (id) (gethash id names)) (nreverse ids))))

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
Return (JOURNAL-FILE OWNED-IDS), or nil if no related ordinary
rows exist.  INFO is FILE's parsed replacement, when available.
An explicit relative path owns its whole snapshot even after IDs change
or the file disappears.  Basename rows still need legacy owner evidence.
Use this same resolution before physical deletion and index cleanup.
JOURNAL retains FILE's journal classification across physical deletion."
  (let* ((journal-p (or journal (gnosis-nodes--journal-file-p file)))
         (journal-file
          (cond
           (journal-p file)
           (t
            (when-let* ((single (progn
                                  (require 'gnosis-journal)
                                  (gnosis-journal--configured-file))))
              (when (equal (file-name-nondirectory file)
                           (file-name-nondirectory single))
                single))))))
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
            (list journal-file owned)))))))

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

(defvar gnosis-nodes--generation 0
  "Counts the writes to the node index.
A sync that read notes while another turn wrote starts over.")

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

(defun gnosis-nodes--delete-file (&optional file info journal-owner)
  "Delete contents for FILE in database.
Removes node rows, their tags and the links they make.  Links from other
notes stay in the index, broken or not, as they stay in those notes.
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
          (`(,journal-file ,owned)
           (if journal-p
               (dolist (id owned)
                 ;; Tags and outgoing links cascade; backlinks stay.
                 (gnosis-nodes--delete 'nodes `(= id ,id)))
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
          (gnosis-nodes--delete 'node-links `(= source ,node)))
        (cl-incf gnosis-nodes--generation)))))

(defun gnosis-nodes--mtime (file)
  "Return FILE's modification time as the index stores it."
  (format-time-string "%s" (file-attribute-modification-time (file-attributes file))))

(defun gnosis-nodes--update-journal (file info)
  "Replace the index of journal FILE with its parsed INFO."
  (gnosis-sqlite-with-transaction (gnosis--ensure-db)
    (gnosis-nodes--delete-file file info)
    (gnosis-nodes--insert-file-data
     'journal (gnosis-nodes--file-key file t) (gnosis-nodes--mtime file) info)))

(defun gnosis-nodes--update-file (file &optional journal buffer)
  "Replace the index of FILE atomically, preserving incoming links.
If JOURNAL is non-nil, index journal entries instead of regular nodes.
When BUFFER is non-nil, parse its widened contents instead of reading FILE.
Signal parsing or storage errors without changing the previous index.
Say which IDs of a note stay out because another note has them."
  (let ((info (gnosis-nodes--file-info file buffer)))
    (if journal
        (gnosis-nodes--update-journal
         (expand-file-name file (gnosis-nodes--journal-dir)) info)
      (let ((path (gnosis-nodes--node-file-owner
                   (expand-file-name file gnosis-nodes-dir))))
        (when-let* ((problems
                     (gnosis-sqlite-with-transaction (gnosis--ensure-db)
                       (gnosis-nodes--delete-file path info)
                       (gnosis-nodes--insert-settled
                        (list (cons path info)) (gnosis-nodes-select '[id file] 'nodes)))))
          (message "Gnosis: %s" (gnosis-nodes--problems-text problems)))))))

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

;;; Reading what changed

(defvar gnosis-nodes--hash-cache (make-hash-table :test #'equal)
  "Hash table of (STAMP . HASH) by file name: contents already read once.")

(defvar gnosis-nodes--set-aside (list nil)
  "(DATABASE . TABLE) of notes that syncs with DATABASE leave alone.
TABLE maps a file name to (HASH KIND . REASONS) while its contents have HASH.
KIND is `failed' for contents that do not parse and `empty' for contents
without an ID.  For a note waiting for IDs others have it is the
`gnosis-nodes--generation' of the index that was seen in, and no other.")

(defun gnosis-nodes--set-aside ()
  "Return the table of notes set aside for the current database."
  (unless (eq (car gnosis-nodes--set-aside) (gnosis--ensure-db))
    (setq gnosis-nodes--set-aside
          (cons (gnosis--ensure-db) (make-hash-table :test #'equal))))
  (cdr gnosis-nodes--set-aside))

(defun gnosis-nodes--file-stamp (file)
  "Return a value that differs once FILE's contents do, or nil if none is safe.
A write always moves the status-change time, even one that restores the
modification time.  One in the last seconds could share it with a next write."
  (when-let* ((attributes (gnosis-nodes--attributes file))
              (changed (file-attribute-status-change-time attributes))
              ((time-less-p changed (time-subtract nil 2))))
    (list changed
          (file-attribute-modification-time attributes)
          (file-attribute-size attributes)
          (file-attribute-inode-number attributes)
          (file-attribute-device-number attributes))))

(defun gnosis-nodes--file-hash (file)
  "Return the hash of FILE's contents, reading it only if it changed."
  (let ((stamp (gnosis-nodes--file-stamp file))
        (known (gethash file gnosis-nodes--hash-cache)))
    (if (and stamp (equal stamp (car known)))
        (cdr known)
      (let ((hash (gnosis-org--file-hash file)))
        (if stamp
            (puthash file (cons stamp hash) gnosis-nodes--hash-cache)
          (remhash file gnosis-nodes--hash-cache))
        hash))))

(defun gnosis-nodes--file-changed-p (file table)
  "Return non-nil if FILE's contents differ from its index in TABLE.
TABLE is either \\='nodes or \\='journal.
Reading errors propagate so sync cannot silently accept an unreadable file."
  (let ((indexed (caar (gnosis-nodes-select
                        'hash table
                        `(= file ,(gnosis-nodes--file-key file (eq table 'journal)))))))
    (not (and indexed (equal (gnosis-nodes--file-hash file) indexed)))))

(defconst gnosis-nodes--unsettled "unsettled"
  "Stored as the mtime of a note some of whose IDs another note has.
Each sync looks at such a note again, since the other one may let go.")

(defun gnosis-nodes--node-hashes ()
  "Return a hash table of the indexed content hash by index filename.
The value of a note to index again whatever it holds is `unsettled'."
  (let ((table (make-hash-table :test #'equal)))
    (pcase-dolist (`(,file ,hash ,mtime)
                   (gnosis-sqlite-select
                    (gnosis--ensure-db) "SELECT DISTINCT file, hash, mtime FROM nodes"))
      (unless (gethash file table)
        (puthash file
                 (if (and hash (not (equal mtime gnosis-nodes--unsettled))) hash 'unsettled)
                 table)))
    table))

(defun gnosis-nodes--changes (files indexed force)
  "Compare FILES with INDEXED, a table from `gnosis-nodes--node-hashes'.
Return (CHANGED GONE PROBLEMS): files to index, index filenames without a
file, and (KEY . REASON) for the notes left alone.  A note can only get the
ID it waits for once another changes or goes.  With FORCE, all changed."
  (let ((present (make-hash-table :test #'equal))
        (aside (gnosis-nodes--set-aside))
        changed waiting gone problems)
    (dolist (file files)
      (let ((key (gnosis-nodes--file-key file nil)))
        (puthash key t present)
        (condition-case err
            (let ((hash (unless force (gnosis-nodes--file-hash file))))
              (pcase (gethash file aside)
                ((guard force) (push file changed))
                ((guard (equal hash (gethash key indexed))))
                (`(,(pred (equal hash)) ,(pred (eql gnosis-nodes--generation)) . ,reasons)
                 (push `(,file ,key . ,reasons) waiting))
                ((and `(,(pred (equal hash)) ,kind ,reason)
                      ;; Rows of earlier contents must still go.
                      (guard (or (eq kind 'failed)
                                 (and (eq kind 'empty) (not (gethash key indexed))))))
                 (push (cons key reason) problems))
                (_ (push file changed))))
          (file-error (push (cons key (error-message-string err)) problems)))))
    (maphash (lambda (key _) (unless (gethash key present) (push key gone))) indexed)
    (if (or changed gone)
        (setq changed (append changed (mapcar #'car waiting)))
      (pcase-dolist (`(,_ ,key . ,reasons) waiting)
        (dolist (reason reasons) (push (cons key reason) problems))))
    (list (nreverse changed) (nreverse gone) (nreverse problems))))

;;; Settling IDs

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

(defun gnosis-nodes--insert-settled (parsed owners)
  "Insert PARSED, ((FILE . INFO) ...), whose old rows are gone.
OWNERS is as for `gnosis-nodes--settle-ids'.  Return its problems."
  (let ((files (make-hash-table :test #'equal)))
    (pcase-let ((`(,settled . ,problems)
                 (gnosis-nodes--settle-ids
                  (mapcar (pcase-lambda (`(,file . ,info))
                            (let ((key (gnosis-nodes--file-key file nil)))
                              (puthash key file files)
                              (cons key info)))
                          parsed)
                  owners)))
      (pcase-dolist (`(,key . ,info) settled)
        (gnosis-nodes--insert-file-data
         'nodes key
         (if (assoc key problems) gnosis-nodes--unsettled
           (gnosis-nodes--mtime (gethash key files)))
         info))
      problems)))

;;; Sync

(defun gnosis-nodes--read-note (file live)
  "Parse FILE, or its visiting buffer if LIVE.  Return (INFO . REASON).
REASON says why it holds no node, or is nil.  Set such a file aside."
  (let* ((aside (gnosis-nodes--set-aside))
         (buffer (and live (find-buffer-visiting file)))
         ;; What a buffer holds says nothing about the file.
         (hash (unless buffer (ignore-errors (gnosis-nodes--file-hash file)))))
    (remhash file aside)
    (condition-case err
        (let ((info (gnosis-nodes--file-info file buffer)))
          (if (gnosis-nodes--info-ids info) (list info)
            (puthash file `(,(car (last info)) empty "No ID property") aside)
            (cons info "No ID property")))
      (error
       (let ((reason (error-message-string err)))
         ;; Not if it was being written: the finished note may parse.
         (when (and hash (equal hash (ignore-errors (gnosis-nodes--file-hash file))))
           (puthash file `(,hash failed ,reason) aside))
         (cons nil reason))))))

(defun gnosis-nodes--read-notes (files live)
  "Parse FILES, or their visiting buffers if LIVE.
Return (PARSED . PROBLEMS), ((FILE . INFO) ...) and ((KEY . REASON) ...).
A file without IDs is in both: its old rows go."
  (let (parsed problems)
    (gnosis-org-with-parse-buffer
      (dolist (file files)
        (pcase-let ((`(,info . ,reason) (gnosis-nodes--read-note file live)))
          (when info (push (cons file info) parsed))
          (when reason
            (push (cons (gnosis-nodes--file-key file nil) reason) problems)))))
    (cons (nreverse parsed) (nreverse problems))))

(defun gnosis-nodes--snapshot ()
  "Return a value that differs once the index or the vault is another."
  (list gnosis-nodes--generation (gnosis--ensure-db) gnosis-nodes-dir))

(defun gnosis-nodes--read-journal ()
  "Parse all journal entries and return their (KEY MTIME INFO)."
  (mapcar (lambda (file)
            (list (gnosis-nodes--file-key file t) (gnosis-nodes--mtime file)
                  (gnosis-nodes--file-info file (find-buffer-visiting file))))
          (gnosis-journal--source-files)))

(defun gnosis-nodes--wait (parsed problems)
  "Set aside those of PARSED, ((FILE . INFO) ...), with some of PROBLEMS.
Only once PROBLEMS, those of the index as it is now, are committed."
  (pcase-dolist (`(,file . ,info) parsed)
    (when-let* ((key (gnosis-nodes--file-key file nil))
                (reasons (cl-loop for (other . reason) in problems
                                  when (equal other key) collect reason)))
      (puthash file `(,(car (last info)) ,gnosis-nodes--generation . ,reasons)
               (gnosis-nodes--set-aside)))))

(defun gnosis-nodes--index (parsed gone snapshot &optional journal)
  "Index PARSED, ((FILE . INFO) ...), and drop the index filenames GONE.
JOURNAL, if any, is (ENTRIES), all there are, to replace the journal's rows.
Links to a dropped node stay, as they do in the notes that make them.
Return ((KEY . REASON) ...) for the IDs left out, or `stale', with nothing
written, if `gnosis-nodes--snapshot' is no longer SNAPSHOT."
  (gnosis-sqlite-with-transaction (gnosis--ensure-db)
    (if (not (equal snapshot (gnosis-nodes--snapshot))) 'stale
      (cl-incf gnosis-nodes--generation)
      (dolist (key gone)
        (gnosis-nodes--delete 'nodes `(= file ,key)))
      (let ((owners (gnosis-nodes-select '[id file] 'nodes)))
        ;; Every note is at hand, so whose rows these were needs no evidence,
        ;; unlike in `gnosis-nodes--delete-file'.
        (pcase-dolist (`(,file . ,_) parsed)
          (gnosis-nodes--delete 'nodes `(= file ,(gnosis-nodes--file-key file nil))))
        (when journal
          (gnosis--delete 'journal)
          (pcase-dolist (`(,key ,mtime ,info) (car journal))
            (gnosis-nodes--insert-file-data 'journal key mtime info)))
        (gnosis-nodes--insert-settled parsed owners)))))

(defun gnosis-nodes--scan (plain)
  "Return (FILES . INDEXED), the notes there are and the index of them.
INDEXED is a table from `gnosis-nodes--node-hashes'.  If PLAIN, leave out
encrypted notes and the journal.  Refuse a vault without notes, or a missing
journal directory, if the index has some: it is more likely unmounted."
  (let* ((indexed (gnosis-nodes--node-hashes))
         (files (and (file-directory-p gnosis-nodes-dir) (gnosis-nodes--files indexed))))
    (when (and (null files) (> (hash-table-count indexed) 0))
      (user-error "No notes in %s; the index is unchanged" gnosis-nodes-dir))
    (unless (or plain
                (file-directory-p (gnosis-nodes--journal-dir))
                (gnosis-journal--source-files)
                (null (gnosis-nodes-select 'id 'journal)))
      (user-error "No journal in %s; the index is unchanged" (gnosis-nodes--journal-dir)))
    (when plain
      (setq files (seq-remove (lambda (file) (string-suffix-p ".gpg" file)) files))
      (maphash (lambda (key _) (when (string-suffix-p ".gpg" key) (remhash key indexed)))
               indexed))
    (cons files indexed)))

(defun gnosis-nodes--sync (&optional force plain)
  "Bring the index in step with the notes.
With FORCE, index every note and journal entry again, from its visiting
buffer if any.  If PLAIN, leave encrypted notes as they are.  Return a
report: (:indexed KEYS :removed KEYS :problems ((KEY . REASON) ...)).
One bad note never keeps the others out."
  (when force (clrhash (gnosis-nodes--set-aside)))
  ;; Reading files can let another turn run, so nothing is locked meanwhile.
  (pcase-let* ((snapshot (gnosis-nodes--snapshot))
               (journal (when force (list (gnosis-nodes--read-journal))))
               (`(,files . ,indexed) (gnosis-nodes--scan plain))
               (`(,changed ,gone ,known) (gnosis-nodes--changes files indexed force))
               (`(,parsed . ,unread) (gnosis-nodes--read-notes changed force))
               (unsettled (when (or parsed gone journal)
                            (gnosis-nodes--index parsed gone snapshot journal))))
    (if (eq unsettled 'stale)
        (gnosis-nodes--sync force plain)
      (gnosis-nodes--wait parsed unsettled)
      (let ((problems (append known unread unsettled)))
        (list :indexed (seq-remove (lambda (key) (assoc key problems))
                                   (mapcar (lambda (file) (gnosis-nodes--file-key file nil))
                                           changed))
              :removed gone
              :problems problems)))))

(defun gnosis-nodes--problems-text (problems)
  "Describe PROBLEMS, ((KEY . REASON) ...), in one line."
  (let ((more (- (length problems) 3)))
    (concat (mapconcat (pcase-lambda (`(,key . ,reason)) (format "%s: %s" key reason))
                       (seq-take problems 3) "; ")
            (when (> more 0) (format "; and %d more" more)))))

;;;###autoload
(defun gnosis-nodes-db-sync (&optional force)
  "Index every note and journal entry that changed, and drop notes gone.
When FORCE (prefix arg), index all of them again.  A note that does not parse
keeps its rows, and an ID two notes have stays with the one that had it.
Return the report of `gnosis-nodes--sync'."
  (interactive "P")
  (gnosis-nodes--scan nil)
  (gnosis-nodes-ensure-directories)
  (let* ((gc-cons-threshold most-positive-fixnum)
         (report (if force (gnosis-nodes--sync t)
                   ;; Reconcile legacy journal snapshots before notes of the
                   ;; same basename can erase their ownership evidence.
                   (gnosis-journal-db-sync)
                   (gnosis-nodes--sync)))
         (problems (plist-get report :problems)))
    (message "Notes: %d indexed, %d removed%s"
             (length (plist-get report :indexed))
             (length (plist-get report :removed))
             (if problems (concat "; left out " (gnosis-nodes--problems-text problems)) ""))
    report))

;;;###autoload
(defun gnosis-nodes-db-force-sync ()
  "Force rebuild node data from files."
  (interactive)
  (when (y-or-n-p "Force rebuild node database from files?")
    (gnosis-nodes-db-sync 'force)))

;;; Reading the index

(defvar gnosis-nodes--told nil
  "The problems `gnosis-nodes-refresh' last told the user about.")

(defun gnosis-nodes--refresh ()
  "Index the notes that changed outside Romacs and return the sync report.
Cheap when none did.  Journals and encrypted notes wait for
`gnosis-nodes-db-sync', since reading them can ask for a passphrase."
  (gnosis-nodes--sync nil t))

;;;###autoload
(defun gnosis-nodes-refresh ()
  "Bring the node index in step with the note files before reading it.
On an error say so and leave the index as it was."
  (condition-case err
      (let ((problems (plist-get (gnosis-nodes--refresh) :problems)))
        (unless (equal problems gnosis-nodes--told)
          (setq gnosis-nodes--told problems)
          (when problems
            (message "Gnosis: %s" (gnosis-nodes--problems-text problems)))))
    (error (message "Gnosis: notes not refreshed: %s" (error-message-string err)))))

(defun gnosis-nodes-path (id)
  "Return the note or journal file that holds ID now, or nil."
  (gnosis-nodes-refresh)
  (seq-some (pcase-lambda (`(,table . ,directory))
              (when-let* ((key (car (gnosis-nodes-select 'file table `(= id ,id) t)))
                          (path (expand-file-name key directory))
                          ((file-exists-p path)))
                path))
            `((nodes . ,gnosis-nodes-dir) (journal . ,(gnosis-nodes--journal-dir)))))

(provide 'gnosis-nodes-index)
;;; gnosis-nodes-index.el ends here
