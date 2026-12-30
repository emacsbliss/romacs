;;; gnosis-test-node-sync.el --- Notes edited outside Romacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;;; Commentary:
;; Agents write, move and delete notes as plain files.  Whatever they do, the
;; index must become what a rebuild from the same files gives.

;;; Code:

(require 'ert)
(require 'gnosis-test-helpers)
(require 'gnosis-nodes)
(require 'gnosis-journal)
(require 'gnosis-agent-notes)
(require 'gnosis-dashboard)

(defun gnosis-test-node-sync--write (name &rest ids)
  "Write note NAME with a node for each of IDS, the first one its root.
An ID given as (ID LINK) also links to the node LINK."
  (let ((file (expand-file-name name gnosis-nodes-dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (let ((root (ensure-list (car ids))))
        (insert (format ":PROPERTIES:\n:ID: %s\n:END:\n#+title: %s\n" (car root) name))
        (when (cadr root) (insert (format "[[id:%s]]\n" (cadr root)))))
      (dolist (entry (mapcar #'ensure-list (cdr ids)))
        (insert (format "* Heading %s\n:PROPERTIES:\n:ID: %s\n:END:\n" (car entry) (car entry)))
        (when (cadr entry) (insert (format "[[id:%s]]\n" (cadr entry))))))))

(defun gnosis-test-node-sync--remove (name)
  "Delete note NAME."
  (delete-file (expand-file-name name gnosis-nodes-dir)))

(defun gnosis-test-node-sync--index ()
  "Return the index as sorted (NODES LINKS), without times."
  (mapcar (lambda (rows) (sort rows (lambda (a b) (string< (format "%s" a) (format "%s" b)))))
          (list (gnosis-select '[id file title hash] 'nodes)
                (gnosis-select '[source dest] 'node-links))))

(defun gnosis-test-node-sync--nodes ()
  "Return the sorted (ID FILE) pairs of the index."
  (sort (gnosis-select '[id file] 'nodes) (lambda (a b) (string< (car a) (car b)))))

(defun gnosis-test-node-sync--settled ()
  "Refresh, and check that the index is what a rebuild gives."
  (gnosis-nodes-refresh)
  (let ((index (gnosis-test-node-sync--index)))
    (gnosis-nodes-db-sync t)
    (should (equal index (gnosis-test-node-sync--index)))))

(defmacro gnosis-test-node-sync--with-vault (&rest body)
  "Run BODY with an indexed vault: a.org links to b.org, which has a child."
  (declare (indent 0) (debug t))
  `(gnosis-test-with-db
     (let ((gnosis-nodes-dir (expand-file-name "nodes/" gnosis-dir))
           (gnosis-journal-dir (expand-file-name "journal/" gnosis-dir))
           (gnosis-journal-file nil)
           (gnosis-nodes--told nil)
           (org-id-track-globally nil))
       (gnosis-test-node-sync--write "a.org" '("a" "b"))
       (gnosis-test-node-sync--write "b.org" "b" "b1")
       (gnosis-nodes-refresh)
       (should (equal '(("a" "a.org") ("b" "b.org") ("b1" "b.org"))
                      (gnosis-test-node-sync--nodes)))
       ,@body)))

(ert-deftest gnosis-test-node-sync-follows-outside-edits ()
  "New, moved, rewritten and deleted notes, and headings swapped between two."
  (gnosis-test-node-sync--with-vault
    (gnosis-test-node-sync--write "new.org" "n")
    (gnosis-test-node-sync--settled)
    (rename-file (expand-file-name "b.org" gnosis-nodes-dir)
                 (expand-file-name "c.org" gnosis-nodes-dir))
    (gnosis-test-node-sync--settled)
    (should (equal "c.org" (gnosis-get 'file 'nodes '(= id "b1"))))
    ;; The link to a moved node survives the move.
    (should (member '("a" "b") (gnosis-select '[source dest] 'node-links)))
    ;; b1 and n trade places: neither file can be settled before the other.
    (gnosis-test-node-sync--write "c.org" "b" "n")
    (gnosis-test-node-sync--write "new.org" "x" "b1")
    (gnosis-test-node-sync--settled)
    (should (equal '(("a" "a.org") ("b" "c.org") ("b1" "new.org") ("n" "c.org") ("x" "new.org"))
                   (gnosis-test-node-sync--nodes)))
    ;; Into a subdirectory with every ID new, as an agent's rewrite can be.
    (gnosis-test-node-sync--remove "new.org")
    (gnosis-test-node-sync--write "sub/new.org" "y")
    (gnosis-test-node-sync--remove "c.org")
    (gnosis-test-node-sync--settled)
    (should (equal '(("a" "a.org") ("y" "sub/new.org")) (gnosis-test-node-sync--nodes)))))

(ert-deftest gnosis-test-node-sync-copied-id-keeps-its-first-note ()
  "A copied ID stays with its note, keeps nothing else out, and is let go of."
  (gnosis-test-node-sync--with-vault
    ;; The copy sorts first and both files change, so order alone would lose b.
    (gnosis-test-node-sync--write "0copy.org" "z" "b")
    (gnosis-test-node-sync--write "b.org" "b" "b1" "b2")
    (gnosis-test-node-sync--write "new.org" "n")
    (let ((report (gnosis-nodes-db-sync)))
      (should (equal '(("0copy.org" . "ID b is already in b.org"))
                     (plist-get report :problems))))
    (should (equal '(("a" "a.org") ("b" "b.org") ("b1" "b.org") ("b2" "b.org")
                     ("n" "new.org") ("z" "0copy.org"))
                   (gnosis-test-node-sync--nodes)))
    ;; Nothing changed, so nothing is written, which would end a page cursor.
    (let ((writes (gnosis-sqlite-select (gnosis--ensure-db) "SELECT total_changes()")))
      (should (equal '("0copy.org") (mapcar #'car (plist-get (gnosis-nodes--refresh) :problems))))
      (should (equal writes (gnosis-sqlite-select (gnosis--ensure-db)
                                                  "SELECT total_changes()"))))
    (gnosis-test-node-sync--settled)
    (should (equal "b.org" (gnosis-get 'file 'nodes '(= id "b"))))
    ;; The owner drops the ID.  The copy did not change, yet must take it.
    (gnosis-test-node-sync--write "b.org" "b0")
    (gnosis-test-node-sync--settled)
    (should (equal "0copy.org" (gnosis-get 'file 'nodes '(= id "b"))))
    ;; Every reason is kept, and a copy that went and came back is indexed.
    (gnosis-test-node-sync--write "2copy.org" "y" "b" "b0")
    (gnosis-nodes-refresh)
    (should (equal '["ID b is already in 0copy.org" "ID b0 is already in b.org"]
                   (plist-get (aref (plist-get (gnosis-agent-notes-sync '("2copy.org")) :notes) 0)
                              :problems)))
    (let ((copy (expand-file-name "2copy.org" gnosis-nodes-dir)))
      (rename-file copy (concat copy ".away"))
      (gnosis-nodes-refresh)
      (rename-file (concat copy ".away") copy))
    (gnosis-test-node-sync--settled)
    (should (gnosis-get 'file 'nodes '(= id "y")))
    ;; A save in Romacs lets go of an ID too.
    (gnosis-test-node-sync--write "1copy.org" "b")
    (gnosis-nodes-refresh)
    (gnosis-test-node-sync--write "0copy.org" "z")
    (gnosis-nodes-update-file (expand-file-name "0copy.org" gnosis-nodes-dir))
    (gnosis-test-node-sync--settled)
    (should (equal "1copy.org" (gnosis-get 'file 'nodes '(= id "b"))))))

(ert-deftest gnosis-test-node-sync-bad-note-keeps-the-others ()
  "An unparsable note keeps its old rows, is named once, and blocks nothing."
  (gnosis-test-node-sync--with-vault
    (with-temp-file (expand-file-name "b.org" gnosis-nodes-dir)
      (insert ":PROPERTIES:\n:ID: b\n:END:\nNo title\n"))
    (with-temp-file (expand-file-name "plain.org" gnosis-nodes-dir)
      (insert "#+title: Plain\nNo ID\n"))
    (gnosis-test-node-sync--write "new.org" "n")
    (cl-flet ((check ()
                (should (equal '("b.org" "plain.org")
                               (sort (mapcar #'car (plist-get (gnosis-nodes--refresh) :problems))
                                     #'string<)))
                (should (equal '(("a" "a.org") ("b" "b.org") ("b1" "b.org") ("n" "new.org"))
                               (gnosis-test-node-sync--nodes)))))
      (check)
      ;; What is known not to parse is not parsed again.
      (cl-letf (((symbol-function 'gnosis-nodes--read-note)
                 (lambda (&rest _) (ert-fail "Read a known note again"))))
        (check)))
    ;; Not even a rebuild loses the rows of a note it cannot parse.
    (gnosis-test-node-sync--settled)
    (should (equal "b.org" (gnosis-get 'file 'nodes '(= id "b1"))))))

(ert-deftest gnosis-test-node-sync-note-losing-its-ids ()
  "Rows go when a note loses its IDs, also once a save put them back."
  (gnosis-test-node-sync--with-vault
    (dolist (index (list (lambda (_) (gnosis-nodes-refresh)) #'gnosis-nodes-update-file))
      (gnosis-test-node-sync--write "b.org" "b" "b1")
      (funcall index (expand-file-name "b.org" gnosis-nodes-dir))
      (should (equal '(("a" "a.org") ("b" "b.org") ("b1" "b.org"))
                     (gnosis-test-node-sync--nodes)))
      (with-temp-file (expand-file-name "b.org" gnosis-nodes-dir) (insert "#+title: B\n"))
      (gnosis-test-node-sync--settled)
      (should (equal '(("a" "a.org")) (gnosis-test-node-sync--nodes))))))

(ert-deftest gnosis-test-node-sync-note-finished-while-read ()
  "A note completed just as its first half failed to parse is read again."
  (gnosis-test-node-sync--with-vault
    (with-temp-file (expand-file-name "new.org" gnosis-nodes-dir) (insert ":PROPERTIES:\n"))
    (let ((info (symbol-function 'gnosis-nodes--file-info)))
      (cl-letf (((symbol-function 'gnosis-nodes--file-info)
                 (lambda (&rest args)
                   (unwind-protect (apply info args)
                     (gnosis-test-node-sync--write "new.org" "n")))))
        (gnosis-nodes-refresh)))
    (gnosis-test-node-sync--settled)
    (should (equal "new.org" (gnosis-get 'file 'nodes '(= id "n"))))))

(ert-deftest gnosis-test-node-sync-failed-write-is-tried-again ()
  "A note whose write was rolled back is not taken for indexed."
  (gnosis-test-node-sync--with-vault
    (gnosis-test-node-sync--write "copy.org" "z" "b")
    (let ((insert (symbol-function 'gnosis-nodes--insert-settled)))
      (cl-letf (((symbol-function 'gnosis-nodes--insert-settled)
                 (lambda (&rest args) (apply insert args) (error "Disk full"))))
        (gnosis-nodes-refresh)))
    (should-not (gnosis-get 'file 'nodes '(= id "z")))
    ;; Nor one that a caller rolled back.
    (ignore-errors
      (gnosis-sqlite-with-transaction (gnosis--ensure-db)
        (gnosis-nodes-refresh)
        (should (gnosis-get 'file 'nodes '(= id "z")))
        (error "Stop")))
    (should-not (gnosis-get 'file 'nodes '(= id "z")))
    (gnosis-test-node-sync--settled)
    (should (gnosis-get 'file 'nodes '(= id "z")))))

(ert-deftest gnosis-test-node-sync-bad-buffer-is-not-the-file ()
  "A rebuild from a broken unsaved buffer does not keep its file out later."
  (gnosis-test-node-sync--with-vault
    (gnosis-test-node-sync--write "c.org" "c")
    (with-current-buffer (find-file-noselect (expand-file-name "c.org" gnosis-nodes-dir))
      (erase-buffer)
      (gnosis-nodes-db-sync t)
      (set-buffer-modified-p nil)
      (kill-buffer))
    (gnosis-nodes-refresh)
    (should (gnosis-get 'file 'nodes '(= id "c")))))

(ert-deftest gnosis-test-node-sync-rebuild-with-journal ()
  "A rebuild retries stale snapshots and sets conflicting journals aside."
  (gnosis-test-node-sync--with-vault
    (cl-flet ((day (&rest args)
                (let ((gnosis-nodes-dir gnosis-journal-dir))
                  (apply #'gnosis-test-node-sync--write args)))
              (entries () (sort (gnosis-select 'id 'journal nil t) #'string<)))
      (day "day.org" "d" "old")
      (gnosis-nodes-db-sync t)
      ;; Another turn saves an entry while the notes are read.
      (let ((read (symbol-function 'gnosis-nodes--read-notes))
            (other t))
        (cl-letf (((symbol-function 'gnosis-nodes--read-notes)
                   (lambda (&rest args)
                     (when other
                       (setq other nil)
                       (day "day.org" "d" "new")
                       (gnosis-nodes-update-file (expand-file-name "day.org" gnosis-journal-dir)))
                     (apply read args))))
          (gnosis-nodes-db-sync t)))
      (should (equal '("d" "new") (entries)))
      ;; Another turn turns to another journal, with a file of the same name.
      (let ((read (symbol-function 'gnosis-nodes--read-notes))
            (gnosis-journal-dir gnosis-journal-dir)
            (second (expand-file-name "second/" gnosis-dir)))
        (let ((gnosis-journal-dir second)) (day "day.org" "other"))
        (cl-letf (((symbol-function 'gnosis-nodes--read-notes)
                   (lambda (&rest args)
                     (setq gnosis-journal-dir second)
                     (apply read args))))
          (gnosis-nodes-db-sync t))
        (should (equal '("other") (entries))))
      (gnosis-nodes-db-sync t)
      (should (equal '("d" "new") (entries)))
      ;; A rebuild does not look into subdirectories, so a title makes none.
      (let ((gnosis-nodes-timestring nil))
        (ignore-errors (gnosis-nodes--create-file "2026/12/29" gnosis-journal-dir)))
      (should-not (file-exists-p (expand-file-name "2026" gnosis-journal-dir)))
      ;; A duplicate journal ID cannot stop an unrelated note deletion.
      (day "day2.org" "d")
      (gnosis-test-node-sync--remove "b.org")
      (let ((report (gnosis-nodes-db-sync t)))
        (should (assoc "day2.org" (plist-get report :problems)))
        (should-not (gnosis-select 'id 'nodes '(= file "b.org")))
        (should (equal '("d" "new") (entries)))))))

(ert-deftest gnosis-test-node-sync-other-turn-while-reading ()
  "What another turn indexes while notes are read is not undone."
  (gnosis-test-node-sync--with-vault
    (gnosis-test-node-sync--write "a.org" "a" "old")
    (gnosis-test-node-sync--remove "b.org")
    (let ((read (symbol-function 'gnosis-nodes--read-notes))
          (other t))
      (cl-letf (((symbol-function 'gnosis-nodes--read-notes)
                 (lambda (&rest args)
                   (prog1 (apply read args)
                     (when other
                       (setq other nil)
                       (gnosis-test-node-sync--write "a.org" "a" "new")
                       (gnosis-test-node-sync--write "b.org" "b")
                       (gnosis-nodes-refresh))))))
        (gnosis-nodes-refresh)))
    (should (equal '(("a" "a.org") ("b" "b.org") ("new" "a.org"))
                   (gnosis-test-node-sync--nodes)))
    (gnosis-test-node-sync--settled)
    ;; Another turn turns to another vault: none of this one's notes go there.
    (gnosis-test-node-sync--write "late.org" "l")
    (let ((read (symbol-function 'gnosis-nodes--read-notes))
          (elsewhere (expand-file-name "elsewhere/" gnosis-dir)))
      (cl-letf (((symbol-function 'gnosis-nodes--read-notes)
                 (lambda (&rest args)
                   (prog1 (apply read args) (setq gnosis-nodes-dir elsewhere)))))
        (gnosis-nodes-refresh))
      (should-not (gnosis-get 'file 'nodes '(= id "l"))))))

(ert-deftest gnosis-test-node-sync-leaves-out-journal-alias ()
  "A link in the vault to a journal entry does not make it a note."
  (gnosis-test-node-sync--with-vault
    (let ((gnosis-nodes-dir gnosis-journal-dir)) (gnosis-test-node-sync--write "day.org" "j"))
    (make-symbolic-link (expand-file-name "day.org" gnosis-journal-dir)
                        (expand-file-name "alias.org" gnosis-nodes-dir))
    (gnosis-nodes-refresh)
    (should-not (gnosis-get 'file 'nodes '(= id "j")))))

(ert-deftest gnosis-test-node-sync-deleted-note-leaves-broken-links ()
  "After the delete command an agent still learns which links broke."
  (gnosis-test-node-sync--with-vault
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (gnosis-nodes-delete-file (expand-file-name "b.org" gnosis-nodes-dir)))
    (gnosis-test-node-sync--settled)
    (should (equal [(:source "a" :dest "b")]
                   (plist-get (aref (plist-get (gnosis-agent-notes-sync '("a.org")) :notes) 0)
                              :broken-links)))))

(ert-deftest gnosis-test-node-sync-link-maintenance-sees-files ()
  "Link commands judge by the notes there are, and keep the links they make."
  (gnosis-test-node-sync--with-vault
    (gnosis-test--add-basic-thema "[[id:b]]" "A" '("t") nil 201)
    (gnosis--insert-into 'thema-links '([201 "b"]))
    (gnosis-test-node-sync--remove "b.org")
    (let (shown)
      (cl-letf (((symbol-function 'gnosis-dashboard-output-themata)
                 (lambda (ids) (setq shown ids))))
        (gnosis-dashboard-themata-show-orphaned))
      (should (equal '(201) shown)))
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (gnosis-links-cleanup)
      (should-not (gnosis-select 'dest 'thema-links nil t))
      ;; The note comes back, and so does the card's link to it.
      (gnosis-test-node-sync--write "b.org" "b" "b1")
      (gnosis-links-sync))
    (should (equal '("b") (gnosis-select 'dest 'thema-links nil t)))
    (should (member '("a" "b") (gnosis-select '[source dest] 'node-links)))
    (gnosis-test-node-sync--settled)))

(ert-deftest gnosis-test-node-sync-hidden-directory ()
  "Notes in a hidden directory are notes, but Git's files are not."
  (gnosis-test-node-sync--with-vault
    (gnosis-test-node-sync--write ".private/c.org" "c")
    (gnosis-test-node-sync--write ".git/refs/d.org" "d")
    (gnosis-test-node-sync--settled)
    (should (equal ".private/c.org" (gnosis-get 'file 'nodes '(= id "c"))))
    (should-not (gnosis-get 'file 'nodes '(= id "d")))
    (should-not (equal [] (plist-get (aref (plist-get (gnosis-agent-notes-sync '(".git/refs/d.org"))
                                                      :notes) 0)
                                     :problems)))))

(ert-deftest gnosis-test-node-sync-heals-mixed-rows ()
  "A row left by another reading of a note does not keep its ID."
  (gnosis-test-node-sync--with-vault
    (gnosis--insert-into 'nodes '(["extra" "a.org" "Old" 1 nil "0" "other"]))
    (gnosis-test-node-sync--write "c.org" "extra")
    (gnosis-test-node-sync--settled)
    (should (equal "c.org" (gnosis-get 'file 'nodes '(= id "extra"))))))

(ert-deftest gnosis-test-node-sync-looks-at-no-file-in-a-transaction ()
  "Looking at a file can let another turn run, which must not be inside one."
  (gnosis-test-node-sync--with-vault
    (gnosis-test-node-sync--write "new.org" "n")
    (let ((mtime (symbol-function 'gnosis-nodes--mtime))
          (looks 0))
      (cl-letf (((symbol-function 'gnosis-nodes--mtime)
                 (lambda (file)
                   (cl-incf looks)
                   (should-not gnosis-sqlite--transaction-dbs)
                   (funcall mtime file))))
        (gnosis-nodes--refresh)
        (gnosis-nodes-db-sync t))
      (should (> looks 3)))))

(ert-deftest gnosis-test-node-sync-journal-file-becomes-note ()
  "A journal file moved into the vault is a note only, and keeps its links."
  (gnosis-test-node-sync--with-vault
    (cl-flet ((day (&rest args)
                (let ((gnosis-nodes-dir gnosis-journal-dir))
                  (apply #'gnosis-test-node-sync--write args)))
              (entries () (sort (gnosis-select 'id 'journal nil t) #'string<)))
      (day "day.org" '("d" "b") "entry" "gone")
      (gnosis-nodes-db-sync t)
      (dolist (sync (list #'gnosis-nodes-refresh #'gnosis-nodes-db-sync
                          (lambda () (gnosis-nodes-db-sync t))))
        (delete-file (expand-file-name "day.org" gnosis-journal-dir))
        (gnosis-test-node-sync--write "archive.org" '("d" "b") "entry")
        (funcall sync)
        (should (equal '("gone") (entries)))
        (should (equal "archive.org" (gnosis-get 'file 'nodes '(= id "d"))))
        ;; It moves back unchanged, and all of it is in the journal again.
        (gnosis-test-node-sync--remove "archive.org")
        (day "day.org" '("d" "b") "entry" "gone")
        (gnosis-nodes-db-sync)
        (should (equal '("d" "entry" "gone") (entries))))
      ;; The note can come first, and the journal's file go later.
      (gnosis-test-node-sync--write "archive.org" '("d" "b") "entry")
      (gnosis-nodes-refresh)
      (should (equal '("d" "entry" "gone") (entries)))
      (delete-file (expand-file-name "day.org" gnosis-journal-dir))
      (gnosis-nodes-refresh)
      (should (equal '("gone") (entries)))
      ;; An entry with a note's ID goes, and the note's links stay.
      (day "day.org" "d")
      (gnosis-nodes-db-sync)
      (day "day.org" "other")
      (gnosis-nodes-db-sync)
      (should (equal '("other") (entries)))
      (should (member '("d" "b") (gnosis-select '[source dest] 'node-links)))
      ;; The single journal file, now a note, no longer has the heading h.
      (delete-file (expand-file-name "day.org" gnosis-journal-dir))
      (gnosis-test-node-sync--write "single.org" "s" "h")
      (let ((gnosis-journal-file (expand-file-name "single.org" gnosis-nodes-dir)))
        (gnosis-nodes-db-sync t)
        (should (equal '("h" "s") (entries))))
      (gnosis-test-node-sync--write "single.org" "s")
      (gnosis-nodes-db-sync t)
      (should-not (entries))
      (should-not (gnosis-nodes-path "h")))))

(ert-deftest gnosis-test-node-sync-missing-vault-keeps-index ()
  "An unmounted or emptied vault does not empty the index."
  (gnosis-test-node-sync--with-vault
    (let ((before (gnosis-test-node-sync--index)))
      (rename-file gnosis-nodes-dir (expand-file-name "away" gnosis-dir))
      (gnosis-nodes-refresh)
      (dolist (force '(nil t))
        (should-error (gnosis-nodes-db-sync force) :type 'user-error))
      (should (equal before (gnosis-test-node-sync--index)))
      (should-not (gnosis-nodes-path "b"))
      ;; Nor does a vault of which only the journal was left.
      (rename-file (expand-file-name "away" gnosis-dir)
                   (directory-file-name gnosis-nodes-dir))
      (let ((gnosis-journal-dir (expand-file-name "journal/" gnosis-nodes-dir)))
        (gnosis-test-node-sync--write "journal/day.org" "d")
        (gnosis-nodes-db-sync t)
        (gnosis--delete 'nodes '(= file "a.org"))
        (gnosis--delete 'nodes '(= file "b.org"))
        (rename-file gnosis-nodes-dir (expand-file-name "away" gnosis-dir))
        (gnosis-nodes-db-sync t)
        (gnosis-nodes-path "d")
        (should-not (file-exists-p gnosis-nodes-dir))
        ;; An unmounted volume can leave its empty directory.
        (make-directory gnosis-journal-dir t)
        (gnosis-test-node-sync--write "a.org" "a")
        (gnosis-nodes-db-sync t)
        (should (equal '("d") (gnosis-select 'id 'journal nil t)))))))

(ert-deftest gnosis-test-node-sync-commands-see-outside-edits ()
  "Node commands find what an agent just wrote or moved."
  (gnosis-test-node-sync--with-vault
    (save-window-excursion
      (gnosis-test-node-sync--write "new.org" "n")
      (let ((gnosis-nodes-completing-read-func
             (lambda (_ candidates &rest _) (car (member "new.org" candidates)))))
        (gnosis-nodes-find))
      (should (equal "n" (org-id-get)))
      (kill-buffer)
      (rename-file (expand-file-name "b.org" gnosis-nodes-dir)
                   (expand-file-name "c.org" gnosis-nodes-dir))
      (gnosis-nodes-goto-id "b1")
      (should (equal "c.org" (file-name-nondirectory buffer-file-name)))
      (kill-buffer)
      ;; Both files stay, so only their contents tell where the heading went.
      (gnosis-test-node-sync--write "c.org" "b")
      (gnosis-test-node-sync--write "a.org" "a" "b1")
      (gnosis-nodes-goto-id "b1")
      (should (equal "a.org" (file-name-nondirectory buffer-file-name)))
      (kill-buffer)
      ;; Moved while the prompt was open.
      (let ((gnosis-nodes-completing-read-func
             (lambda (_ candidates &rest _)
               (rename-file (expand-file-name "c.org" gnosis-nodes-dir)
                            (expand-file-name "d.org" gnosis-nodes-dir))
               (car (member "c.org" candidates)))))
        (gnosis-nodes-find))
      (should (equal "d.org" (file-name-nondirectory buffer-file-name)))
      (kill-buffer)
      (gnosis-test-node-sync--write "late.org" "l")
      (gnosis-nodes-find nil nil "l")
      (should (equal "l" (org-id-get)))
      (kill-buffer))))

(ert-deftest gnosis-test-node-sync-hash-cache-sees-every-write ()
  "A cached hash never outlives the contents, even with its times put back."
  (gnosis-test-node-sync--with-vault
    (let* ((file (expand-file-name "a.org" gnosis-nodes-dir))
           (time (file-attribute-modification-time (file-attributes file))))
      ;; Let each stamp settle, so that the cache is really used.
      (while (not (gnosis-nodes--file-stamp file)) (sleep-for 0.1))
      (let ((before (gnosis-nodes--file-hash file)))
        (cl-letf (((symbol-function 'gnosis-org--file-hash)
                   (lambda (_) (ert-fail "Read an unchanged file"))))
          (should (equal before (gnosis-nodes--file-hash file))))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (search-forward "b]]")
          (replace-match "x]]")
          (write-region nil nil file nil 'silent))
        (set-file-times file time)
        (while (not (gnosis-nodes--file-stamp file)) (sleep-for 0.1))
        (should-not (equal before (gnosis-nodes--file-hash file)))))))

(ert-deftest gnosis-test-node-sync-agent-report ()
  "An agent learns its note's nodes, citing cards, dead links and problems."
  (gnosis-test-node-sync--with-vault
    (gnosis-test--add-basic-thema "Q?" "A" '("t") nil 201)
    (gnosis--insert-into 'thema-links '([201 "b"]))
    (gnosis-test-node-sync--write "b.org" '("b" "nowhere") '("b1" "a"))
    (let* ((report (gnosis-agent-notes-sync '("b.org" "gone.org")))
           (notes (plist-get report :notes)))
      (should (= 1 (plist-get report :indexed)))
      (should (equal (aref notes 0)
                     '(:file "b.org"
                       :nodes [(:id "b" :title "b.org" :cards 1)
                               (:id "b1" :title "b.org:Heading b1" :cards 0)]
                       :broken-links [(:source "b" :dest "nowhere")]
                       :problems [])))
      (should (equal ["No such file"] (plist-get (aref notes 1) :problems))))
    ;; What a sync does not read is not reported as fine.
    (dolist (name '("list.txt" "secret.org.gpg"))
      (let (file-name-handler-alist)
        (write-region "x" nil (expand-file-name name gnosis-nodes-dir) nil 'silent))
      (should-not (equal [] (plist-get (aref (plist-get (gnosis-agent-notes-sync (list name))
                                                        :notes) 0)
                                       :problems))))
    (should-error (gnosis-agent-notes-sync '("../outside.org")) :type 'user-error)))

(ert-deftest gnosis-test-node-sync-conflict-preserves-alias ()
  "A conflicting journal keeps the rows written under its previous alias."
  (gnosis-test-node-sync--with-vault
    (let ((file (expand-file-name "day.org" gnosis-journal-dir))
          (alias (expand-file-name "old-name" gnosis-journal-dir)))
      (let ((gnosis-nodes-dir gnosis-journal-dir))
        (gnosis-test-node-sync--write "first.org" "one")
        (gnosis-test-node-sync--write "day.org" "two"))
      (make-symbolic-link file alias)
      (gnosis-nodes-db-sync t)
      (gnosis-sqlite-execute gnosis-db "UPDATE journal SET file=? WHERE id=?" '("old-name" "two"))
      (should (equal "old-name" (gnosis-get 'file 'journal '(= id "two"))))
      (let ((before (gnosis-select '* 'journal '(= id "two")))
            (gnosis-nodes-dir gnosis-journal-dir))
        (gnosis-test-node-sync--write "day.org" "two" "one")
        (let ((gnosis-nodes-dir (expand-file-name "nodes/" gnosis-dir)))
          (should (assoc "day.org" (plist-get (gnosis-nodes-db-sync t) :problems)))
          (should (equal before (gnosis-select '* 'journal '(= id "two")))))))))

(ert-deftest gnosis-test-node-sync-empty-or-unreadable-journal ()
  "Removing all IDs clears the rows, while untranslated ciphertext preserves them."
  (gnosis-test-node-sync--with-vault
    (let ((file-name-handler-alist nil)
          (file (expand-file-name "day.org.gpg" gnosis-journal-dir)))
      (let ((gnosis-nodes-dir gnosis-journal-dir))
        (gnosis-test-node-sync--write "day.org.gpg" "one"))
      (gnosis-nodes-db-sync t)
      (dolist (cipher '("-----BEGIN PGP MESSAGE-----\n" "\301\014\252\273\377"))
        (let ((coding-system-for-write 'no-conversion))
          (with-temp-file file (insert cipher)))
        (should (assoc "day.org.gpg" (plist-get (gnosis-nodes-db-sync t) :problems)))
        (should (equal '("one") (gnosis-select 'id 'journal nil t))))
      (with-temp-file file (insert "* Σήμερα\n:PROPERTIES:\n:ID: two\n:END:\n"))
      (let ((coding-system-for-read 'utf-8)) (gnosis-nodes-db-sync t))
      (should (equal '("two") (gnosis-select 'id 'journal nil t)))
      (with-temp-file file (insert "* Just prose\n"))
      (gnosis-nodes-db-sync t)
      (should-not (gnosis-select 'id 'journal)))))

(provide 'gnosis-test-node-sync)
;;; gnosis-test-node-sync.el ends here
