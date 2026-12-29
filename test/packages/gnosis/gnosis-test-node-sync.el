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
    ;; The owner drops the ID.  The copy did not change, yet must take it.
    (gnosis-test-node-sync--write "b.org" "b0")
    (gnosis-test-node-sync--settled)
    (should (equal "0copy.org" (gnosis-get 'file 'nodes '(= id "b"))))))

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
        (check)))))

(ert-deftest gnosis-test-node-sync-missing-vault-keeps-index ()
  "An unmounted or emptied vault does not empty the index."
  (gnosis-test-node-sync--with-vault
    (let ((before (gnosis-test-node-sync--index)))
      (rename-file gnosis-nodes-dir (expand-file-name "away" gnosis-dir))
      (gnosis-nodes-refresh)
      (should-error (gnosis-nodes-db-sync) :type 'user-error)
      (should (equal before (gnosis-test-node-sync--index))))))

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
    (should-error (gnosis-agent-notes-sync '("../outside.org")) :type 'user-error)))

(provide 'gnosis-test-node-sync)
;;; gnosis-test-node-sync.el ends here
