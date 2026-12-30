;;; gnosis-test-node-paths.el --- Node path identity -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;;; Commentary:
;; Save, rebuild, navigate and delete same-basename files in a nested vault.

;;; Code:

(require 'ert)
(require 'gnosis-test-helpers)
(require 'gnosis-nodes)
(require 'gnosis-journal)

(defmacro gnosis-test-node-paths--with-vault (&rest body)
  "Run BODY with root A and nested B sharing a basename, and journal J."
  (declare (indent 0) (debug t))
  `(gnosis-test-with-db
     (let* ((gnosis-nodes-dir (expand-file-name "nodes/" gnosis-dir))
            (gnosis-journal-dir (expand-file-name "journal/" gnosis-nodes-dir))
            (gnosis-journal-file nil)
            (org-id-track-globally nil)
            (make-backup-files nil)
            (create-lockfiles nil)
            (a (expand-file-name "same.org" gnosis-nodes-dir))
            (b (expand-file-name "sub/same.org" gnosis-nodes-dir))
            (j (expand-file-name "same.org" gnosis-journal-dir)))
       (dolist (entry (list (cons a "root") (cons b "nested") (cons j "journal")))
         (make-directory (file-name-directory (car entry)) t)
         (with-temp-file (car entry)
           (insert (format ":PROPERTIES:\n:ID: %s\n:END:\n#+title: %s\n#+filetags: :kept:\nNeedle %s\n"
                           (cdr entry) (cdr entry) (cdr entry)))))
       (unwind-protect
           (save-window-excursion ,@body)
         (dolist (buffer (buffer-list))
           (with-current-buffer buffer
             (when (or (and buffer-file-name
                            (file-in-directory-p buffer-file-name gnosis-dir))
                       gnosis-nodes--deleted-file)
               (set-buffer-modified-p nil)
               (let ((kill-buffer-query-functions nil))
                 (kill-buffer buffer)))))))))

(ert-deftest gnosis-test-node-paths-save-reuses-only-own-parse ()
  "A prose save parses once and keeps relations, even with a namesake."
  (gnosis-test-node-paths--with-vault
    (gnosis-nodes-db-sync t)
    (let ((parse (symbol-function 'gnosis-nodes--file-info))
          (changes (lambda () (caar (sqlite-select gnosis-db "SELECT total_changes()"))))
          reads)
      (cl-letf (((symbol-function 'gnosis-nodes--file-info)
                 (lambda (file &rest args)
                   (push file reads)
                   (apply parse file args))))
        (dolist (file (list a b))
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-max))
            (insert "More prose.\n")
            (setq reads nil)
            (let ((before (funcall changes)))
              (save-buffer)
              (should (equal reads (if (equal file a) (list a) (list a b))))
              (should (= 1 (- (funcall changes) before)))
              (should (equal (gnosis-nodes--file-hash file)
                             (car (gnosis-select 'hash 'nodes
                                                 `(= file ,(file-relative-name
                                                            file gnosis-nodes-dir)) t)))))))))))

(defun gnosis-test-node-paths--bytes (file)
  "Return literal bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun gnosis-test-node-paths--index ()
  "Return the node, journal, tag and link indexes."
  (mapcar (lambda (table) (gnosis-select '* table))
          '(nodes journal node-tag node-links)))

(ert-deftest gnosis-test-node-paths-native-save-navigation-rebuild ()
  "Native saves and rebuilds retain both paths and visit the actual IDs."
  (gnosis-test-node-paths--with-vault
    (let ((root-bytes (gnosis-test-node-paths--bytes a)))
      (dolist (file (list a b))
        (with-current-buffer (find-file-noselect file)
          (should gnosis-nodes-mode)
          (goto-char (point-max))
          (insert "Saved.\n")
          (call-interactively #'save-buffer)))
      (should (equal '(("root" "same.org") ("nested" "sub/same.org"))
                     (gnosis-select '[id file] 'nodes)))
      (should (equal (concat root-bytes "Saved.\n")
                     (gnosis-test-node-paths--bytes a)))
      (dolist (entry (list (cons a "root") (cons b "nested")))
        (gnosis-nodes-goto-id (cdr entry))
        (should (equal buffer-file-name (car entry)))
        (should (equal (org-id-get) (cdr entry)))
        (should (eq (key-binding (kbd "C-c C-o")) #'org-open-at-point)))
      (let ((bytes (mapcar #'gnosis-test-node-paths--bytes (list a b j))))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (call-interactively #'gnosis-nodes-db-force-sync))
        (should (equal bytes (mapcar #'gnosis-test-node-paths--bytes (list a b j))))
        (should (equal '("nested" "root")
                       (sort (gnosis-select 'id 'nodes nil t) #'string<)))
        (should (equal '("journal") (gnosis-select 'id 'journal nil t)))
        (should (equal '("nested" "root")
                       (sort (gnosis-nodes-search-content "Needle") #'string<)))
        (gnosis-nodes-find "nested")
        (should (equal buffer-file-name b))))))

(ert-deftest gnosis-test-node-paths-incremental-discovery ()
  "Ordinary sync discovers descendants but skips journal and lock files."
  (gnosis-test-node-paths--with-vault
    (let ((lock (expand-file-name "sub/.#same.org" gnosis-nodes-dir)))
      (with-temp-file lock (insert ":PROPERTIES:\n:ID: lock\n:END:\n"))
      (gnosis-nodes-db-sync)
      (should (equal '("nested" "root")
                     (sort (gnosis-select 'id 'nodes nil t) #'string<)))
      (should (equal '("journal") (gnosis-select 'id 'journal nil t)))
      (let ((before (gnosis-test-node-paths--index)))
        (gnosis-nodes-db-sync)
        (should (equal before (gnosis-test-node-paths--index)))))))

(ert-deftest gnosis-test-node-paths-symlink-and-hardlink-owner-dedup ()
  "Deduplicate symlinks and hardlinks to the same physical file and keep retained owner."
  (gnosis-test-node-paths--with-vault
    (gnosis-nodes-db-sync t)
    (let ((sym (expand-file-name "alias-sym.org" gnosis-nodes-dir))
          (hard (expand-file-name "alias-hard.org" gnosis-nodes-dir)))
      (make-symbolic-link a sym)
      (add-name-to-file a hard)
      (let ((files (gnosis-nodes--files)))
        (should (= 2 (length files)))
        (should (member a files))
        (should (member b files))
        (should-not (member sym files))
        (should-not (member hard files)))
      (should (equal a (gnosis-nodes--node-file-owner sym)))
      (should (equal a (gnosis-nodes--node-file-owner hard))))))

(defun gnosis-test-node-paths--saved-rows ()
  "Read all saved node and relation columns in deterministic order."
  (mapcar (lambda (table)
            (sqlite-select gnosis-db (format "SELECT * FROM %s ORDER BY 1,2" table)))
          '(nodes node_tag node_links)))

(ert-deftest gnosis-test-node-paths-save-matches-rebuild ()
  "Compare real saves with a rebuild through tag, link, parent and ID changes."
  (gnosis-test-node-paths--with-vault
    (gnosis-nodes-db-sync t)
    (cl-flet ((save-as (file body)
                (with-current-buffer (find-file-noselect file)
                  (goto-char (point-min))
                  (search-forward "Needle ")
                  (forward-line 1)
                  (delete-region (point) (point-max))
                  (insert body)
                  (save-buffer))
                (let ((rows (gnosis-test-node-paths--saved-rows)))
                  (gnosis-nodes-db-sync t)
                  (should (equal rows (gnosis-test-node-paths--saved-rows))))))
      (let ((child "\n:PROPERTIES:\n:ID: child\n:END:\n")
            (parent "* Tree\n:PROPERTIES:\n:ID: tree\n:END:\n"))
        (save-as a (concat "* Bud :spring:" child "[[id:root]] [[id:root]]\n"))
        (save-as a (concat "* Bud :summer:" child "[[id:root]] [[id:root]]\n"))
        (save-as a (concat parent "** Leaf :summer:" child "[[id:nested]]\n"))
        (save-as a parent)
        (save-as b (concat "* Leaf" child "[[id:tree]]\n"))
        (save-as a "")))))

(provide 'gnosis-test-node-paths)
;;; gnosis-test-node-paths.el ends here
