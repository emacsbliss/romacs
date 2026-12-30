;;; gnosis-test-sources.el --- Shared Library citations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;;; Code:

(require 'ert)
(require 'gnosis-test-helpers)
(require 'gnosis-lecture)
(require 'gnosis-card)
(require 'gnosis-inbox)
(require 'gnosis-nodes)
(require 'gnosis-review)
(require 'gnosis-study)
(require 'gnosis-agent-notes)
(require 'gnosis-dashboard-nodes)
(require 'gnosis-exam)
(require 'gnosis-weak)
(require 'documents-study)

(defmacro gnosis-test-sources--with-item (&rest body)
  "Use a catalogued book and an isolated Gnosis database for BODY."
  (declare (indent 0))
  `(gnosis-test-with-db
     (let ((file (expand-file-name "example.pdf" gnosis-dir)))
       (sqlite-execute (library--database)
                       "INSERT INTO items(path,id,words,title,type) VALUES (?,'book','example','Example','book')"
                       (list file))
       ,@body)))

(ert-deftest gnosis-sources-ignore-incomplete-links ()
  "A missing ID or empty place must not create a backlink or review entry."
  (gnosis-test-sources--with-item
    (let ((text "[[library:::page=2]] [[library:book::]] [[library:book::bad]] [[library:book::page=7]] [[id:note]]"))
      (cl-letf (((symbol-function 'library-id) (lambda (_) (ert-fail "Kept an incomplete link"))))
        (let ((edited '("NEW" "basic" "Q" ("") ("A") "[[library:book::]]" ("t"))))
          (gnosis-lecture-keep-cited-file file (list edited))))
      (should (equal (gnosis-extract-id-links text) '("library:book" "note")))
      (should (equal (mapcar #'cdr (gnosis-lecture-sources text)) '((library "book" "page=7"))))
      (with-temp-buffer
        (org-mode)
        (insert ":PROPERTIES:\n:ID: root\n:END:\n" text)
        (should (equal (gnosis-org-collect-id-links) '(("library:book" . "root") ("note" . "root"))))))))

(ert-deftest gnosis-sources-survive-link-maintenance ()
  "Citations have no source note.  Cleaning broken links must keep both indexes."
  (gnosis-test-sources--with-item
    (let* ((gnosis-nodes-dir gnosis-dir)
           (file (expand-file-name "note.org" gnosis-dir))
           (link "[[library:book::page=4&slice=2][Example]]")
           (thema (gnosis-add-thema-fields "basic" "Q" nil '("A") link nil 0
                                           (gnosis-extract-id-links link)))
           (audit (gnosis--link-audit-new)))
      (should-not (gnosis-source-backlinks "uncited"))
      (let ((gnosis-db (sqlite-open)))
        (sqlite-close gnosis-db)
        (should-not (gnosis-source-backlinks "book")))
      (should (equal (gnosis-extract-id-links link) '("library:book")))
      (with-temp-file file
        (insert ":PROPERTIES:\n:ID: note\n:END:\n#+title: Example note\n\n"
                "[[library:book]] " link))
      (gnosis-nodes-update-file file)
      (while (not (gnosis--link-audit-page gnosis-db audit)))
      (should (zerop (plist-get audit :count)))
      (should-not (gnosis--orphaned-links))
      (should-not (gnosis--node-links-missing-dest))
      (gnosis--insert-into 'thema-links `([,thema "missing"]))
      (cl-letf (((symbol-function 'y-or-n-p) #'always))
        (gnosis--links-maintain nil)
        (should (equal (gnosis-select 'dest 'thema-links nil t) '("library:book")))
        (gnosis--delete-stale-links (list (list thema "library:book")))
        (gnosis--links-maintain t))
      (let ((links (run-hook-with-args-until-success 'library-backlinks-functions "book")))
        (should (equal (plist-get links :nodes) '("note")))
        (should (equal (plist-get links :titles) '("Example note")))
        (should (equal (plist-get links :themata) (list thema)))))))

(ert-deftest gnosis-sources-cleanup-rechecks-item-after-confirmation ()
  "An item restored during confirmation must keep its backlink."
  (gnosis-test-sources--with-item
    (gnosis-add-thema-fields "basic" "Q" nil '("A") "[[library:book]]" nil 0 '("library:book"))
    (library--do "UPDATE items SET id = 'away'")
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _) (library--do "UPDATE items SET id = 'book'") t)))
      (should-error (gnosis-links-cleanup) :type 'user-error))
    (should (equal (gnosis-select 'dest 'thema-links nil t) '("library:book")))))

(ert-deftest gnosis-sources-inbox-to-review ()
  "Only approval and insertion keep the source.  Follow the committed ID."
  (gnosis-test-sources--with-item
    (let* ((prose "Read [[library:other::page=2][Background]] first.")
           (expected (concat prose "\n\n- Source: [[library:book::page=7][Example, p. 7]]"))
           (entry (list :kind "lecture" :source file :page 7 :agent "test" :reason "p.7"
                        :thema (list "NEW" "basic" "Question" '("") '("Answer") prose '("t"))))
           (other "[[library:book::page=2]]")
           (identify (symbol-function 'library-id))
           kept opened)
      (cl-letf (((symbol-function 'library--identify) #'ignore)
                ((symbol-function 'library-id)
                 (lambda (path) (push path kept) (funcall identify path)))
                ((symbol-function 'gnosis-lecture--pick-document)
                 (lambda (&rest _) (cons file 8)))
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _) (car (rassoc '(library "book" "page=7") choices))))
                ((symbol-function 'library-open)
                 (lambda (id fields then)
                   (setq opened (list id fields))
                   (run-at-time 0 nil then (current-buffer) nil))))
        (should (equal expected (nth 5 (gnosis-inbox--effective-thema entry))))
        (should-not kept)
        (let ((thema (car (gnosis-inbox-apply entry))))
          (should (equal expected (gnosis-get 'parathema 'extras `(= id ,thema))))
          (should (equal kept (list file)))
          (should (equal (sort (gnosis-select 'dest 'thema-links nil t) #'string<) '("library:book" "library:other")))
          (with-temp-buffer (gnosis-link-view--cleanup (gnosis-view-linked-node thema)))
          (should (equal opened '("book" "page=7"))))
        (setf (nth 5 (plist-get entry :thema)) other)
        (should (equal other (nth 5 (gnosis-inbox--effective-thema entry))))
        (with-temp-buffer
          (gnosis-lecture-insert-citation)
          (should (string-search "[[library:book::page=8]" (buffer-string))))
        (should (equal kept (list file file)))
        (should (string-search "[[gnosis-lecture:"
                               (gnosis-lecture--source-citation "/other.pdf" 7)))))))

(ert-deftest gnosis-sources-probe-exits ()
  "Report a probe error, and cancel only this probe on quit or stale review."
  (dolist (event '(failure quit stale))
    (let ((kill-hooks (copy-sequence kill-buffer-hook))
          (mode-hooks (copy-sequence change-major-mode-hook))
          pending cancelled checked)
      (cl-letf (((symbol-function 'library-open)
                 (lambda (_id _fields then) (setq pending then)))
                ((symbol-function 'library-open-cancel)
                 (lambda (then) (setq cancelled then)))
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (pcase event
                     ('quit (signal 'quit nil))
                     ('failure (funcall pending nil "Probe failed"))
                     ('stale (when checked (funcall pending nil "Too late")) (setq checked t))))))
        (let ((error (condition-case err
                         (gnosis-lecture-open-item "book" nil
                                                   (lambda () (when checked (user-error "Stale"))))
                       ((user-error quit) err))))
          (should (equal kill-hooks kill-buffer-hook))
          (should (equal mode-hooks change-major-mode-hook))
          (pcase event
            ('failure (should (string-search "Probe failed" (error-message-string error))))
            ('quit (should (eq (car error) 'quit)))
            ('stale (should (string-search "Stale" (error-message-string error)))))
          (unless (eq event 'failure) (should (and pending (eq pending cancelled)))))))))

(defun gnosis-test-sources--interrupt (event)
  "Retire the review during a probe, or interrupt its source with EVENT."
  (gnosis-test-sources--with-item
    (let* ((link "[[library:book::page=7]]")
           (thema (gnosis-test--add-basic-thema "Q" "A" nil link))
           (gnosis-review-buffer-name (generate-new-buffer-name " *review*"))
           (review (gnosis-review--setup-buffer (list thema)))
           (book (generate-new-buffer " *book*"))
           pending shown)
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer review)
            (cl-letf (((symbol-function 'library-open)
                       (lambda (_id _fields then)
                         (setq pending then)
                         (run-at-time 0 nil
                                      (lambda ()
                                        (pcase event
                                          ('kill (kill-buffer review))
                                          ('mode (with-current-buffer review (text-mode))))
                                        (when pending
                                          (setq shown t)
                                          (switch-to-buffer book)
                                          (funcall then book nil))))))
                      ((symbol-function 'library-open-cancel)
                       (lambda (then)
                         (when (eq then pending)
                           (setq pending nil)
                           (funcall then nil "Cancelled"))))
                      ((symbol-function 'recursive-edit)
                       (lambda () (if (eq event 'quit) (signal 'quit nil) (user-error "Stopped")))))
              (condition-case err (gnosis-review-action--view-link t thema nil)
                (user-error (unless (memq event '(kill mode)) (signal (car err) (cdr err)))))
              (if (memq event '(kill mode))
                  (should-not shown)
                (should shown)
                (should (eq (window-buffer) review))
                (should (one-window-p t)))))
        (when (buffer-live-p review) (kill-buffer review))
        (kill-buffer book)))))

(ert-deftest gnosis-sources-retired-review-cancels-probe ()
  "A worker reply must not visit a book after its review has retired."
  (dolist (event '(kill mode)) (gnosis-test-sources--interrupt event)))

(ert-deftest gnosis-sources-interruption-restores-review ()
  "An interrupted source view must not split the frame or strand the book."
  (dolist (event '(quit error)) (gnosis-test-sources--interrupt event)))

(ert-deftest gnosis-sources-card-link-opens-content-without-writes ()
  (require 'romacs-markdown-links)
  (gnosis-test-with-db
    (let ((default-directory gnosis-dir)
          (check (romacs-link-operation "card" :check))
          (open (romacs-link-operation "card" :open)))
      (with-temp-file "card" (insert "file"))
      (gnosis-add-thema-fields "basic" "Recall\n[[agent:s][the subject]]" nil '("Answer") "[[agent:session]]" nil 0 nil nil 12)
      (sqlite-execute gnosis-db "BEGIN")
      (unwind-protect
          (progn
            (sqlite-execute gnosis-db "UPDATE themata SET keimenon=' ' WHERE id=12")
            (should-not (gnosis-card-title "12"))
            (should (equal "card:12" (caar (gnosis-lecture-sources "[[card:12]]"))))
            (sqlite-execute gnosis-db "DELETE FROM themata WHERE id=12")
            (should (eq 'missing (funcall check "12"))))
        (sqlite-execute gnosis-db "ROLLBACK"))
      (should (equal "Recall the subject" (gnosis-card-title "12")))
      (should-not (gnosis-extract-id-links "[[card:012]] [[card:+12]]"))
      (let ((before (sqlite-select gnosis-db "SELECT total_changes()")))
        (should (eq 'found (funcall check "12")))
        (should (eq 'missing (funcall check "13")))
        (dolist (bad '("012" "+12" "13" "9223372036854775808"))
          (should-error (funcall open bad) :type 'user-error))
        (save-window-excursion
          (romacs-markdown-open-link "card:12")
          (should (and buffer-read-only (derived-mode-p 'org-mode)))
          (should (search-forward "Answer" nil t))
          (should (search-forward "agent:session" nil t))
          (should (equal (org-element-property :type (org-element-context)) "agent"))
          (kill-buffer))
        (should (equal before (sqlite-select gnosis-db "SELECT total_changes()"))))
      (let ((gnosis-db nil) (gnosis-dir (expand-file-name "absent" gnosis-dir)))
        (should-not (funcall check "12"))
        (should-error (funcall open "12") :type 'user-error)
        (should-not (file-exists-p gnosis-dir))
        (make-directory gnosis-dir)
        (let ((file (expand-file-name "gnosis.db" gnosis-dir)))
          (with-temp-file file)
          (should-error (funcall open "12") :type 'user-error)
          (should (zerop (file-attribute-size (file-attributes file)))))))))

(ert-deftest gnosis-sources-blank-session-title-falls-back-to-its-link ()
  (require 'romacs-agent-index)
  (let ((romacs-agent--sessions (make-hash-table :test #'equal)))
    (puthash "abc" (romacs-agent--make :id "abc" :title "  ") romacs-agent--sessions)
    (should (equal "agent:abc" (caar (gnosis-lecture-sources "[[agent:abc]]"))))))

(ert-deftest gnosis-sources-review-return-survives-late-reply ()
  (require 'romacs-agent-research-view)
  (require 'romacs-pane-header)
  (gnosis-test-with-db
    (let ((id (make-string 64 ?a)) (review (current-buffer)) done
          (romacs-pane-header-mode t)
          (romacs-agent-research-mode-hook (list (lambda () (setq-local romacs-pane-header 'float)))))
      (gnosis-add-thema-fields "basic" "Q" nil '("A") (concat "[[research:" id "]]") nil 0 nil nil 12)
      (cl-letf (((symbol-function 'romacs-agent-research-submit)
                 (lambda (_cwd _session _harness _request callback _project)
                   (setq done callback) #'ignore))
                ((symbol-function 'exit-recursive-edit) #'ignore))
        (save-window-excursion
          (switch-to-buffer review)
          (let ((view (car (gnosis-view-linked-node 12))))
            (unwind-protect
                (progn
                  (funcall done (list :project (make-string 64 ?b) :id id :kind "finding" :text "A") nil)
                  (let* ((key (romacs-key-hint-key #'gnosis-link-view--exit))
                         (hint (concat (romacs-key-hint-description key) " back")))
                    (save-window-excursion
                      (delete-other-windows)
                      (split-window-right 40)
                      (should (eq romacs-pane-header 'embed))
                      (should (string-search hint (romacs--pane-header-text))))
                    (call-interactively (key-binding key)))
                  (should (eq review (window-buffer)))
                  (with-current-buffer view
                    (should-not gnosis-link-view-mode)
                    (should (eq romacs-pane-header 'float))
                    (should-not romacs-pane-header-return)))
              (kill-buffer view))))))))

(ert-deftest gnosis-sources-typed-destinations ()
  "Org registration and a colliding node must not change citation identities."
  (gnosis-test-sources--with-item
    (let* ((hex (make-string 64 ?a))
           (text (concat "[[id:book]] [[library:book::page=1]] [[id:library:book]] "
                         "[[id:id:x]] [[id:Org:x]] [[id:" hex "]] [[id:a\\]b]] "
                         "[[gnosis-lecture:2:%2Ftmp%2Fx.pdf]] [[gnosis-model:r#t]] "
                         "[[file:f]] [[https://site]] "
                         "[[unknown:z]] [[gnosis-lecture:bad]] [[gnosis-model:#t]]"))
           (keys (list "book" "library:book" "id:library:book" "id:id:x" "Org:x"
                       hex "a]b" "gnosis-lecture:/tmp/x.pdf" "gnosis-model:r")))
      (dolist (registered '(nil t))
        (let ((org-link-parameters
               (if registered org-link-parameters
                 (seq-remove (lambda (p) (member (car p) '("gnosis-lecture" "gnosis-model" "library")))
                             org-link-parameters))))
          (org-link-make-regexps)
          (with-temp-buffer
            (org-mode)
            (insert ":PROPERTIES:\n:ID: root\n:SOURCE: " text "\n:END:\n"
                    (if registered "#+title: Registered\n" "#+title: Fuzzy\n")
                    "gnosis-model:resource <library:book> library:abc id:plain\n\n" text)
            (let* ((ast (org-element-parse-buffer))
                   (types (org-element-map ast 'link (lambda (p) (org-element-property :type p)))))
              (should (= (seq-count (lambda (type) (equal type "library")) types)
                         (if registered 3 0)))
              (should (equal (mapcar #'car (gnosis-org-collect-id-links ast))
                             (append keys '("plain") keys)))))
          (should (equal keys (gnosis-extract-id-links text)))))
      (gnosis-add-thema-fields "basic" text nil '("A") text nil 0
                               (gnosis--thema-expected-links text text))
      (let ((rows (gnosis-select 'dest 'thema-links nil t)))
        (should (equal (sort rows #'string<) (sort keys #'string<)))
        (should (equal (sort (delq nil (mapcar #'romacs-link-node-id rows)) #'string<)
                       (sort (list "book" "library:book" "id:x" "Org:x" hex "a]b") #'string<))))
      (should-not (text-properties-at 0 (car (gnosis-extract-id-links
                                              (propertize "[[id:book]]" 'face 'bold)))))
      (let ((case-fold-search nil))
        (should (equal (gnosis-extract-id-links "[[id:one  \n  two]] [[LiBrArY:book]] [[id:x][unfinished")
                       '("one two" "library:book")))))))

(ert-deftest gnosis-sources-upgrade-unchanged-notes-and-cards ()
  "Upgrade stored edges without reading notes or undoing orphan cleanup."
  (gnosis-test-sources--with-item
    (gnosis--insert-into 'nodes '(["old" "old.org.gpg" "Old" "1" nil "time" "hash"]
                                  ["mail:x" "x.org" "X" "1" nil nil nil]))
    (gnosis--insert-into 'journal '(["card:j" "day.org" "Day" "1" nil nil nil]))
    (gnosis--insert-into 'node-links '(["old" "book"] ["old" "library:book"]
                                       ["old" "mail:x"] ["old" "card:j"] ["mail:x" "book"]))
    (gnosis-add-thema-fields "basic" "[[id:gone]] [[gnosis-lecture:1:%2Fa.pdf]]" nil '("A")
                             "[[library:book]] [[gnosis-model:r#t]]"
                             nil 0 '("book" "mail:x" "card:j") nil 101)
    (gnosis-add-thema-fields "basic" "Q" nil '("A") "[[library:book::bad]]" nil 0 '("book") nil 102)
    (gnosis--db-set-version 13)
    (gnosis-db-init)
    (should (equal (sort (gnosis-select 'dest 'node-links nil t) #'string<)
                   '("id:card:j" "id:mail:x" "library:book" "library:book")))
    (should (equal (gnosis-get 'mtime 'nodes '(= id "old")) "time"))
    (should (equal (sort (gnosis-select 'dest 'thema-links '(= source 101) t) #'string<)
                   '("gnosis-lecture:/a.pdf" "gnosis-model:r" "id:card:j" "id:mail:x" "library:book")))
    (should-not (gnosis-select 'dest 'thema-links '(= source 102)))))

(ert-deftest gnosis-sources-upgrade-library-cards ()
  "Authored citations and old rows distinguish a lost catalog from cleanup."
  (dolist (catalog '(nil t))
    (gnosis-test-with-db
      (when catalog
        (library--do "INSERT INTO items(path,id,words,title,type) VALUES ('b','book','b','B','book')"))
      (gnosis--insert-into 'nodes '(["book" "note.org" "Note" "1" nil nil nil]))
      (gnosis-add-thema-fields "basic" "[[library:book::page=2]]" nil '("A")
                               "[[library:gone]]" nil 0 '("book" "gone") nil 101)
      (gnosis-add-thema-fields "basic" "Q" nil '("A") "[[library:gone]]" nil 0 nil nil 102)
      (gnosis-add-thema-fields "basic" "[[id:book]]" nil '("A") "[[library:book]]"
                               nil 0 '("book") nil 103)
      (gnosis--db-set-version 13)
      (gnosis-db-init)
      (should-not (gnosis--stale-links))
      (should (equal (gnosis-sqlite-select gnosis-db "SELECT * FROM thema_links ORDER BY source,dest")
                     (append '((101 "library:book") (101 "library:gone"))
                             (unless catalog '((102 "library:gone")))
                             '((103 "book") (103 "library:book")))))
      (let ((missing (gnosis--missing-links)))
        (should (equal missing (when catalog '((102 "library:gone")))))
        (should-not (gnosis-links--insertable missing (make-hash-table :test #'equal))))
      (should (eq catalog (file-exists-p library-database))))))

(ert-deftest gnosis-sources-upgrade-colliding-destinations ()
  "Escape old note keys before shorter IDs take their place, in the supplied DB."
  (gnosis-test-sources--with-item
    (library--do "INSERT INTO items(path,id,words,title,type) VALUES ('x','same','x','X','book')")
    (gnosis--insert-into 'nodes '(["library:book" "a.org" "A" "1" nil nil nil]
                                  ["mail:x" "b.org" "B" "1" nil nil nil]
                                  ["same" "c.org" "C" "1" nil nil nil]))
    (gnosis--insert-into 'journal '(["id:mail:x" "day.org" "D" "1" nil nil nil]))
    (gnosis--insert-into 'node-links '(["same" "library:book"] ["same" "book"] ["same" "same"]
                                       ["same" "mail:x"] ["same" "id:mail:x"]))
    (gnosis-add-thema-fields "basic" "[[id:library:book]]" nil '("A") "[[library:book::bad]]"
                             nil 0 '("book" "library:book") nil 101)
    (gnosis--db-set-version 13)
    (let ((db gnosis-db) (gnosis-db (sqlite-open)))
      (unwind-protect (gnosis-sqlite-with-transaction db (gnosis-links-upgrade db))
        (sqlite-close gnosis-db)))
    (should (= (gnosis--db-version) 14))
    (should (equal (gnosis-select 'dest 'thema-links nil t) '("id:library:book")))
    (should (equal (sort (gnosis-select 'dest 'node-links nil t) #'string<)
                   '("id:id:mail:x" "id:library:book" "id:mail:x" "library:book" "same")))))

(ert-deftest gnosis-sources-cleanup-noncanonical-id ()
  "An obsolete key must not veto cleanup just because the note exists."
  (gnosis-test-with-db
    (let ((gnosis-nodes-dir gnosis-dir))
      (with-temp-file (expand-file-name "plain.org" gnosis-dir)
        (insert ":PROPERTIES:\n:ID: plain\n:END:\n#+title: Plain\n"))
      (gnosis-add-thema-fields "basic" "Q" nil '("A") "[[id:plain]]" nil 0 '("id:plain" "plain"))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (gnosis-links-cleanup))
      (should (equal (gnosis-select 'dest 'thema-links nil t) '("plain"))))))

(ert-deftest gnosis-sources-note-key-sql ()
  "SQL on printed IDs must agree with the Lisp indexer."
  (gnosis-test-with-db
    (let ((sql (concat "SELECT " (gnosis-links-node-key-sql "id") " FROM (SELECT ? AS id)")))
      (dolist (id '("plain" "a:b" ":x" "library:" "Library:x" "ID:id:x" "MAIL:α"
                    "gnosis-model:r#t" "card:a\"b" "a\\b:c" "agent:π" "research:"))
        (should (equal (caar (gnosis-sqlite-select gnosis-db sql (list id)))
                       (romacs-link-key "id" id)))))))

(ert-deftest gnosis-sources-prefixed-note-readers ()
  "A parent heading, its child and one card agree across note and study readers."
  (require 'gnosis-agent-content)
  (require 'gnosis-agent)
  (require 'romacs-agent-gnosis)
  (gnosis-test-with-db
    (let ((gnosis-nodes-dir gnosis-dir)
          (file (expand-file-name "notes.org" gnosis-dir)))
      (with-temp-file file
        (insert ":PROPERTIES:\n:ID: root\n:END:\n#+title: Notes\n"
                "* Parent\n:PROPERTIES:\n:ID: mail:m\n:END:\n"
                "** Child\n:PROPERTIES:\n:ID: child\n:END:\n"))
      (gnosis-nodes-update-file file)
      (should (equal (gnosis-select 'dest 'node-links '(= source "child") t) '("id:mail:m")))
      (should (= 1 (caddar (gnosis-nodes-get-nodes-data '("mail:m")))))
      (gnosis-test-sources--visit-parent file)
      (gnosis-add-thema-fields "basic" "See Parent" nil '("A") "" nil 0 nil nil 101)
      (cl-letf (((symbol-function 'y-or-n-p) #'always))
        (gnosis-bulk-link-themata '(101) "Parent" "mail:m"))
      (should (equal (gnosis-select 'dest 'thema-links nil t) '("id:mail:m")))
      (should (equal (gnosis-study--topic-linked-ids '("mail:m")) '(101)))
      (should (equal (gnosis-agent-content--unlink (gnosis-get 'keimenon 'themata '(= id 101))
                                                   '("id:mail:m")) "See Parent"))
      (let ((row (seq-find (lambda (n) (equal (plist-get n :id) "id:mail:m"))
                           (gnosis-agent-notes--nodes "notes.org"))))
        (should (equal (plist-get row :cards) 1)))
      (cl-letf (((symbol-function 'gnosis-agent--schedule) #'ignore))
        (let* ((args (romacs-mcp--object "topic-ids" ["id:mail:m"] "limit" 1))
               (result (romacs-agent-gnosis--study "start_practice" args)))
          (should (equal (plist-get result :links) ["card:101"]))
          (should (equal (plist-get (plist-get result :selection) :topic-ids) ["id:mail:m"]))))
      (delete-file file)
      (should (equal (gnosis-exam-subtree-nodes gnosis-db '("mail:m")) '("child" "mail:m"))))))

(defun gnosis-test-sources--visit-parent (file)
  "Follow the only backlink under the parent in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (org-mode)
    (search-forward "* Parent")
    (let ((gnosis-nodes-completing-read-func (lambda (_ choices) (car choices))))
      (cl-letf (((symbol-function 'gnosis-nodes-find) (lambda (_title _file id) id)))
        (should (equal (gnosis-nodes-visit-backlinks) "child"))))))

(ert-deftest gnosis-sources-upgrade-rolls-back-on-quit ()
  (gnosis-test-with-db
    (gnosis--insert-into 'nodes '(["agent:x" "a.org" "A" "1" nil nil nil]))
    (gnosis--insert-into 'node-links '(["agent:x" "agent:x"] ["agent:x" "book"]))
    (gnosis--db-set-version 13)
    (with-temp-file library-database (insert "corrupt"))
    (let ((message (error-message-string (should-error (gnosis-db-init)))))
      (should (string-search "Library" message))
      (should (string-search library-database message)))
    (should (= (gnosis--db-version) 13))
    (delete-file library-database)
    (let ((set-version (symbol-function 'gnosis--db-set-version)))
      (cl-letf (((symbol-function 'gnosis--db-set-version)
                 (lambda (version) (funcall set-version version) (signal 'quit nil))))
        (should (condition-case nil (progn (gnosis-db-init) nil) (quit t)))))
    (should (= (gnosis--db-version) 13))
    (should (equal (sort (gnosis-select 'dest 'node-links nil t) #'string<) '("agent:x" "book")))
    (gnosis-db-init)
    (should (equal (sort (gnosis-select 'dest 'node-links nil t) #'string<) '("book" "id:agent:x")))
    (should-not (library-link-check "book"))
    (should-not (file-exists-p library-database))))

(ert-deftest gnosis-sources-org-title-without-description ()
  (require 'ox-html)
  (gnosis-test-sources--with-item
    (should (string-match-p "Example</p>" (org-export-string-as "[[library:book]]" 'html t)))
    (should (string-match-p "My text</p>" (org-export-string-as "[[library:book][My text]]" 'html t)))
    (should (equal (funcall (org-link-get-parameter "library" :insert-description)
                            "library:book" "") "Example"))))

(ert-deftest gnosis-sources-distinguish-note-book-and-journal ()
  (gnosis-test-sources--with-item
    (let ((gnosis-nodes-dir gnosis-dir)
          (note (expand-file-name "root.org" gnosis-dir))
          (id "library:book"))
      (gnosis--insert-into 'nodes '(["library:book" "note.org" "Note" "1" nil nil nil]
                                    ["a" "a.org" "A" "1" nil nil nil]
                                    ["b" "b.org" "B" "1" nil nil nil]))
      (gnosis--insert-into 'journal '(["day" "day.org" "Day" "1" nil nil nil]))
      (gnosis--insert-into 'node-links '(["a" "day"] ["b" "library:book"] ["a" "library:book"]))
      (with-temp-file note
        (insert ":PROPERTIES:\n:ID: root\n:END:\n#+title: Test\n[[id:library:book]]"))
      (gnosis-nodes-update-file note)
      (cl-loop for key in '("id:library:book" "library:book" "day" "library:book") for i from 101 do
               (gnosis-add-thema-fields "basic" "Q" nil '("A") "" nil 0 (list key) nil i))
      (cl-letf (((symbol-function 'gnosis-dashboard-nodes--show-results)
                 (lambda (ids &rest _) ids)))
        (should (equal (gnosis-dashboard-nodes-show-isolated) '("b"))))
      (should (equal (gnosis-dashboard-get-backlink-ids id) '("root")))
      (should (equal (gnosis-dashboard-get-themata-links id) '(101)))
      (should (equal (sort (gnosis-collect-nodes-at-depth id 0 1) #'string<) (list id "root")))
      (dotimes (i 2)
        (when (= i 1) (delete-file note))
        (should (equal (mapcar #'car (gnosis-exam-scope-rows nil gnosis-db '("root"))) '(101))))
      (should (equal (mapcar #'cadr (gnosis-weak--rows (list id))) '(101)))
      (should (equal (sort (mapcar #'cadr (gnosis-weak--rows)) #'<) '(101 103)))
      (should (equal (gnosis-sqlite-select
                      gnosis-db (concat "SELECT id,links,backlinks,themata FROM "
                                        gnosis-dashboard-nodes--from " ORDER BY id"))
                     '(("a" 1 0 0) ("b" 0 0 0) ("library:book" 0 1 1) ("root" 1 0 0)))))))

(ert-deftest gnosis-sources-shared-model-is-not-a-topic ()
  "A common non-node source never joins two notes or brings its card into an exam."
  (gnosis-test-with-db
    (let* ((gnosis-nodes-dir gnosis-dir)
           (note (expand-file-name "a.org" gnosis-dir))
           (keys (list "gnosis-model:r" "agent:session" "card:12"
                       (concat "mail:x~" (make-string 32 ?a)) (concat "research:" (make-string 64 ?a))))
           (text (mapconcat (lambda (key) (concat "[[" key "]]")) keys " "))
           (card (gnosis-add-thema-fields "basic" "Q" nil '("A") text
                                          nil 0 (gnosis-extract-id-links text))))
      (dolist (id '("a" "b"))
        (let ((path (expand-file-name (concat id ".org") gnosis-dir)))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: " id "\n:END:\n#+title: Test\n" text))
          (gnosis-nodes-update-file path)))
      (dolist (key keys)
        (should (equal (sort (gnosis-select 'source 'node-links `(= dest ,key) t) #'string<)
                       '("a" "b")))
        (should (equal (gnosis-select 'source 'thema-links `(= dest ,key) t) (list card))))
      (should (equal (gnosis-collect-nodes-at-depth "a" 2 2) '("a")))
      (should-not (gnosis-study-topic-ids '("a") nil 2 2))
      (should-not (gnosis-weak--rows))
      (should-not (gnosis-topic-mastery-nodes))
      (should-not (gnosis-dashboard-get-forward-link-ids "a"))
      (gnosis-exam-save "Test" 20261120 '(nil) 0.95 gnosis-db '("a"))
      (dotimes (i 2)
        (when (= i 1) (delete-file note))
        (should (equal (gnosis-exam-subtree-nodes gnosis-db '("a")) '("a")))
        (should-not (gnosis-exam-scope-rows nil gnosis-db '("a")))
        (should-not (gnosis-exam-review-retention gnosis-db card 20261105 0.9 10.0))))))

(ert-deftest gnosis-sources-unknown-survives-and-returns ()
  "Unknown is neither a broken destination nor a reason to suppress sync."
  (gnosis-test-sources--with-item
    (let* ((gnosis-nodes-dir gnosis-dir)
           (text "[[gnosis-model:r#x]] [[library:book]] [[id:gone]]")
           (card (gnosis-add-thema-fields "basic" "Q" nil '("A") text nil 0
                                          (gnosis-extract-id-links text)))
           (note (expand-file-name "a.org" gnosis-dir))
           (audit (gnosis--link-audit-new)))
      (with-temp-file note (insert ":PROPERTIES:\n:ID: mail:a\n:END:\n#+title: A\n" text))
      (gnosis-nodes-update-file note)
      (should (equal (gnosis--orphaned-links) (list (list card "gone"))))
      (should (equal (gnosis--node-links-missing-dest) '(("mail:a" "gone"))))
      (let ((row (aref (plist-get (gnosis-agent-notes-sync '("a.org")) :notes) 0)))
        (should (equal (plist-get (aref (plist-get row :nodes) 0) :id) "id:mail:a"))
        (should (equal (plist-get row :broken-links) [(:source "id:mail:a" :dest "gone")])))
      (while (not (gnosis--link-audit-page gnosis-db audit)))
      (should (= (plist-get audit :count) 2))
      (cl-letf (((symbol-function 'y-or-n-p) #'always))
        (gnosis-links-cleanup)
        (should (member "gnosis-model:r" (gnosis-select 'dest 'thema-links nil t)))
        (gnosis--delete 'thema-links '(= dest "gnosis-model:r"))
        (gnosis-links-sync)
        (should (equal (sort (gnosis-select 'dest 'thema-links nil t) #'string<)
                       '("gnosis-model:r" "library:book")))))))

(ert-deftest gnosis-sources-study-heading-without-org-id-index ()
  "Follow a study ID into the right note heading and its catalogued document."
  (gnosis-test-sources--with-item
    (let* ((gnosis-nodes-dir gnosis-dir)
           (org-id-locations (make-hash-table :test #'equal))
           (note (expand-file-name "lecture.org" gnosis-dir)))
      (with-temp-file file (insert "%PDF-1.4\n"))
      (with-temp-file note
        (insert ":PROPERTIES:\n:ID: root\n:END:\n#+title: Book\n* Source\n:PROPERTIES:\n:ID: lesson\n:END:\n[[library:book::page=0]] [[library:book::page=2]]\n"))
      (gnosis-nodes-update-file note)
      (unwind-protect
          (should (equal (documents-study-link-file "id:lesson") file))
        (when-let* ((buffer (find-buffer-visiting note))) (kill-buffer buffer)))
      (with-temp-buffer
        (insert "[[library:book::page=0]] [[library:book::page=bad]]")
        (goto-char (point-min))
        (should (string-match-p "page=0" (error-message-string
                                          (should-error (documents-study--linked-document (point-max))
                                                        :type 'user-error))))))))

(provide 'gnosis-test-sources)
;;; gnosis-test-sources.el ends here
