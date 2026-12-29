;;; gnosis-test-sources.el --- Shared Library citations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;;; Code:

(require 'ert)
(require 'gnosis-test-helpers)
(require 'gnosis-lecture)
(require 'gnosis-inbox)
(require 'gnosis-nodes)
(require 'gnosis-review)
(require 'gnosis-study)
(require 'gnosis-agent-notes)
(require 'gnosis-dashboard-nodes)
(require 'gnosis-exam)
(require 'gnosis-weak)
(require 'romacs-markdown-links)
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
      (let ((romacs-link-types (copy-tree romacs-link-types)))
        (romacs-markdown-register-link-handler "org" #'ignore)
        (let ((rows (gnosis-select 'dest 'thema-links nil t)))
          (should (equal (sort rows #'string<) (sort keys #'string<)))
          (should (equal (sort (delq nil (mapcar #'romacs-link-node-id rows)) #'string<)
                         (sort (list "book" "library:book" "id:x" "Org:x" hex "a]b") #'string<))))))))

(ert-deftest gnosis-sources-upgrade-unchanged-notes-and-cards ()
  "A version 13 collection has bare Library edges and unchanged file hashes."
  (gnosis-test-sources--with-item
    (let* ((gnosis-nodes-dir gnosis-dir)
           (note (expand-file-name "old.org" gnosis-dir))
           (text "[[library:book]] [[id:book]] [[gnosis-model:r?target=v]]")
           (keys '("book" "gnosis-model:r" "library:book")))
      (with-temp-file note (insert ":PROPERTIES:\n:ID: old\n:END:\n#+title: Old\n" text))
      (gnosis-nodes-update-file note)
      (gnosis--delete 'node-links '(= source "old"))
      (gnosis--insert-into 'node-links '(["old" "book"]))
      (gnosis-add-thema-fields "basic" "Q" nil '("A") text nil 0 '("book"))
      (gnosis--db-set-version 13)
      (gnosis-db-init)
      (should (equal (plist-get (gnosis-nodes--refresh) :indexed) '("old.org")))
      (dolist (table '(thema-links node-links))
        (should (equal (sort (gnosis-select 'dest table nil t) #'string<) keys)))
      (gnosis-db-init)
      (should-not (plist-get (gnosis-nodes--refresh) :indexed)))))

(ert-deftest gnosis-sources-shared-model-is-not-a-topic ()
  "A common model never joins two notes or brings its card into an exam."
  (gnosis-test-with-db
    (let* ((gnosis-nodes-dir gnosis-dir)
           (note (expand-file-name "a.org" gnosis-dir))
           (model "gnosis-model:r")
           (card (gnosis-add-thema-fields "basic" "Q" nil '("A") "[[gnosis-model:r#x]]"
                                          nil 0 (list model))))
      (dolist (id '("a" "b"))
        (let ((path (expand-file-name (concat id ".org") gnosis-dir)))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: " id "\n:END:\n#+title: Test\n[[gnosis-model:r#x]]"))
          (gnosis-nodes-update-file path)))
      (should (equal (sort (gnosis-select 'source 'node-links `(= dest ,model) t) #'string<)
                     '("a" "b")))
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
      (with-temp-file note (insert ":PROPERTIES:\n:ID: a\n:END:\n#+title: A\n" text))
      (gnosis-nodes-update-file note)
      (should (equal (gnosis--orphaned-links) (list (list card "gone"))))
      (should (equal (gnosis--node-links-missing-dest) '(("a" "gone"))))
      (let ((report (gnosis-agent-notes-sync '("a.org"))))
        (should (equal (plist-get (aref (plist-get report :notes) 0) :broken-links)
                       [(:source "a" :dest "gone")])))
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
        (insert ":PROPERTIES:\n:ID: root\n:END:\n#+title: Book\n* Source\n:PROPERTIES:\n:ID: lesson\n:END:\n[[library:book::page=2]]\n"))
      (gnosis-nodes-update-file note)
      (unwind-protect
          (should (equal (documents-study-link-file "id:lesson") file))
        (when-let* ((buffer (find-buffer-visiting note))) (kill-buffer buffer))))))

(provide 'gnosis-test-sources)
;;; gnosis-test-sources.el ends here
