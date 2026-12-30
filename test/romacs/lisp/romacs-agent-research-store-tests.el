;;; romacs-agent-research-store-tests.el --- Research journal recovery  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'romacs-agent-test-state)
(require 'ert)
(require 'ert-x)
(require 'romacs-agent-research-store)

(defconst romacs-agent-research-store-tests--finding
  '(:op "record" :kind "finding" :text "Α\r\n🌱" :evidence "revision 1, trial 2"))

(defun romacs-agent-research-store-tests--write (root request &optional harness cwd)
  (romacs-agent-research-store root (or cwd root) (if harness "second" "first")
                               (or harness "codex") request #'ignore))

(defun romacs-agent-research-store-tests--rows (root)
  (romacs-agent-research-store
   root root "human" "human" '(:op "search" :query "")
   (lambda (db _request)
     (sqlite-select db "SELECT id,kind,text,evidence,session,harness,time,supersedes
                         FROM entries ORDER BY seq"))))

(defun romacs-agent-research-store-tests--directory (root &optional cwd)
  (romacs-agent-research-project-directory root (romacs-agent-research-store--project (or cwd root))))

(ert-deftest romacs-agent-research-link-recovers-without-repair ()
  (require 'romacs-agent-research-search)
  (ert-with-temp-directory root :suffix "-links"
    (let* ((body romacs-agent-research-store-tests--finding)
           (first (plist-get (romacs-agent-research-store-tests--write root body) :id))
           (dir (romacs-agent-research-store-tests--directory root))
           (index (expand-file-name "index.sqlite" dir))
           (second (plist-get (romacs-agent-research-store-tests--write
                               root (append body (list :supersedes first))) :id))
           (db (sqlite-open index)))
      (let* ((file (romacs-agent-research-store--file dir 2))
             (bytes (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (with-temp-file file (insert "corrupt"))
        (should-error (romacs-agent-research-store-find root second nil) :type 'user-error)
        (with-temp-file file (insert bytes)))
      (sqlite-execute db "DELETE FROM entries WHERE seq=2")
      (sqlite-close db)
      (set-file-modes dir #o750)
      (cl-flet ((lookup (id &optional project)
                  (romacs-agent-research-run root nil "human" "human" (list :op "lookup" :id id) project)))
        (let ((absent (expand-file-name "fresh/profile/research" root)))
          (should (equal "Unknown research ID"
                         (error-message-string (should-error (romacs-agent-research-store-find absent first nil)))))
          (should-not (file-exists-p absent)))
        (let ((project (plist-get (lookup first) :project)))
          (should-error (lookup second (make-string 64 ?0)) :type 'user-error)
          (should (equal project (file-name-nondirectory dir)))
          (should (equal second (plist-get (lookup first) :supersededBy)))
          (should (equal second (plist-get (lookup second project) :id)))
          (setq db (sqlite-open index t))
          (should (equal '((1)) (sqlite-select db "SELECT count(*) FROM entries")))
          (sqlite-close db)
          (delete-file index)
          (should (equal second (plist-get (lookup second) :id)))
          (should-not (file-exists-p index))
          (should (= #o750 (file-modes dir)))
          (let ((miss (should-error (lookup (make-string 64 ?0)) :type 'user-error)))
            (with-temp-file (expand-file-name "000000000002.org" dir) (insert "corrupt"))
            (should-not (equal miss (should-error (lookup (make-string 64 ?0)) :type 'user-error)))
            (should-error (lookup second) :type 'user-error)))))))

(ert-deftest romacs-agent-research-store-org-roundtrip ()
  "Org syntax in every free field stays data, including after index loss."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((body "* note\r\n:END:\n** Evidence\n#+end_example\n: %0D\n\n")
           (proof "α\0β\n#+begin_src sh\nLocal Variables:\neval: nil\nEnd:\n")
           (author "same\t\177\u0085\u009f\n:END:\r\n* forged")
           (request (list :op "record" :kind "finding" :text body :evidence proof
                          :requestId "A-z_0.:"))
           (result (romacs-agent-research-store root root author "codex" request #'ignore))
           (directory (romacs-agent-research-store-tests--directory root))
           (file (expand-file-name "000000000001.org" directory)))
      (with-temp-buffer
        (insert-file-contents file)
        (should (looking-at "#[+]TITLE: finding note$"))
        (should (search-forward (concat ":ID: " (plist-get result :id) "\n") nil t))
        (should-not (re-search-forward "^\\(?:\\* note\\|\\* forged\\|#[+]\\)\\|Local Variables:" nil t))
        (should-not (re-search-forward "[\r\t\177\u0085\u009f]" nil t)))
      (delete-file (expand-file-name "index.sqlite" directory))
      (should (equal result (romacs-agent-research-store-tests--write root request "agy")))
      (let ((rows (romacs-agent-research-store-tests--rows root)))
        (should (= (length rows) 1))
        (should (equal (seq-subseq (car rows) 2 6) (list body proof author "codex")))))))

(ert-deftest romacs-agent-research-store-request-identity ()
  "Each omission is fresh.  A caller key binds exactly one payload."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((body romacs-agent-research-store-tests--finding)
           (request (append body (list :requestId (make-string 128 ?a))))
           (one (romacs-agent-research-store-tests--write root body))
           (two (romacs-agent-research-store-tests--write root body)))
      (should-not (equal one two))
      (let ((keyed (romacs-agent-research-store-tests--write root request)))
        (should-not (member keyed (list one two)))
        (should (equal keyed (romacs-agent-research-store-tests--write root request "claude"))))
      (dolist (change (list '(:text "other") '(:evidence "other") '(:kind "failure")
                            (list :supersedes (plist-get one :id))))
        (should-error (romacs-agent-research-store-tests--write
                       root (plist-put (copy-sequence request) (car change) (cadr change)) "agy")
                      :type 'user-error))
      (delete-file (expand-file-name "index.sqlite" (romacs-agent-research-store-tests--directory root)))
      (let ((rows (romacs-agent-research-store-tests--rows root)))
        (should (= (length rows) 3))
        (should (equal (mapcar #'car (take 2 rows)) (list (plist-get one :id) (plist-get two :id))))))))

(ert-deftest romacs-agent-research-store-retry-after-correction-and-restore ()
  "A retry retains its first author, even when the record is now history."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((request (append romacs-agent-research-store-tests--finding '(:requestId "r1")))
           (initial (romacs-agent-research-store-tests--write root request))
           (id (plist-get initial :id))
           (fix (list :op "record" :kind "failure" :text "changed" :evidence "trial 3"
                      :supersedes id :requestId "r2"))
           (result (romacs-agent-research-store-tests--write root fix "claude"))
           (rows (romacs-agent-research-store-tests--rows root))
           (directory (romacs-agent-research-store-tests--directory root)))
      (should (equal (car rows) (list id "finding" "Α\r\n🌱" "revision 1, trial 2"
                                      "first" "codex" (nth 6 (car rows)) nil)))
      (should (equal (nth 7 (cadr rows)) id))
      (should (equal (romacs-agent-research-store-tests--write root request "agy")
                     (list :id id :supersededBy (plist-get result :id))))
      (should-error (romacs-agent-research-store-tests--write
                     root (plist-put (copy-sequence fix) :requestId "r3") "agy") :type 'user-error)
      (should (= (length (directory-files directory nil "org$")) 2))
      (delete-file (expand-file-name "index.sqlite" directory))
      (should (equal (romacs-agent-research-store-tests--write root fix "agy") result))
      (should (equal (romacs-agent-research-store-tests--rows root) rows)))))

(ert-deftest romacs-agent-research-store-busy-and-uncommitted-tail ()
  "A busy correction publishes nothing.  A published tail survives a lost commit."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((request (append romacs-agent-research-store-tests--finding '(:requestId "r1")))
           (next (list :op "record" :kind "decision" :text "yes" :evidence "trial" :requestId "r2"))
           (first (romacs-agent-research-store-tests--write root request))
           (correction (append romacs-agent-research-store-tests--finding
                               (list :supersedes (plist-get first :id))))
           (directory (romacs-agent-research-store-tests--directory root))
           (db (sqlite-open (expand-file-name "index.sqlite" directory))))
      (unwind-protect
          (progn
            (dolist (begin '("BEGIN IMMEDIATE" "BEGIN"))
              (sqlite-execute db begin)
              (should (sqlite-select db "SELECT id FROM entries"))
              (should-error (romacs-agent-research-store-tests--write root correction) :type 'user-error)
              (sqlite-execute db "ROLLBACK")
              (should (= (length (directory-files directory nil "org$")) 1))
              (should (equal (romacs-agent-research-store-tests--write root request) first)))
            (let ((result (romacs-agent-research-store-tests--write root next "agy")))
              (should-not (equal first result))
              (sqlite-execute db "DELETE FROM entries WHERE seq=2")
              (should (equal (romacs-agent-research-store-tests--write root next "claude") result))
              (should (equal (sqlite-select db "SELECT session,harness FROM entries WHERE seq=2")
                             '(("second" "agy"))))))
        (sqlite-close db)))))

(ert-deftest romacs-agent-research-store-project-identity ()
  "Subdirectories and linked worktrees agree, unrelated projects cannot correct."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((main (expand-file-name "main" root))
           (tree (expand-file-name "linked" root))
           (admin (expand-file-name ".git/worktrees/wt" main))
           (sub (expand-file-name "sub" tree))
           (request (append romacs-agent-research-store-tests--finding '(:requestId "r1"))))
      (make-directory admin t)
      (make-directory sub t)
      (write-region "../..\n" nil (expand-file-name "commondir" admin))
      (write-region (format "gitdir: %s\n" admin) nil (expand-file-name ".git" tree))
      (let ((original (romacs-agent-research-store-tests--write root request "agy" main)))
        (should (equal original (romacs-agent-research-store-tests--write root request "claude" sub)))
        (should-not (equal original (romacs-agent-research-store-tests--write root request)))
        (let ((fix (append romacs-agent-research-store-tests--finding
                           (list :supersedes (plist-get original :id)))))
          (should-error (romacs-agent-research-store-tests--write root fix) :type 'user-error))
        ;; Restoring the wrong project's cache must not expose its rows.
        (copy-file (expand-file-name "index.sqlite"
                                    (romacs-agent-research-store-tests--directory root main))
                   (expand-file-name "index.sqlite" (romacs-agent-research-store-tests--directory root)) t)
        (should-error (romacs-agent-research-store-tests--rows root) :type 'user-error))
      (dolist (cwd (list (expand-file-name "gone" root) "/ssh:away:/tmp" "relative"))
        (should-error (romacs-agent-research-store-tests--write root request "agy" cwd) :type 'user-error)))))

(ert-deftest romacs-agent-research-store-invalid-records-block-recovery ()
  "A restore never skips a hole or accepts an edited body under the old ID."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((request romacs-agent-research-store-tests--finding)
           (directory (romacs-agent-research-store-tests--directory root))
           (first (expand-file-name "000000000001.org" directory)))
      (make-directory directory)
      (let ((legacy (expand-file-name "000000000001.json" directory)))
        (with-temp-file legacy (insert "{}"))
        (should-error (romacs-agent-research-store-tests--write root request) :type 'user-error)
        (should-not (file-exists-p first))
        (delete-file legacy))
      (romacs-agent-research-store-tests--write root request)
      (romacs-agent-research-store-tests--write root (plist-put (copy-sequence request) :text "next"))
      (delete-file (expand-file-name "index.sqlite" directory))
      (let ((record (with-temp-buffer (insert-file-contents first) (buffer-string))))
        (should (string-search (concat ":PROJECT: " (file-name-nondirectory directory) "\n") record))
        (delete-file first)
        (should-error (romacs-agent-research-store-tests--rows root) :type 'user-error)
        (with-temp-file first (insert (string-replace "trial 2" "edited" record)))
        (should-error (romacs-agent-research-store-tests--write root request) :type 'user-error)))))

(ert-deftest romacs-agent-research-store-unavailable ()
  "A regular file instead of the storage directory must give a bounded refusal."
  (ert-with-temp-file file :suffix "-research"
    (should-error (romacs-agent-research-store-tests--write
                   file romacs-agent-research-store-tests--finding nil (file-name-directory file))
                  :type 'user-error)))

(ert-deftest romacs-agent-research-store-record-validation ()
  "Validate UTF-8 bytes and request fields even without MCP."
  (ert-with-temp-directory root :suffix "-research"
    (let ((request romacs-agent-research-store-tests--finding))
      (dolist (change (list '(:kind "note") '(:evidence "\r \n\t") '(:text 42)
                            '(:text "\u2003") '(:evidence "\u00a0\u2028\u3000")
                            (list :text (make-string 8193 ?α)) (list :text (unibyte-string 255))
                            '(:supersedes nil) (list :supersedes (make-string 64 ?A))
                            '(:session "forged") '(:requestId nil) '(:requestId "")
                            '(:requestId 3) '(:requestId "/1") '(:requestId "α")
                            '(:requestId "x\n") (list :requestId (make-string 129 ?a))))
        (should-error (romacs-agent-research-store-tests--write
                       root (plist-put (copy-sequence request) (car change) (cadr change))) :type 'user-error))
      (should-error (romacs-agent-research-store-tests--write root request (make-string 65 ?α)) :type 'user-error)
      (should-not (romacs-agent-research-store-tests--rows root))
      (should (plist-get (romacs-agent-research-store-tests--write
                          root (plist-put (copy-sequence request) :text (make-string 8192 ?α))) :id)))))

(provide 'romacs-agent-research-store-tests)
;;; romacs-agent-research-store-tests.el ends here
