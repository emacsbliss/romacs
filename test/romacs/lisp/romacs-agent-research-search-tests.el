;;; romacs-agent-research-search-tests.el --- Research pages  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'romacs-agent-test-state)
(require 'ert)
(require 'seq)
(require 'romacs-agent-research-search)

(defun romacs-agent-research-search-test--run (dir request &optional harness)
  (romacs-agent-research-run (expand-file-name "research" dir) dir "test-session"
                             (or harness "codex") request))

(defun romacs-agent-research-search-test--save (dir text evidence &optional old harness)
  (plist-get
   (romacs-agent-research-search-test--run
    dir (append (list :op "record" :kind "finding" :text text :evidence evidence)
                (when old (list :supersedes old)))
    harness)
   :id))

(ert-deftest romacs-agent-research-search-literal-and-history ()
  (let ((dir (make-temp-file "research-" t)))
    (unwind-protect
        (let* ((needle "ΦΩΣ_%[x].*?+\\'🚀")
               (search (list :op "search" :query "φως_%[x].*?+\\'🚀"))
               (old (romacs-agent-research-search-test--save dir needle "v1" nil "agy"))
               (new (romacs-agent-research-search-test--save
                     dir "v2" (concat (make-string 500 ?a) needle) old "claude")))
          (romacs-agent-research-search-test--save dir "ΦΩΣab[x].*?+\\'🚀" "v3")
          (let ((items (plist-get (romacs-agent-research-search-test--run dir search) :items)))
            (should (vectorp items))
            (should (= (length items) 1))
            (should (equal (plist-get (aref items 0) :id) new))
            (should-not (plist-member (aref items 0) :matchedId))
            (should (string-search needle (plist-get (aref items 0) :excerpt))))
          (let* ((history (append search '(:history t)))
                 (items (plist-get (romacs-agent-research-search-test--run dir history) :items)))
            (should (= (length items) 2))
            (should (equal (aref items 1)
                           (list :id old :link (concat "research:" old) :kind "finding" :excerpt needle :supersededBy new))))
          (should-error (romacs-agent-research-search-test--run
                         dir (append search (list :cursor old))) :type 'user-error)
          (let ((page (romacs-agent-research-search-test--run dir (list :op "read" :id old))))
            (should (equal (plist-get page :supersededBy) new))
            (should (equal (plist-get page :harness) "agy"))))
      (delete-directory dir t))))

(ert-deftest romacs-agent-research-search-corrected-backlink ()
  (let ((dir (make-temp-file "research-" t)))
    (unwind-protect
        (let* ((target (romacs-agent-research-search-test--save dir "target" "v0"))
               (link (format "[[id:%s]]" target))
               (search (list :op "search" :query link))
               (old (romacs-agent-research-search-test--save dir "Cold run" (upcase link)))
               (middle (romacs-agent-research-search-test--save dir "Warm run" "v2" old))
               (new (romacs-agent-research-search-test--save dir "Invalid method" "v3" middle))
               (current (list :id new :link (concat "research:" new) :kind "finding" :excerpt "Invalid method")))
          (should (equal (romacs-agent-research-search-test--run dir search)
                         (list :items (vector (append current (list :matchedId old))))))
          (should (equal (romacs-agent-research-search-test--run dir '(:op "search" :query "RUN"))
                         (list :items (vector (append current (list :matchedId middle))))))
          (should (equal (romacs-agent-research-search-test--run dir (append search '(:history t)))
                         (list :items (vector (list :id old :link (concat "research:" old) :kind "finding"
                                                    :excerpt (upcase link) :supersededBy middle))))))
      (delete-directory dir t))))

(ert-deftest romacs-agent-research-search-corrected-cursor ()
  (let ((dir (make-temp-file "research-" t)))
    (unwind-protect
        (let* ((first (romacs-agent-research-search-test--save dir "old match" "v1"))
               (second (romacs-agent-research-search-test--save dir "other match" "v1"))
               (text (concat "current" (make-string 138 1)))
               (older (romacs-agent-research-search-test--save dir text "v2" second))
               (latest (romacs-agent-research-search-test--save dir text "v2" first))
               (search '(:op "search" :query "match"))
               (page (romacs-agent-research-search-test--run dir search))
               (resume (append search (list :cursor latest))))
          (should (<= (string-bytes (json-serialize page)) 2048))
          (should (equal (plist-get page :cursor) latest))
          (should (equal (plist-get page :items)
                         (vector (list :id latest :link (concat "research:" latest) :kind "finding" :excerpt text :matchedId first))))
          (should (equal (romacs-agent-research-search-test--run dir resume)
                         (list :items (vector (list :id older :link (concat "research:" older) :kind "finding"
                                                    :excerpt text :matchedId second)))))
          (romacs-agent-research-search-test--save dir "revised" "v3" latest)
          (should-error (romacs-agent-research-search-test--run dir resume) :type 'user-error))
      (delete-directory dir t))))

(ert-deftest romacs-agent-research-search-paged-browse ()
  (let ((dir (make-temp-file "research-" t))
        (request '(:op "search" :query ""))
        expected)
    (unwind-protect
        (progn
          ;; Two of these escaped items fit together only without a cursor.
          (dotimes (i 5)
            (push (romacs-agent-research-search-test--save
                   dir (concat (make-string 149 1) (number-to-string i)) "method")
                  expected))
          (while request
            (let* ((page (romacs-agent-research-search-test--run dir request))
                   (items (plist-get page :items))
                   (cursor (plist-get page :cursor)))
              (should (<= (string-bytes (json-serialize page)) 2048))
              (should (> (length items) 0))
              (seq-doseq (item items)
                (should (equal (plist-get item :id) (pop expected))))
              (when cursor
                (should (equal cursor (plist-get (aref items (1- (length items))) :id))))
              (setq request (when cursor (list :op "search" :query "" :cursor cursor)))))
          (should-not expected))
      (delete-directory dir t))))

(ert-deftest romacs-agent-research-search-read-escaped-pages ()
  (let ((dir (make-temp-file "research-" t)))
    (unwind-protect
        (let* ((text (concat "quoted \"\\\n" (make-string 1200 1)))
               (evidence (make-string 1100 ?🚀))
               (old (romacs-agent-research-search-test--save dir "first" "proof"))
               (id (romacs-agent-research-search-test--save dir text evidence old "claude"))
               (new (romacs-agent-research-search-test--save dir "last" "proof" id))
               (body (concat text "\n\nEvidence\n" evidence))
               (offset 0) parts)
          (while offset
            (let* ((page (romacs-agent-research-search-test--run
                          dir (list :op "read" :id id :offset offset)))
                   (chunk (plist-get page :text))
                   (next (plist-get page :nextOffset)))
              (should (<= (string-bytes (json-serialize page)) 2048))
              (should (equal (plist-get page :session) "test-session"))
              (should (equal (plist-get page :harness) "claude"))
              (should (equal (plist-get page :supersedes) old))
              (should (equal (plist-get page :supersededBy) new))
              (should (> (length chunk) 0))
              (when next (should (= next (+ offset (length chunk)))))
              (push chunk parts)
              (setq offset next)))
          (should (equal body (apply #'concat (nreverse parts))))
          (should-error (romacs-agent-research-search-test--run
                         dir (list :op "read" :id id :offset (length body)))
                        :type 'user-error))
      (delete-directory dir t))))

(ert-deftest romacs-agent-research-search-reject-invalid-and-foreign ()
  (let ((dir (make-temp-file "research-" t)))
    (unwind-protect
        (let* ((id (romacs-agent-research-search-test--save dir "local" "test"))
               (other (expand-file-name "other" dir)))
          (make-directory other)
          (dolist (request (list (list :op "read" :id id)
                                 (list :op "search" :query "" :cursor id)))
            (should-error (romacs-agent-research-run
                           (expand-file-name "research" dir) other "session" "agy" request)
                          :type 'user-error))
          (dolist (request (list '(:op "search") '(:op "search" :query 0)
                                 '(:op "search" :query "" :history "false")
                                 '(:op "search" :query "" :query "local")
                                 (list :op "search" :query "other" :cursor id)
                                 (list :op "search" :query "" :cursor (make-string 64 ?A))
                                 (list :op "read" :id id :offset -1)
                                 (list :op "read" :id id :offset 0.1)
                                 (list :op "read" :id id :project other)))
            (should-error (romacs-agent-research-search-test--run dir request)
                          :type 'user-error)))
      (delete-directory dir t))))

(provide 'romacs-agent-research-search-tests)
;;; romacs-agent-research-search-tests.el ends here
