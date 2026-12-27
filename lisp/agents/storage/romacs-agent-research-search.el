;;; romacs-agent-research-search.el --- Project research pages  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The store supplies a synchronized project database in the worker.
;; Stream newest first and match in Lisp for Unicode case folding.

;;; Code:

(require 'subr-x)
(require 'romacs-agent-research-store)

(defconst romacs-agent-research-search--page-bytes 2048)

(defun romacs-agent-research-search--check-fields (request fields)
  "Require each key of REQUEST to appear just once and belong to FIELDS."
  (while request
    (let ((key (pop request)))
      (unless (and request (memq key fields))
        (user-error "Invalid research request fields"))
      (setq fields (remq key fields))
      (pop request))))

(defun romacs-agent-research-search--check-id (id)
  "Require a lowercase hexadecimal research ID."
  (let ((case-fold-search nil))
    (unless (and (stringp id) (= (length id) 64)
                 (string-match-p "\\`[0-9a-f]+\\'" id))
      (user-error "Invalid research ID"))))

(defun romacs-agent-research-run (root cwd session harness request)
  "Run a research REQUEST for SESSION and HARNESS under ROOT in CWD's project.
Call in a worker.  Return a result plist or signal a user error for bad input."
  (unless (proper-list-p request)
    (user-error "Expected a research request"))
  (pcase (plist-get request :op)
    ("record" nil)
    ("search"
     (romacs-agent-research-search--check-fields request '(:op :query :cursor :history))
     (unless (stringp (plist-get request :query))
       (user-error "Expected a search string"))
     (when (plist-member request :cursor)
       (romacs-agent-research-search--check-id (plist-get request :cursor)))
     (when (and (plist-member request :history) (not (eq t (plist-get request :history))))
       (user-error "Expected history to be true or omitted")))
    ("read"
     (romacs-agent-research-search--check-fields request '(:op :id :offset))
     (romacs-agent-research-search--check-id (plist-get request :id))
     (when (and (plist-member request :offset) (not (natnump (plist-get request :offset))))
       (user-error "Expected a nonnegative character offset")))
    (_ (user-error "Unknown research operation")))
  (romacs-agent-research-store root cwd session harness request
                              #'romacs-agent-research-search--query))

(defun romacs-agent-research-search--query (db request)
  "Return one result page from DB for a validated REQUEST."
  (if (equal (plist-get request :op) "search")
      (romacs-agent-research-search--search
       db (regexp-quote (plist-get request :query))
       (plist-get request :cursor) (plist-get request :history))
    (romacs-agent-research-search--read
     db (plist-get request :id) (or (plist-get request :offset) 0))))

(defun romacs-agent-research-search--excerpt (pattern field)
  "Return context around the first literal PATTERN in FIELD, if present."
  (let* ((case-fold-search t)
         (at (string-match-p pattern field)))
    (when at
      (let ((start (max 0 (- at 40))))
        (substring field start (min (length field) (+ start 200)))))))

(defun romacs-agent-research-search--hit (row pattern)
  "Return a search item when ROW matches PATTERN in either field."
  (pcase-let* ((`(,id ,kind ,text ,evidence ,successor) row)
               (excerpt (or (romacs-agent-research-search--excerpt pattern text)
                            (romacs-agent-research-search--excerpt pattern evidence))))
    (when excerpt
      (append (list :id id :kind kind :excerpt excerpt)
              (when successor (list :supersededBy successor))))))

(defun romacs-agent-research-search--search (db pattern cursor history)
  "Stream matches for PATTERN from DB, resuming after CURSOR within HISTORY."
  (let ((rows (sqlite-select
               db (concat "SELECT e.id,e.kind,e.text,e.evidence,s.id FROM entries e
                           LEFT JOIN entries s ON s.supersedes=e.id WHERE "
                          (if history "1" "s.id IS NULL")
                          (when cursor " AND e.seq <= (SELECT seq FROM entries WHERE id=?)")
                          " ORDER BY e.seq DESC")
               (when cursor (list cursor)) 'set)))
    (unwind-protect
        (progn
          (when cursor
            (let ((row (sqlite-next rows)))
              (unless (and (equal (car row) cursor) (romacs-agent-research-search--hit row pattern))
                (user-error "Invalid or stale research cursor"))))
          (romacs-agent-research-search--matches rows pattern))
      (sqlite-finalize rows))))

(defun romacs-agent-research-search--matches (rows pattern)
  "Page matching ROWS for PATTERN, reserving room for a continuation.
A 200-character excerpt fits even at six JSON bytes per character."
  (let ((items []) row more cursor)
    (while (and (not more) (setq row (sqlite-next rows)))
      (when-let* ((item (romacs-agent-research-search--hit row pattern)))
        (let* ((next (vconcat items (list item)))
               (page (list :items next :cursor (car row))))
          (if (<= (string-bytes (json-serialize page)) romacs-agent-research-search--page-bytes)
              (setq items next cursor (car row))
            (setq more t)))))
    (if more (list :items items :cursor cursor) (list :items items))))

(defun romacs-agent-research-search--read (db id offset)
  "Return the page starting at character OFFSET of entry ID in DB."
  (let ((row (car (sqlite-select
                   db "SELECT e.kind,e.session,e.harness,e.time,e.text,e.evidence,
                              e.supersedes,s.id FROM entries e
                       LEFT JOIN entries s ON s.supersedes=e.id WHERE e.id=?" (list id)))))
    (unless row (user-error "Unknown research ID"))
    (pcase-let ((`(,kind ,session ,harness ,time ,text ,evidence ,previous ,next) row))
      (romacs-agent-research-search--page
       (append (list :id id :kind kind :session session :harness harness :time time)
               (when previous (list :supersedes previous))
               (when next (list :supersededBy next)))
       (concat text "\n\nEvidence\n" evidence) offset))))

(defun romacs-agent-research-search--page (metadata body offset)
  "Fit a nonempty slice of BODY from OFFSET with METADATA in one JSON page."
  (when (>= offset (length body)) (user-error "Offset outside research entry"))
  (let ((low (1+ offset))
        (high (min (length body) (+ offset romacs-agent-research-search--page-bytes)))
        result)
    (while (<= low high)
      ;; Dropping nextOffset can make the complete tail smaller than a prefix.
      (let* ((end (if (= high (length body)) high (/ (+ low high) 2)))
             (page (append metadata (list :text (substring body offset end))
                           (when (< end (length body)) (list :nextOffset end)))))
        (if (<= (string-bytes (json-serialize page)) romacs-agent-research-search--page-bytes)
            (setq result page low (1+ end))
          (setq high (1- end)))))
    (or result (user-error "Research metadata exceeds page size"))))

(provide 'romacs-agent-research-search)
;;; romacs-agent-research-search.el ends here
