;;; vc-git-log.el --- Git backend of the log graph  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The backend of the log graph (vc-log-graph.el) and commit inspector
;; (vc-commit.el).  Split ancestry from the rest of each line as it
;; arrives.  Decode decorations, author and subject only for requested rows.

;;; Code:

(require 'vc-git)
(require 'vc-git-change-parse)

(defconst vc-git--log-format "%H%x00%P%x00%h%x00%D%x00%aN%x00%at%x00%s"
  "Full id and parents, then the fields for display, separated by NUL.")

(defconst vc-git--commit-info-format
  "%H%x00%h%x00%P%x00%D%x00%aN%x00%aE%x00%at%x00%cN%x00%ct%x00%s%x00%b%x00"
  "Commit fields separated by NUL, then raw file records and numstat.")

(defun vc-git--log-filter-args (scope)
  "Return git log filter flags for SCOPE's search and filter keys."
  (let* ((grep (plist-get scope :grep))
         (author (plist-get scope :author))
         (pickaxe (plist-get scope :pickaxe))
         (diff-re (plist-get scope :diff-regexp))
         (since (plist-get scope :since))
         (until (plist-get scope :until))
         (has-grep (and grep (not (string-empty-p grep))))
         (has-match (or has-grep author pickaxe diff-re)))
    (append
     (and has-grep '("--extended-regexp"))
     (and has-match (not (plist-get scope :case-sensitive)) '("--regexp-ignore-case"))
     (and has-grep (list (concat "--grep=" grep)))
     (and has-grep (plist-get scope :invert-grep) '("--invert-grep"))
     (and author (not (string-empty-p author)) (list (concat "--author=" author)))
     (and pickaxe (not (string-empty-p pickaxe)) (list "-S" pickaxe))
     (and diff-re (not (string-empty-p diff-re)) (list "-G" diff-re))
     (and since (not (string-empty-p since)) (list (concat "--since=" since)))
     (and until (not (string-empty-p until)) (list (concat "--until=" until)))
     (and (plist-get scope :no-merges) '("--no-merges")))))

(defun vc-git--log-args (scope)
  "List SCOPE as in `vc-log-graph-show'.  For a review, :branch and
:exclude-branch name local branches even when tags share their names."
  (let ((file (plist-get scope :file)) (all (plist-get scope :all)))
    (append (list "log" "--topo-order" "--no-patch" "--no-notes" "--no-color" "--no-show-signature" "--decorate=full"
                  (concat "--format=" vc-git--log-format))
            (vc-git--log-filter-args scope)
            (and file '("--follow"))
            (and all '("--all"))
            '("--end-of-options")
            (if-let* ((branch (plist-get scope :branch))) (list (concat "refs/heads/" branch))
              (or (plist-get scope :revisions) (and (not all) '("HEAD"))))
            (when-let* ((base (plist-get scope :exclude-branch))) (list (concat "^refs/heads/" base)))
            (mapcar (lambda (rev) (concat "^" rev)) (plist-get scope :exclude))
            '("--")
            (and file (list file)))))

(defun vc-git--log-entry (line)
  "Split LINE into (ID PARENTS . DISPLAY) for the log feed."
  (let* ((id-end (string-search "\0" line))
         (parents-end (string-search "\0" line (1+ id-end))))
    (cons (substring line 0 id-end)
          (cons (split-string (substring line (1+ id-end) parents-end) " " t)
                (substring line (1+ parents-end))))))

(defun vc-git-log-graph (root scope lines done)
  "Stream SCOPE's commits in ROOT in topological order.  Return a stopper.
LINES receives batches of (ID PARENTS . DISPLAY) from `vc-git--log-entry'.
DONE receives nil when complete or the error."
  ;; make-process records the byte limit at creation. Even short Git
  ;; records thus yield after about 80 commits, including on wide histories.
  (let ((rest "") (read-process-output-max (min read-process-output-max 8192)))
    (vc-git--async root (vc-git--log-args scope)
                   (lambda (_out error)
                     (unless (or error (string-empty-p rest))
                       (funcall lines (list (vc-git--log-entry rest))))
                     (funcall done error))
                   :filter (lambda (_process text)
                             (let ((parts (split-string (concat rest text) "\n")))
                               (setq rest (car (last parts)))
                               (when (cdr parts)
                                 (funcall lines (mapcar #'vc-git--log-entry (nbutlast parts)))))))))

(defun vc-git--log-ref (text)
  "TEXT, one of git's full ref decorations, as (KIND . NAME): KIND
`current' (HEAD's branch), `head' (a detached HEAD), `branch', `remote',
`tag' or `other'."
  (cond ((string-prefix-p "HEAD -> " text)
         (cons 'current (string-remove-prefix "refs/heads/" (substring text 8))))
        ((equal text "HEAD") (cons 'head "HEAD"))
        ((string-prefix-p "tag: refs/tags/" text) (cons 'tag (substring text 15)))
        ((string-prefix-p "refs/heads/" text) (cons 'branch (substring text 11)))
        ((string-prefix-p "refs/remotes/" text) (cons 'remote (substring text 13)))
        (t (cons 'other (string-remove-prefix "refs/" text)))))

(defun vc-git-log-graph-parse (entry)
  "Decode ENTRY from `vc-git-log-graph' for a visible log row."
  (pcase-let ((`(,short ,refs ,author ,time . ,subject) (split-string (cddr entry) "\0")))
    (list :id (car entry) :parents (cadr entry) :short short
          :refs (mapcar #'vc-git--log-ref (split-string refs ", " t))
          :author author :time (string-to-number time)
          :subject (string-join subject "\0"))))

(defun vc-git--commit-info-parse (text)
  "Parse `vc-git--commit-info-format' output TEXT into a commit-info plist."
  (pcase-let ((`(,id ,short ,parents ,refs ,author ,email ,time ,committer ,ctime ,subject ,body . ,stat)
               (split-string text "\0")))
    ;; The format terminator and the separator before the first raw record.
    (when (equal (car stat) "") (pop stat))
    (when stat (setq stat (cons (string-trim-left (car stat) "\n+") (cdr stat))))
    (cl-list* :id id
              :short short
              :parents (split-string (or parents "") " " t)
              :refs (mapcar #'vc-git--log-ref (split-string (or refs "") ", " t))
              :author (or author "")
              :email (or email "")
              :time (and time (not (string-empty-p time)) (string-to-number time))
              :committer (or committer "")
              :commit-time (and ctime (not (string-empty-p ctime)) (string-to-number ctime))
              :subject (or subject "")
              :body (string-trim-right (or body ""))
              (vc-git--change-summary stat))))

(defun vc-git-commit-info (root id callback)
  "Start reading structured metadata, message and diffstat for commit ID in ROOT.
Return a stopper.  CALLBACK receives (INFO ERROR)."
  (vc-git--async root (list "show" "--no-color" "--no-show-signature" "--no-ext-diff" "--raw" "--numstat" "-z"
                            "--diff-merges=first-parent" "--decorate=full"
                            (concat "--format=" vc-git--commit-info-format)
                            "--end-of-options" id "--")
                 (vc-git--change-output callback #'vc-git--commit-info-parse)))

(defun vc-git-log-upstream (root callback)
  "Start resolving HEAD's upstream tracking ref in ROOT; return a stopper.
CALLBACK receives (REF ERROR), REF the upstream's short ref name."
  (vc-git--async root '("rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{u}")
                 (vc-git--change-output callback #'string-trim)))

(provide 'vc-git-log)
;;; vc-git-log.el ends here
