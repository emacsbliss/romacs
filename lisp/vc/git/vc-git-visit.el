;;; vc-git-visit.el --- Scoped Git status reuse for local visits  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; During `vc-refresh-state', combines the per-file `git status' query
;; with branch and HEAD queries via one path-limited
;; `git status --porcelain=v2 --branch --no-ahead-behind -z' call on
;; local repositories, reusing its branch/HEAD headers only within the
;; dynamic extent of that visit.

;;; Code:

(require 'vc-git)
(require 'vc-git-change-parse)

(defvar vc--visit-cache)

(defun vc-git-visit--parse-v2 (status file-rel)
  "Parse `git status --porcelain=v2 --branch -z' STATUS for FILE-REL.
Return plist (:state STATE :oid-seen BOOL :oid OID
:symref-seen BOOL :symref REF)."
  (let* ((parsed (vc-git--porcelain status))
         (branch (plist-get parsed :branch))
         ;; Both sentinels are legal branch names.  Ask symbolic-ref again.
         (symref (unless (equal branch "(null)") branch))
         (codes (cl-loop for (_ xy path) in (plist-get parsed :files)
                         when (equal path file-rel) collect (subst-char-in-string ?. ?\s xy))))
    (list :state (vc-git--git-status-to-vc-state codes)
          :oid-seen (and (plist-member parsed :oid) t) :oid (plist-get parsed :oid)
          :symref-seen (and symref t) :symref symref)))

(defun vc-git-visit--match-p (file)
  "Return cached visit plist when `vc--visit-cache' matches FILE and cwd."
  (when (and (bound-and-true-p vc--visit-cache)
             file
             (consp vc--visit-cache)
             (equal (car vc--visit-cache) (expand-file-name file)))
    (let ((info (cdr vc--visit-cache)))
      (when (and info (equal (plist-get info :dir)
                             (file-name-as-directory
                              (expand-file-name default-directory))))
        info))))

(defun vc-git-visit-state (file)
  "Compute `vc-git-state' for local FILE during a visit via porcelain v2.
Return (t . STATE) when handled, or nil to fall back to standard status."
  (when (and (bound-and-true-p vc--visit-cache)
             file
             (consp vc--visit-cache)
             (equal (car vc--visit-cache) (expand-file-name file))
             (not (file-remote-p file))
             (not (file-remote-p default-directory))
             (version<= "2.17" (vc-git--program-version)))
    (let ((root (vc-git-root default-directory)))
      (when (and root (not (file-remote-p root)))
        (let* (process-file-side-effects
               (status (vc-git--run-command-string
                        file "status" "--porcelain=v2" "--branch"
                        "--no-ahead-behind" "-z" "--untracked-files"
                        "--ignored" "--"))
               (file-rel (file-relative-name
                          (expand-file-name file)
                          (file-name-as-directory (expand-file-name root)))))
          (if (null status)
              (cons t 'unregistered)
            (let ((parsed (vc-git-visit--parse-v2 status file-rel)))
              (setcdr vc--visit-cache
                      (plist-put parsed :dir
                                 (file-name-as-directory
                                  (expand-file-name default-directory))))
              (cons t (plist-get parsed :state)))))))))

(defun vc-git-visit-working-revision (file)
  "Return (t . OID-OR-NIL) from the active visit's scoped status, or nil."
  (let ((info (vc-git-visit--match-p file)))
    (when (and info (plist-get info :oid-seen))
      (cons t (plist-get info :oid)))))

(defun vc-git-visit-symbolic-ref (file)
  "Return (t . REF-OR-NIL) from the active visit's scoped status, or nil."
  (let ((info (vc-git-visit--match-p file)))
    (when (and info (plist-get info :symref-seen))
      (cons t (plist-get info :symref)))))

(provide 'vc-git-visit)
;;; vc-git-visit.el ends here
