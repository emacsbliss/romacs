;;; vc-git-head.el --- The checked out branch, read without Git  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A repository's own configuration can name programs for Git to run, so
;; opening a file must not start Git.  This reads the branch from `.git' for
;; `vc-visit-refresh'.  The repository may be hostile: read regular files
;; only, a bounded part of each, and never follow a name to another host.

;;; Code:

(defun vc-git-head--text (file)
  "The first KiB of FILE as text, or nil unless it is a readable regular file."
  (when (and (file-regular-p file) (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents-literally file nil 0 1024)
      (decode-coding-string (buffer-string) 'utf-8))))

(defun vc-git-head--directory (root)
  "The Git directory of the work tree ROOT, or nil.
A linked worktree and a submodule name theirs in a file."
  (let ((dot (expand-file-name ".git" root)))
    (if (file-directory-p dot) dot
      (when-let* ((text (vc-git-head--text dot))
                  ((string-match "\\`gitdir: \\(.+\\)" text))
                  (directory (file-name-on-host (match-string 1 text) root))
                  ((equal (file-remote-p directory) (file-remote-p root))))
        directory))))

(defun vc-git-head--parse (text)
  "What TEXT, the contents of a HEAD file, has checked out: a branch's name,
another ref's full name, the short id of a commit, or nil."
  (cond ((string-match "\\`ref: refs/heads/\\([^[:cntrl:]]+\\)\n" text)
         (let ((branch (match-string 1 text)))
           ;; The placeholder of a repository that keeps its refs in a reftable.
           (unless (equal branch ".invalid") branch)))
        ((string-match "\\`ref: \\([^[:cntrl:]]+\\)\n" text) (match-string 1 text))
        ((string-match "\\`[0-9a-f]\\{40\\}" text) (substring text 0 7))))

;;;###autoload
(defun vc-git-visit-head (file)
  "Return what the Git work tree FILE lies in has checked out, without Git.
The value is a branch's name, another ref's or a commit's short id, \"\"
when it cannot be read, or nil when FILE lies in no work tree."
  (unless (string-search "/.git/" file)
    (when-let* ((root (vc-find-root file ".git")))
      (let* ((directory (vc-git-head--directory root))
             (text (and directory (vc-git-head--text (expand-file-name "HEAD" directory)))))
        (or (and text (vc-git-head--parse text)) "")))))

(provide 'vc-git-head)
;;; vc-git-head.el ends here
