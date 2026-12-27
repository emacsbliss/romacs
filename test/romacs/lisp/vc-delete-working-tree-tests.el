;;; vc-delete-working-tree-tests.el --- Worktree deletion from VC  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'project)
(require 'vc)
(require 'vc-git)

(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (cl-letf (((symbol-function 'ert-set-test) #'ignore))
    (require 'vc-ops-tests)))

(ert-deftest vc-delete-working-tree-protects-main-and-detached-commits ()
  (vc-ops-tests--with-repo
    (let* ((here (expand-file-name "here/" scratch))
           (tree (expand-file-name "tree/" scratch))
           (project-list-file (expand-file-name "projects" scratch))
           (project--list nil)
           (project-prompter
            (lambda (_prompt predicate &rest _)
              (should-not (funcall predicate (abbreviate-file-name root)))
              (should-not (funcall predicate (abbreviate-file-name here)))
              (should (funcall predicate (abbreviate-file-name tree)))
              tree)))
      (dolist (dir (list here tree))
        (vc-ops-tests--git root "worktree" "add" "-q" "--detach" dir))
      (vc-ops-tests--commit tree "b.txt" "alone" "detached")
      (let ((default-directory here))
        (should (file-in-directory-p tree scratch))
        (vc-ops-tests--do nil #'call-interactively #'vc-delete-working-tree)
        (should (string-match-p "1 commit no branch has" (car vc-ops-tests--questions)))
        (should (equal "alone" (vc-ops-tests--read tree "b.txt")))
        (should (file-in-directory-p root scratch))
        (should (vc-ops-tests--do t #'vc-delete-working-tree 'Git root))
        (should (file-directory-p (expand-file-name ".git" root)))
        (should (assoc (abbreviate-file-name tree) project--list))
        (vc-ops-tests--do t #'vc-delete-working-tree 'Git tree)
        (should-not (file-exists-p tree))
        (should-not (assoc (abbreviate-file-name tree) project--list))))))

(ert-deftest vc-delete-working-tree-keeps-edits-made-during-confirmation ()
  (let ((process-environment (cons "GIT_DEFAULT_HASH=sha256" process-environment)))
    (vc-ops-tests--with-repo
      (let ((tree (expand-file-name "tree/" scratch)))
        (vc-ops-tests--git root "worktree" "add" "-q" "--detach" tree)
        (should (= 64 (length (vc-ops-tests--head tree))))
        (vc-ops-tests--write tree "a.txt" "edit")
        (should (eq 'edited (cadr (assoc "a.txt" (vc-dir-status-files tree nil 'Git)))))
        (should (file-in-directory-p tree scratch))
        (vc-ops-tests--do (lambda (_) (vc-ops-tests--write tree "a.txt" "later edit") t)
                          #'vc-delete-working-tree 'Git tree)
        (should (equal "later edit" (vc-ops-tests--read tree "a.txt")))))))

(ert-deftest vc-delete-working-tree-refuses-incomplete-status ()
  (vc-ops-tests--with-repo
    (let ((tree (expand-file-name "tree/" scratch))
          (parse (symbol-function 'vc-git-status-parse)))
      (vc-ops-tests--git root "worktree" "add" "-q" "--detach" tree)
      (vc-ops-tests--write tree "a.txt" "work")
      (should (file-in-directory-p tree scratch))
      ;; Lose the last record's terminator despite a successful git exit.
      (cl-letf (((symbol-function 'vc-git-status-parse)
                 (lambda (text &rest args) (apply parse (substring text 0 -1) args))))
        (should (vc-ops-tests--do t #'vc-ops-worktree-remove tree))
        (should-not vc-ops-tests--questions)
        (should (equal "work" (vc-ops-tests--read tree "a.txt")))))))

;;; vc-delete-working-tree-tests.el ends here
