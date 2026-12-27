;;; vc-git-remote-worktrees-tests.el --- Worktrees of a remote repository -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'vc-git)
(require 'vc-git-review)
(require 'vc-git-status)

(defun vgrw--git (directory &rest args)
  (let ((default-directory directory))
    (should (zerop (apply #'call-process "git" nil nil nil args)))))

(ert-deftest vc-git-remote-worktrees-are-named-on-their-host ()
  "Git prints them without the host.  Taken as they are, deleting a remote
worktree deletes the local directory of the same name."
  (let* ((scratch (file-truename (make-temp-file "remote-worktrees-" t)))
         (repo (expand-file-name "repo/" scratch))
         (tree (expand-file-name "tree/" scratch))
         (far (concat "/mock:h:" repo)))
    (unwind-protect
        (progn
          (make-directory repo)
          (vgrw--git repo "init" "-q")
          (vgrw--git repo "-c" "user.name=T" "-c" "user.email=t@example.org" "-c" "commit.gpgsign=false"
                     "commit" "-q" "--allow-empty" "-m" "one")
          (vgrw--git repo "worktree" "add" "-q" "--detach" tree)
          (let ((default-directory far))
            (should (equal (mapcar #'expand-file-name (vc-git-known-other-working-trees)) (list (concat "/mock:h:" tree)))))
          (let ((default-directory (concat "/mock:h:" tree)))
            (should (equal (vc-git--git-path) (concat far ".git/worktrees/tree/")))
            (should (equal (vc-git-review-main-root default-directory) far))
            (should (equal (vc-git--status-git-dir default-directory) (concat far ".git/worktrees/tree")))))
      (delete-directory scratch t))))

;;; vc-git-remote-worktrees-tests.el ends here
