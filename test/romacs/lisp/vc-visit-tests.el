;;; vc-visit-tests.el --- Opening a file runs no version control program  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'vc)
(require 'vc-git)

(defun vc-visit-tests--git (&rest args)
  "Run git ARGS in `default-directory', signaling on failure."
  (unless (zerop (apply #'call-process vc-git-program nil nil nil args))
    (error "git %S failed" args)))

(defmacro vc-visit-tests--with-repo (dir &rest body)
  "Run BODY with DIR a repository on main with file.txt committed.
Its configuration names a program that leaves the file `ran' beside it."
  (declare (indent 1))
  `(let* ((top (file-name-as-directory (file-truename (make-temp-file "vc-visit-" t))))
          (,dir (file-name-as-directory (expand-file-name "repo" top)))
          (default-directory ,dir)
          (process-environment
           (append (list (concat "HOME=" top) "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1"
                         "GIT_AUTHOR_NAME=T" "GIT_AUTHOR_EMAIL=t@example.com"
                         "GIT_COMMITTER_NAME=T" "GIT_COMMITTER_EMAIL=t@example.com")
                   process-environment)))
     (make-directory ,dir)
     (unwind-protect
         (progn
           (vc-visit-tests--git "init" "-q" "-b" "main")
           (write-region "one\n" nil "file.txt" nil 'silent)
           (vc-visit-tests--git "add" ".")
           (vc-visit-tests--git "-c" "commit.gpgsign=false" "commit" "-q" "-m" "init")
           (write-region (format "#!/bin/sh\n: > '%sran'\n" top) nil "../monitor" nil 'silent)
           (set-file-modes "../monitor" #o755)
           (vc-visit-tests--git "config" "core.fsmonitor" (expand-file-name "../monitor"))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (string-prefix-p top (or (buffer-file-name buffer) ""))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory top t))))

(ert-deftest vc-visit-runs-nothing-until-a-command-asks ()
  "A hostile repository's program does not run by opening, saving or
reverting a file, and does once a command asks; then saving stays current."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (let ((ran (expand-file-name "../ran")) (file (expand-file-name "file.txt")))
      (with-current-buffer (find-file-noselect file)
        (should (equal (substring-no-properties vc-mode) " Git-main"))
        (goto-char (point-max))
        (insert "two\n")
        (save-buffer)
        (should-not (file-exists-p "file.txt~"))
        (write-region "three\n" nil file nil 'silent)
        (revert-buffer t t)
        (vc-visit-refresh)
        (should-not (file-exists-p ran))
        ;; The plant works: the same file, asked for.
        (vc-refresh-state)
        (should (file-exists-p ran))
        (should (equal (substring-no-properties vc-mode) " Git:main"))
        (erase-buffer)
        (insert "one\n")
        (save-buffer)
        (should (equal (substring-no-properties vc-mode) " Git-main"))))))

(ert-deftest vc-visit-opt-in-checks-on-open ()
  "With `vc-check-on-visit' opening a file shows that it is edited."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (write-region "two\n" nil "file.txt" nil 'silent)
    (let ((vc-check-on-visit t))
      (with-current-buffer (find-file-noselect (expand-file-name "file.txt"))
        (should (equal (substring-no-properties vc-mode) " Git:main"))))))

(ert-deftest vc-visit-follows-a-link-into-a-work-tree ()
  "A link into a work tree is still followed, without running Git."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (let ((link (expand-file-name "../link.txt")) (vc-follow-symlinks t))
      (make-symbolic-link (expand-file-name "file.txt") link)
      (save-window-excursion
        (find-file link)
        (should (equal buffer-file-name (expand-file-name "file.txt")))
        (should (equal (substring-no-properties vc-mode) " Git-main")))
      (should-not (file-exists-p (expand-file-name "../ran"))))))

(ert-deftest vc-visit-follows-a-link-between-work-trees ()
  "A link in one work tree to a file of another is followed; a link within
one, and a file reached by a link to its directory, are not."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (let ((vc-follow-symlinks t)
          ;; A checked outer tree does not vouch for the one linked to.
          (vc-dir-buffers (list (dired-noselect "../"))))
      (vc-visit-tests--git "init" "-q" "-b" "outer" "..")
      (make-symbolic-link (expand-file-name "file.txt") "../link.txt")
      (make-symbolic-link "file.txt" "inner.txt")
      (make-symbolic-link (directory-file-name dir) "../name")
      (pcase-dolist (`(,path ,visits) '(("../link.txt" "file.txt") ("inner.txt" "inner.txt")
                                        ("../name/file.txt" "../name/file.txt")))
        (with-current-buffer (let ((find-file-visit-truename nil)) (find-file-noselect (expand-file-name path)))
          (should (equal (buffer-file-name) (expand-file-name visits dir)))
          (kill-buffer)))
      (kill-buffer (car vc-dir-buffers))
      (should-not (file-exists-p (expand-file-name "../ran" dir))))))

(ert-deftest vc-visit-directory-buffer-vouches-for-its-own-tree ()
  "A VC Directory of the outer repository starts no Git in a nested one."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (vc-visit-tests--git "init" "-q" "-b" "outer" "..")
    (with-temp-buffer
      (setq default-directory (expand-file-name "../" dir))
      (let ((vc-dir-buffers (list (current-buffer))))
        (should-not (vc-visit-checked-p (expand-file-name "file.txt" dir)))
        (should (vc-visit-checked-p (expand-file-name "other.txt")))))))

(ert-deftest vc-visit-commands-check-an-open-conflict ()
  "`vc-find-conflicted-file' starts on a conflict already open unchecked, and
the menu of an unchecked or untracked file is the general one."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (vc-visit-tests--git "config" "--unset" "core.fsmonitor")
    (vc-visit-tests--git "config" "commit.gpgsign" "false")
    (dolist (step '(("side" "two\n") ("main" "three\n")))
      (vc-visit-tests--git "checkout" "-q" (if (equal (car step) "side") "-b" "main") (if (equal (car step) "side") "side" "--"))
      (write-region (cadr step) nil "file.txt" nil 'silent)
      (vc-visit-tests--git "commit" "-qam" (car step)))
    (call-process vc-git-program nil nil nil "merge" "side")
    (save-window-excursion
      (with-current-buffer (find-file-noselect (expand-file-name "file.txt"))
        (should-not (bound-and-true-p smerge-mode))
        (should (equal (vc-menu-map-filter '(keymap)) '(keymap))))
      (find-file (expand-file-name "new.txt"))
      (vc-find-conflicted-file)
      (should (equal buffer-file-name (expand-file-name "file.txt" dir)))
      (should (bound-and-true-p smerge-mode)))))

(ert-deftest vc-visit-reads-what-git-has-checked-out ()
  "Branch, linked worktree and commit are read from files; a .git file
naming another host or a pipe is not followed."
  (skip-unless (executable-find vc-git-program))
  (vc-visit-tests--with-repo dir
    (vc-visit-tests--git "worktree" "add" "-q" "-b" "topic/one" "../tree")
    (should (equal (vc-git-visit-head (expand-file-name "../tree/file.txt")) "topic/one"))
    (vc-visit-tests--git "checkout" "-q" "--detach")
    (should (string-match-p "\\`[0-9a-f]\\{7\\}\\'" (vc-git-visit-head (expand-file-name "file.txt"))))
    (should-not (vc-git-visit-head (expand-file-name ".git/config")))
    (should-not (vc-git-visit-head (expand-file-name "../ran")))
    (make-directory "../bad")
    (write-region "gitdir: /ssh:nowhere.invalid:/x\n" nil "../bad/.git" nil 'silent)
    (cl-letf (((symbol-function 'file-regular-p)
               (let ((real (symbol-function 'file-regular-p)))
                 (lambda (file) (should-not (file-remote-p file)) (funcall real file)))))
      (should (equal (vc-git-visit-head (expand-file-name "../bad/a")) "")))
    (when (executable-find "mkfifo")
      (make-directory "../pipe/.git" t)
      (call-process "mkfifo" nil nil nil (expand-file-name "../pipe/.git/HEAD"))
      (should (equal (vc-git-visit-head (expand-file-name "../pipe/a")) "")))))

(provide 'vc-visit-tests)
;;; vc-visit-tests.el ends here
