;;; vc-dir-tests.el --- Focused tests for vc-dir  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dired)
(require 'dired-aux)
(require 'vc-dir)
(require 'vc-git)

(defun vc-dir-tests--git (root &rest args)
  "Run git ARGS in ROOT."
  (with-temp-buffer
    (let ((default-directory root))
      (should (zerop (apply #'call-process "git" nil t nil args)))
      (buffer-string))))

(defun vc-dir-tests--write (root file text)
  "Write TEXT to FILE in ROOT."
  (write-region text nil (expand-file-name file root) nil 'silent))

(defun vc-dir-tests--wait (buffer)
  "Wait for VC-Dir BUFFER to finish its refresh."
  (with-current-buffer buffer
    (let ((deadline (+ (float-time) 15)))
      (while (and (or (vc-dir-busy) mode-line-process)
                  (< (float-time) deadline))
        (accept-process-output nil 0.05))
      (should-not (vc-dir-busy))
      (should-not mode-line-process))))

(defun vc-dir-tests--scratch-buffer-p (buffer scratch)
  "Return non-nil if BUFFER belongs to SCRATCH."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((file (buffer-file-name buffer)))
        (or (and file (file-in-directory-p file scratch))
            (and default-directory
                 (file-in-directory-p default-directory scratch)))))))

(defun vc-dir-tests--cleanup (before scratch)
  "Kill buffers created since BEFORE that belong to SCRATCH."
  (dolist (buffer (buffer-list))
    (when (and (not (memq buffer before))
               (vc-dir-tests--scratch-buffer-p buffer scratch))
      (with-current-buffer buffer
        (when (derived-mode-p 'vc-dir-mode)
          (vc-dir-kill-dir-status-process))
        (set-buffer-modified-p nil))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defmacro vc-dir-tests--with-repo (&rest body)
  "Run BODY with `root', an isolated Git repository."
  (declare (indent 0))
  `(let* ((scratch (make-temp-file "vc-dir-tests-" t))
          (root (file-name-as-directory (expand-file-name "repo" scratch)))
          (before (buffer-list)))
     (with-environment-variables
         (("HOME" scratch)
          ("GIT_CONFIG_GLOBAL" (expand-file-name "gitconfig" scratch))
          ("GIT_CONFIG_NOSYSTEM" "1")
          ("GIT_DIR" nil)
          ("GIT_WORK_TREE" nil)
          ("GIT_INDEX_FILE" nil))
       (unwind-protect
           (save-window-excursion
             (make-directory (expand-file-name "sub" root) t)
             (vc-dir-tests--git root "init" "-q" "-b" "main")
             (vc-dir-tests--git root "config" "user.name" "t")
             (vc-dir-tests--git root "config" "user.email" "t@t")
             (vc-dir-tests--git root "config" "commit.gpgsign" "false")
             (vc-dir-tests--write root "a.txt" "one\n")
             (vc-dir-tests--write root "sub/b.txt" "two\n")
             (vc-dir-tests--git root "add" "a.txt" "sub/b.txt")
             (vc-dir-tests--git root "commit" "-q" "-m" "init")
             ,@body)
         (vc-dir-tests--cleanup before scratch)
         (delete-directory scratch t)))))

(ert-deftest vc-dir-git-subdirectory-status ()
  (vc-dir-tests--with-repo
    (let ((dir (expand-file-name "sub/" root)))
      (vc-dir-tests--write root "a.txt" "outside")
      (vc-dir-tests--write dir "lost" "text")
      (vc-dir-tests--write dir "same" "other")
      (vc-dir-tests--git dir "add" ".")
      (vc-dir-tests--git dir "commit" "-qm" "more")
      (vc-dir-tests--git dir "mv" "b.txt" " R100 new")
      (delete-file (expand-file-name "lost" dir))
      (vc-dir-tests--write dir ".gitignore" "skip
")
      (vc-dir-tests--write dir "skip" "ignored")
      (let* ((all (vc-dir-status-files dir nil 'Git))
             (moved (assoc " R100 new" all))
             (part (vc-dir-status-files dir '("lost" "same" "skip") 'Git)))
        (should-not (assoc "a.txt" all))
        (should (eq 'removed (cadr (assoc "b.txt" all))))
        (should (eq 'added (cadr moved)))
        (should (equal "b.txt" (vc-git-extra-fileinfo->orig-name (nth 2 moved))))
        (should (= #o100644 (vc-git-extra-fileinfo->new-perm (nth 2 moved))))
        (should (eq 'up-to-date (cadr (assoc "same" part))))
        (should (eq 'ignored (cadr (assoc "skip" part))))
        (should (eq 'missing (cadr (assoc "lost" all))))
        (should (eq 'missing (cadr (assoc "lost" (vc-dir-status-files dir '("lost") 'Git)))))))))

(ert-deftest vc-dir-git-linked-subdirectory ()
  (vc-dir-tests--with-repo
    (let ((other (expand-file-name "other/" scratch)))
      (make-directory other)
      (vc-dir-tests--git other "init" "-q")
      (vc-dir-tests--write root "sub/b.txt" "edited")
      (dolist (parent (list root other))
        (let ((link (expand-file-name "link" parent)))
          (make-symbolic-link (expand-file-name "sub" root) link)
          (dolist (files '(nil ("b.txt")))
            (should (eq 'edited (cadr (assoc "b.txt" (vc-dir-status-files link files 'Git)))))))))))

(ert-deftest vc-dir-git-warnings-leave-status-readable ()
  (vc-dir-tests--with-repo
    (let ((hidden (expand-file-name "unreadable" root)))
      (vc-dir-tests--write root "a.txt" "edited")
      (make-directory hidden)
      (unwind-protect
          (progn
            (set-file-modes hidden 0)
            (should (eq 'edited (cadr (assoc "a.txt" (vc-dir-status-files root nil 'Git))))))
        (set-file-modes hidden #o700)))))

(ert-deftest vc-dir-git-shows-submodule-edits ()
  (vc-dir-tests--with-repo
    (vc-dir-tests--git root "-c" "protocol.file.allow=always" "submodule" "add" "-q" root "lib")
    (vc-dir-tests--git root "commit" "-qm" "submodule")
    (vc-dir-tests--git root "config" "submodule.lib.ignore" "all")
    (vc-dir-tests--write root "lib/a.txt" "edit")
    (should (eq 'edited (cadr (assoc "lib" (vc-dir-status-files root nil 'Git)))))))

(ert-deftest vc-dir-git-conflict-after-many-edits ()
  (vc-dir-tests--with-repo
    (dotimes (n 40) (vc-dir-tests--write root (format "file%d" n) "base"))
    (vc-dir-tests--git root "add" ".")
    (vc-dir-tests--git root "commit" "-qm" "many")
    (vc-dir-tests--git root "checkout" "-qb" "topic")
    (vc-dir-tests--write root "a.txt" "topic")
    (vc-dir-tests--git root "commit" "-qam" "topic")
    (vc-dir-tests--git root "checkout" "-q" "main")
    (vc-dir-tests--write root "a.txt" "main")
    (vc-dir-tests--git root "commit" "-qam" "main")
    (let ((default-directory root))
      (should (= 1 (call-process "git" nil nil nil "merge" "topic"))))
    (dotimes (n 40) (vc-dir-tests--write root (format "file%d" n) "edit"))
    (vc-dir root 'Git)
    (vc-dir-tests--wait (current-buffer))
    (should (ewoc-collect vc-ewoc (lambda (item) (eq (vc-dir-fileinfo->state item) 'conflict))))))

(ert-deftest vc-dir-refresh-hook-defined ()
  (should (boundp 'vc-dir-refresh-hook))
  (should (stringp (documentation-property 'vc-dir-refresh-hook
                                           'variable-documentation))))

(ert-deftest vc-dir-refresh-files-runs-hook-only-when-complete ()
  (let ((dir (make-temp-file "vc-dir-refresh-files-" t))
        (calls 0)
        (seen-busy :unset)
        (vc-dir-buffers nil))
    (unwind-protect
        (with-temp-buffer
          (setq default-directory (file-name-as-directory dir))
          (setq-local vc-dir-backend 'Fake)
          (setq-local vc-ewoc
                      (ewoc-create (lambda (info)
                                     (insert (vc-dir-fileinfo->name info)))))
          (add-hook 'vc-dir-refresh-hook
                    (lambda ()
                      (setq calls (1+ calls)
                            seen-busy mode-line-process))
                    nil t)
          (cl-letf (((symbol-function 'vc-call-backend)
                     (lambda (_backend op _dir _files callback)
                       (should (eq op 'dir-status-files))
                       (funcall callback '(("a.txt" edited)) t)
                       (should (= calls 0))
                       (funcall callback '(("b.txt" up-to-date)) nil))))
            (vc-dir-refresh-files '("a.txt" "b.txt")))
          (should (= calls 1))
          (should-not seen-busy)
          (should-not mode-line-process)
          (when (buffer-live-p vc-dir-process-buffer)
            (kill-buffer vc-dir-process-buffer)))
      (delete-directory dir t))))

(ert-deftest vc-dir-refresh-runs-hook-after-refresh-files ()
  (vc-dir-tests--with-repo
    (vc-dir-tests--write root "a.txt" "one-mod\n")
    (vc-dir-tests--write root "sub/b.txt" "two-mod\n")
    (vc-dir root 'Git)
    (let ((vc-buf (current-buffer))
          (calls 0))
      (vc-dir-tests--wait vc-buf)
      (vc-dir-tests--git root "checkout" "--" "a.txt")
      (add-hook 'vc-dir-refresh-hook
                (lambda () (setq calls (1+ calls)))
                nil t)
      (vc-dir-refresh)
      (vc-dir-tests--wait vc-buf)
      (should (= calls 1)))))

(ert-deftest vc-dir-dired-next-action-marks-dir-after-refresh-files ()
  (vc-dir-tests--with-repo
    (vc-dir-tests--write root "a.txt" "one-mod\n")
    (vc-dir-tests--write root "sub/b.txt" "two-mod\n")
    (vc-dir root 'Git)
    (let ((vc-buf (current-buffer)))
      (vc-dir-tests--wait vc-buf)
      (vc-dir-tests--git root "checkout" "--" "a.txt")
      (with-current-buffer (dired-noselect root)
        (dired-goto-file (expand-file-name "sub" root))
        (dired-vc-next-action nil))
      (vc-dir-tests--wait vc-buf)
      (with-current-buffer vc-buf
        (should (equal (vc-dir-marked-files)
                       (list (file-name-as-directory
                              (expand-file-name "sub" root)))))
        (should-not vc-dir-refresh-hook)))))
