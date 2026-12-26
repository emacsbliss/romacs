;;; romacs-remote-move-tests.el --- Files between hosts arrive whole -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-remote)

(ert-deftest romacs-remote-move-keeps-a-tree-and-its-privacy ()
  "A directory moved to another host keeps its modes, links and times, no
file in it is ever open to others, and the source goes only then."
  (let* ((tmp (file-name-as-directory (make-temp-file "remote-move-" t)))
         (from (concat tmp "from")) (seen nil)
         (note (lambda (&rest _)
                 (dolist (file (directory-files-recursively (concat tmp "far") "secret"))
                   (push (file-modes file) seen)))))
    (unwind-protect
        (progn
          (make-directory from)
          (make-directory (concat tmp "far"))
          (write-region "key" nil (concat from "/secret") nil 'silent)
          (set-file-times (concat from "/secret") 1000)
          (set-file-modes (concat from "/secret") #o600)
          (write-region "#!/bin/sh\n" nil (concat from "/run") nil 'silent)
          (set-file-modes (concat from "/run") #o755)
          (make-directory (concat from "/sub"))
          (make-symbolic-link "." (concat from "/sub/loop"))
          (advice-add 'set-file-modes :before note)
          (rename-file from (concat "/mock:h:" tmp "far/"))
          (advice-remove 'set-file-modes note)
          (let ((to (concat tmp "far/from/")))
            (should (equal (list (file-modes (concat to "secret")) (file-modes (concat to "run"))) '(#o600 #o755)))
            (should (time-equal-p 1000 (file-attribute-modification-time (file-attributes (concat to "secret")))))
            (should (equal (file-symlink-p (concat to "sub/loop")) "."))
            (should (equal (delete-dups seen) '(#o600)))
            (should-not (file-exists-p from))))
      (advice-remove 'set-file-modes note)
      (delete-directory tmp t))))

(ert-deftest romacs-remote-move-takes-a-file-named-like-a-home ()
  "It went over the local home, and was deleted where it was."
  (let* ((tmp (file-name-as-directory (make-temp-file "remote-home-" t)))
         (process-environment (cons (concat "HOME=" tmp "home") process-environment)))
    (unwind-protect
        (progn
          (dolist (dir '("home" "from" "from/~" "far")) (make-directory (concat tmp dir)))
          (write-region "mine" nil (concat tmp "home/rc") nil 'silent)
          (write-region "moved" nil (concat tmp "from/~/rc") nil 'silent)
          (rename-file (concat tmp "from") (concat "/mock:h:" tmp "far/"))
          (should (equal (mapcar (lambda (name) (with-temp-buffer (insert-file-contents (concat tmp name)) (buffer-string)))
                                 '("home/rc" "far/from/~/rc"))
                         '("mine" "moved"))))
      (delete-directory tmp t))))
(ert-deftest romacs-remote-move-to-another-file-system-of-the-host ()
  "The host cannot rename there, so its files are copied, as `mv' does."
  (skip-unless (and (file-writable-p "/dev/shm/")
                    (/= (file-attribute-device-number (file-attributes "/dev/shm/"))
                        (file-attribute-device-number (file-attributes temporary-file-directory)))))
  (let ((tmp (make-temp-file "remote-exdev-" t))
        (shm (let ((temporary-file-directory "/dev/shm/")) (make-temp-file "remote-exdev-" t))))
    (unwind-protect
        (progn
          (make-directory (concat tmp "/d"))
          (write-region "text" nil (concat tmp "/d/f") nil 'silent)
          (rename-file (concat "/mock:h:" tmp "/d") (concat "/mock:h:" shm "/"))
          (should (equal (directory-files (concat shm "/d") nil "^f") '("f")))
          (should-not (file-exists-p (concat tmp "/d"))))
      (delete-directory tmp t)
      (delete-directory shm t))))

;;; romacs-remote-move-tests.el ends here
