;;; romacs-replace-file-tests.el --- A whole file written in one step -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'savehist)
(require 'recentf)
(require 'romacs-agent-test-state)
(require 'romacs-mcp)
(require 'romacs-replace-file)

(defmacro romacs-replace-file-tests--with (&rest body)
  "BODY with `dir', a fresh directory, and `file', a name in it."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "romacs-replace-" t))) (file (expand-file-name "f" dir)))
     (unwind-protect (progn ,@body) (delete-directory dir t))))

(ert-deftest romacs-replace-file-refuses-a-directory ()
  "Renamed to a name that ends in a slash, the temporary would go into it."
  (romacs-replace-file-tests--with
    (make-directory file)
    (should-error (romacs-replace-file (file-name-as-directory file) (lambda () (insert "text"))) :type 'file-error)
    (should (equal (directory-files-recursively dir "" t) (list file)))))

(ert-deftest romacs-replace-file-a-quit-in-its-first-write-leaves-nothing ()
  "Nor is a file already at the temporary's name taken for its own."
  (romacs-replace-file-tests--with
    (let ((write (symbol-function 'write-region)))
      (cl-letf (((symbol-function 'write-region) (lambda (&rest args) (apply write args) (signal 'quit nil))))
        (should (eq 'quit (condition-case nil (romacs-replace-file file #'ignore) (quit 'quit)))))
      (should-not (directory-files dir nil "tmp"))
      (cl-letf (((symbol-function 'random) (lambda (&rest _) 1)))
        (let ((there (format "%s.romacs-%d-1.tmp" dir (emacs-pid))))
          (funcall write "mine" nil there nil 'silent)
          (should-error (romacs-replace-file file #'ignore) :type 'file-already-exists)
          (should (equal "mine" (with-temp-buffer (insert-file-contents there) (buffer-string)))))))))

(ert-deftest romacs-replace-file-preserves-foreign-owner-or-group ()
  (romacs-replace-file-tests--with
    (let ((stat (symbol-function 'file-attributes)))
      (dolist (field '(2 3))
        (write-region "old" nil file nil 'silent)
        (let ((inode (file-attribute-inode-number (file-attributes file))))
          (cl-letf (((symbol-function 'file-attributes)
                     (lambda (path &rest args)
                       (let ((attrs (apply stat path args)))
                         (when (equal path file) (cl-incf (nth field attrs)))
                         attrs))))
            (romacs-replace-file file (lambda () (insert "new")) nil t))
          (should (equal inode (file-attribute-inode-number (file-attributes file))))
          (should (equal "new" (with-temp-buffer (insert-file-contents file) (buffer-string)))))))
    (should (equal (directory-files dir nil directory-files-no-dot-files-regexp) '("f")))))

(ert-deftest romacs-replace-file-strict-rename-after-a-group-change ()
  (romacs-replace-file-tests--with
    (write-region "old" nil file nil 'silent)
    (let ((stat (symbol-function 'file-attributes))
          (inode (file-attribute-inode-number (file-attributes file))))
      (cl-letf (((symbol-function 'file-attributes)
                 (lambda (path &rest args)
                   (let ((attrs (apply stat path args)))
                     (when (equal path file) (cl-incf (nth 3 attrs)))
                     attrs))))
        (romacs-replace-file file (lambda () (insert "new"))))
      (should-not (equal inode (file-attribute-inode-number (file-attributes file))))
      (should (equal "new" (with-temp-buffer (insert-file-contents file) (buffer-string)))))))

(ert-deftest romacs-replace-file-writable-in-a-read-only-directory ()
  (romacs-replace-file-tests--with
    (write-region "old" nil file nil 'silent)
    (unwind-protect
        (progn
          (set-file-modes dir #o500)
          (let ((recentf-save-file file) (recentf-list '("new")) (recentf-show-messages nil))
            (recentf-save-list)
            (setq recentf-list nil)
            (recentf-load-list)
            (should (equal recentf-list '("new")))))
      (set-file-modes dir #o700))))

(ert-deftest romacs-replace-file-mounted-file-keeps-the-serialized-bytes ()
  (romacs-replace-file-tests--with
    (write-region "old" nil file nil 'silent)
    (let ((calls 0))
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (from to &rest _)
                   (signal 'file-error (list "Renaming" "Device or resource busy" from to)))))
        (romacs-replace-file file (lambda () (cl-incf calls) (insert "νέο")) #o600 t))
      (should (= calls 1))
      (should (= #o600 (file-modes file)))
      (should (equal "νέο" (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (should (equal (directory-files dir nil directory-files-no-dot-files-regexp) '("f"))))))

(ert-deftest romacs-replace-file-failed-mounted-copy-keeps-the-complete-file ()
  (romacs-replace-file-tests--with
    (write-region "old" nil file nil 'silent)
    (let (recovery)
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (from to &rest _)
                   (signal 'file-error (list "Renaming" "Device or resource busy" from to))))
                ((symbol-function 'copy-file)
                 (lambda (from to &rest _)
                   (setq recovery from)
                   (write-region "cut" nil to nil 'silent)
                   (signal 'file-error (list "Write error" "Disk full" to)))))
        (let ((err (should-error (romacs-replace-file file (lambda () (insert "complete")) #o600 t)
                                 :type 'file-error)))
          (should (file-exists-p recovery))
          (should (string-search recovery (error-message-string err)))
          (should (equal "complete" (with-temp-buffer (insert-file-contents recovery) (buffer-string)))))))))

(ert-deftest romacs-replace-file-long-name ()
  (romacs-replace-file-tests--with
    (setq file (expand-file-name (make-string 250 ?a) dir))
    (romacs-replace-file file (lambda () (insert "old")))
    (romacs-replace-file-private file "new")
    (should (equal "new" (with-temp-buffer (insert-file-contents file) (buffer-string))))))

(ert-deftest romacs-replace-file-history-retries-after-a-short-write ()
  (romacs-replace-file-tests--with
    (let ((savehist-file file) (savehist-save-hook nil)
          (savehist-save-minibuffer-history nil)
          (savehist-additional-variables '(history-length))
          (savehist--has-given-file-warning t)
          (savehist--file-sync-modtime nil) (savehist-last-checksum nil)
          (write (symbol-function 'write-region)))
      (write-region "old" nil file nil 'silent)
      (cl-letf (((symbol-function 'write-region)
                 (lambda (start end path &rest args)
                   (if (equal start "")
                       (apply write start end path args)
                     (funcall write "partial" nil path nil 'silent)
                     (signal 'file-error (list "Write error" "Disk full" path))))))
        (savehist-save t))
      (should (equal "old" (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (should-not savehist-last-checksum)
      (should-not savehist--file-sync-modtime)
      (savehist-save t)
      (should savehist-last-checksum)
      (should (= (file-modes file) #o600))
      (should (equal (directory-files dir nil directory-files-no-dot-files-regexp) '("f"))))))

(ert-deftest romacs-replace-file-private-quit-leaves-no-sibling ()
  (romacs-replace-file-tests--with
    (let ((write (symbol-function 'write-region)))
      (cl-letf (((symbol-function 'write-region)
                 (lambda (&rest args) (apply write args) (signal 'quit nil))))
        (should (eq 'quit (condition-case nil (romacs-mcp-write-private file #'ignore) (quit 'quit)))))
      (should-not (directory-files dir nil directory-files-no-dot-files-regexp)))))

(ert-deftest romacs-replace-file-two-writers-via-link ()
  (romacs-replace-file-tests--with
    (let ((target (expand-file-name "target" dir))
          (recentf-save-file file) (recentf-list nil) (recentf-show-messages nil))
      (write-region "old" nil target nil 'silent)
      (set-file-modes target #o640)
      (make-symbolic-link "target" file)
      (let ((old (file-attribute-inode-number (file-attributes target))))
        (romacs-replace-file
         file (lambda ()
                (insert "outer")
                (recentf-save-list)
                (should (file-symlink-p file))
                (should-not (equal old (file-attribute-inode-number (file-attributes target))))
                (should (= (file-modes target) #o600))
                (romacs-mcp-write-private file (lambda () (insert "inner"))))))
      (should-not (file-symlink-p file))
      (should (= (file-modes file) #o600))
      (should (= (file-modes target) #o640))
      (should (equal "inner" (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (should (equal "outer" (with-temp-buffer (insert-file-contents target) (buffer-string)))))))

(provide 'romacs-replace-file-tests)
;;; romacs-replace-file-tests.el ends here
