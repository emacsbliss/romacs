;;; save-over-change-tests.el --- Saving over another writer's file -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)

(ert-deftest save-over-change-backs-up-what-the-other-wrote ()
  "Also when this buffer has made its one backup already."
  (let* ((dir (file-name-as-directory (make-temp-file "save-over-" t))) (file (concat dir "f"))
         (make-backup-files t) (backup-enable-predicate #'always))
    (unwind-protect
        (with-current-buffer (progn (write-region "first" nil file nil 'silent) (find-file-noselect file))
          (insert "mine ")
          (save-buffer)
          (write-region "theirs" nil file nil 'silent)
          (set-file-times file 1000)
          (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                    ((symbol-function 'userlock--ask-user-about-supersession-threat) #'ignore))
            (insert "again ")
            (save-buffer))
          (kill-buffer)
          (should (equal (mapcar (lambda (name) (with-temp-buffer (insert-file-contents name) (buffer-string)))
                                 (list file (car (find-backup-file-name file))))
                         '("mine again first" "theirs"))))
      (delete-directory dir t))))

(ert-deftest save-over-change-backup-opens-to-no-other-group ()
  "The group of a file one is not in cannot be given to its backup."
  (let ((file (make-temp-file "backup-group-")) (attributes (symbol-function 'file-attributes)))
    (unwind-protect
        (cl-letf (((symbol-function 'file-attributes)
                   (lambda (name &optional id)
                     (let ((attr (copy-sequence (funcall attributes name id))))
                       (when (equal name (file-truename file)) (setf (nth 3 attr) -1))
                       attr))))
          (set-file-modes file #o660)
          (backup-buffer-copy file (concat file "~") #o660 (file-extended-attributes file))
          (should (= (file-modes (concat file "~")) #o600)))
      (delete-file file)
      (delete-file (concat file "~")))))

(ert-deftest save-over-change-require-rename-never-truncates ()
  "A precious save must fail if the directory stops accepting new files."
  (let* ((dir (make-temp-file "strict" t)) (file (expand-file-name "file" dir))
         (writable (symbol-function 'file-writable-p)) (make-backup-files nil))
    (unwind-protect
        (progn
          (write-region "disk" nil file nil 'silent)
          (with-current-buffer (find-file-noselect file)
            (setq-local file-precious-flag 'require-rename)
            (insert "edit")
            (cl-letf (((symbol-function 'file-writable-p)
                       (lambda (path) (unless (file-directory-p path) (funcall writable path))))
                      ((symbol-function 'make-temp-file)
                       (lambda (&rest _) (signal 'file-error '("No space")))))
              (should-error (save-buffer) :type 'file-error))
            (should (buffer-modified-p))
            (set-buffer-modified-p nil)
            (kill-buffer))
          (with-temp-buffer (insert-file-contents file) (should (equal "disk" (buffer-string)))))
      (delete-directory dir t))))

(ert-deftest save-over-change-refused-rename-cleans-up ()
  "A directory at the destination must not leave the staged text beside it."
  (let* ((dir (make-temp-file "strict" t)) (file (expand-file-name "file" dir))
         (old (concat file ".old")) (rename (symbol-function 'rename-file))
         (make-backup-files nil))
    (unwind-protect
        (progn
          (write-region "disk" nil file nil 'silent)
          (with-current-buffer (find-file-noselect file)
            (setq-local file-precious-flag 'require-rename)
            (insert "edit")
            (cl-letf (((symbol-function 'rename-file)
                       (lambda (from to &optional overwrite)
                         (when (equal to file)
                           (funcall rename file old)
                           (make-directory file))
                         (funcall rename from to overwrite))))
              (should-error (save-buffer) :type 'file-error))
            (should (buffer-modified-p))
            (should (equal "editdisk" (buffer-string)))
            (set-buffer-modified-p nil)
            (kill-buffer))
          (should (file-directory-p file))
          (with-temp-buffer (insert-file-contents old) (should (equal "disk" (buffer-string))))
          (should-not (directory-files dir nil "\\`file\\.tmp")))
      (delete-directory dir t))))

;;; save-over-change-tests.el ends here
