;;; dired-compress-tests.el --- Compressing files from Dired -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dired-aux)

(defmacro dired-compress-tests--with-dir (dir &rest body)
  "Run BODY in DIR, a new directory's name, answering no but to the command."
  (declare (indent 1))
  `(let* ((,dir (file-name-as-directory (make-temp-file "dired-compress-" t))) (default-directory ,dir)
          (dired-no-confirm '(compress)))
     (unwind-protect
         (cl-letf (((symbol-function 'y-or-n-p) #'ignore)) ,@body)
       (dolist (buffer (dired-buffers-for-dir ,dir)) (kill-buffer buffer))
       (delete-directory ,dir t))))

(ert-deftest dired-compress-unpacks-each-marked-archive-once ()
  "Archives that hold no directory of their name made it go on for ever."
  (dired-compress-tests--with-dir dir
    (dolist (name '("a" "b"))
      (write-region "" nil (concat name "-file") nil 'silent)
      (should (zerop (call-process "tar" nil nil nil "-czf" (concat name ".tar.gz") (concat name "-file"))))
      (delete-file (concat name "-file")))
    (with-current-buffer (dired-noselect dir)
      (let ((unpacked nil) (unpack (symbol-function 'dired-compress-file)))
        (dired-mark-files-regexp "gz\\'")
        (cl-letf (((symbol-function 'dired-compress-file)
                   (lambda (file)
                     (push (file-name-nondirectory file) unpacked)
                     (when (> (length unpacked) 4) (error "It goes on"))
                     (funcall unpack file))))
          (dired-do-compress))
        (should (equal (sort unpacked #'string<) '("a.tar.gz" "b.tar.gz")))
        (should (dired-goto-file (concat dir "a-file")))))))

(ert-deftest dired-compress-asks-before-it-replaces-an-archive ()
  "Of a directory too, and the .tgz that a .tar becomes."
  (dired-compress-tests--with-dir dir
    (make-directory "d")
    (write-region "tar" nil "f.tar" nil 'silent)
    (pcase-dolist (`(,file ,archive) '(("d" "d.tar.gz") ("f.tar" "f.tgz")))
      (let ((file-name-handler-alist nil)) (write-region "old" nil archive nil 'silent))
      (should-not (dired-compress-file (concat dir file)))
      (should (equal (with-temp-buffer (insert-file-contents-literally archive) (buffer-string)) "old")))))

(ert-deftest dired-compress-takes-any-name ()
  "A name that looks like an option, or holds a %o, made an empty archive."
  (dired-compress-tests--with-dir dir
    (dolist (name '("-docs" "50%off"))
      (make-directory name)
      (write-region "text" nil (concat name "/f") nil 'silent)
      (let ((archive (dired-compress-file (concat dir name))))
        (should (equal (process-lines "tar" "-tzf" archive) (list (concat name "/") (concat name "/f"))))))
    (write-region "text" nil "5%of" nil 'silent)
    (should (equal (dired-compress-file (concat dir "5%of")) (concat dir "5%of.gz")))))

;;; dired-compress-tests.el ends here
