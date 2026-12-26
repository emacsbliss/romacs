;;; dired-copy-refused-tests.el --- A refused Dired copy changes nothing -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dired-aux)

(defun dired-copy-refused--text (file) (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest dired-copy-refused-directory-keeps-the-old-files ()
  "Copying a directory over one of its name, answered n, copies no file of it."
  (let* ((root (file-name-as-directory (make-temp-file "dired-copy-" t)))
         (from (concat root "from/")) (to (concat root "to/")))
    (unwind-protect
        (progn
          (make-directory (concat from "d") t)
          (make-directory (concat to "d") t)
          (write-region "new" nil (concat from "d/file") nil 'silent)
          (write-region "old" nil (concat to "d/file") nil 'silent)
          (with-current-buffer (dired-noselect from)
            (dired-goto-file (concat from "d"))
            (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?n))
                      ((symbol-function 'dired-mark-read-file-name) (lambda (&rest _) to)))
              (let ((dired-recursive-copies 'always)) (dired-do-copy)))
            (kill-buffer))
          (should (equal (dired-copy-refused--text (concat to "d/file")) "old")))
      (delete-directory root t))))

;;; dired-copy-refused-tests.el ends here
