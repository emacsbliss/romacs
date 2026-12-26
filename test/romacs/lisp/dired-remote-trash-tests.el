;;; dired-remote-trash-tests.el --- What Dired says it does to a remote file -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dired)

(ert-deftest dired-remote-deletion-does-not-say-trash ()
  "A remote file is deleted for good, whatever the option for local ones."
  (let* ((dir (file-name-as-directory (make-temp-file "dired-trash-" t)))
         (trash-directory (concat dir "trash")) (delete-by-moving-to-trash t) (asked nil))
    (unwind-protect
        (dolist (host '("" "/mock:h:"))
          (write-region "" nil (concat dir "file") nil 'silent)
          (with-current-buffer (dired-noselect (concat host dir))
            (dired-goto-file (concat host dir "file"))
            (let ((dired-deletion-confirmer (lambda (prompt) (push (car (split-string prompt)) asked) t)))
              (dired-do-delete))
            (should-not (file-exists-p (concat dir "file")))
            (kill-buffer)))
      (delete-directory dir t))
    (should (equal asked '("Delete" "Trash")))))

;;; dired-remote-trash-tests.el ends here
