;;; save-over-change-tests.el --- Saving over another writer's file -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)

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

;;; save-over-change-tests.el ends here
