;;; arc-mode-member-names-tests.el --- Members named outside the archive  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'arc-mode)

(ert-deftest arc-mode-saving-a-member-named-above-deletes-nothing-there ()
  "Saving the member \"../note.txt\" leaves the directory above alone."
  (skip-unless (and (executable-find "zip") (executable-find "unzip")))
  (let* ((box (file-name-as-directory (make-temp-file "arc-names-" t)))
         (archive-tmpdir (expand-file-name "tmp/arc" box))
         (note (expand-file-name "tmp/note.txt" box))
         (zip (expand-file-name "a.zip" box))
         (escaped nil)
         ;; Nothing outside BOX is deleted, whatever the code asks for.
         (guard (lambda (directory &rest _)
                  (unless (string-prefix-p box (file-name-as-directory (expand-file-name directory)))
                    (setq escaped directory)
                    (throw 'escaped nil)))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "tmp/in" box) t)
          (write-region "mine\n" nil note nil 'silent)
          (let ((default-directory (expand-file-name "tmp/in/" box)))
            (should (zerop (call-process "zip" nil nil nil "-q" zip "../note.txt"))))
          (with-current-buffer (find-file-noselect zip)
            (archive-goto-file "../note.txt")
            (archive-extract)
            (insert "edited ")
            (advice-add 'delete-directory :before guard)
            (unwind-protect
                (catch 'escaped (should-error (save-buffer)))
              (advice-remove 'delete-directory guard)))
          (should-not escaped)
          (should (equal (with-temp-buffer (insert-file-contents note) (buffer-string)) "mine\n"))
          (should (file-directory-p (expand-file-name "tmp/in" box))))
      (dolist (buffer (buffer-list))
        (when (and (buffer-file-name buffer) (string-prefix-p box (buffer-file-name buffer)))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (delete-directory box t))))

(provide 'arc-mode-member-names-tests)
;;; arc-mode-member-names-tests.el ends here
