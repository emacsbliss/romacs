;;; romacs-c-cold-style-tests.el --- First C style on file visit -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep this suite separate from the compatibility tests that load CC Mode.

;;; Code:

(require 'ert)
(require 'ert-x)

(defvar c-ts-indent-offset)
(defvar c-basic-offset)

(ert-deftest romacs-c-cold-style-from-dir-locals ()
  "A void local offset must not break safe style evaluation on first visit."
  (should-not (featurep 'cc-vars))
  (ert-with-temp-directory dir :suffix "-c-style"
    (with-temp-file (expand-file-name ".dir-locals.el" dir)
      (insert "((c-mode . ((eval . (c-set-style \"linux\")))))\n"))
    (let ((file (expand-file-name "sample.c" dir)))
      (with-temp-file file (insert "int a;\n"))
      (let ((buffer (find-file-noselect file)))
        (unwind-protect
            (with-current-buffer buffer
              (should (eq major-mode 'c-ts-mode))
              (should (= c-ts-indent-offset 8))
              (with-temp-buffer
                (c++-mode)
                (c-set-style "gnu")
                (should (= c-ts-indent-offset 2)))
              (should (= c-basic-offset 8))
              (should-not (featurep 'cc-mode)))
          (kill-buffer buffer))))))

;;; romacs-c-cold-style-tests.el ends here
