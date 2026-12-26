;;; jka-compr-damaged-tests.el --- A damaged compressed file is no whole one -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)

(ert-deftest jka-compr-damaged-bzip2-is-an-error ()
  "Opened as if whole, the text that was left would be saved over the rest."
  (skip-unless (executable-find "bzip2"))
  (let ((file (make-temp-file "damaged-" nil ".bz2")))
    (unwind-protect
        (progn
          (with-temp-file file (dotimes (i 100000) (insert (number-to-string i) "\n")))
          (let ((size (file-attribute-size (file-attributes file))))
            (should (zerop (call-process "truncate" nil nil nil "-s" (number-to-string (/ size 2)) file))))
          (should-error (with-temp-buffer (insert-file-contents file)) :type 'compression-error))
      (delete-file file))))

;;; jka-compr-damaged-tests.el ends here
