;;; mm-viewer-tests.el --- External MIME viewers  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A synchronous mailcap viewer prints the temporary name it received.

;;; Code:

(require 'ert-x)
(require 'mailcap)
(require 'mm-decode)

(ert-deftest mm-display-external-mime-types-suffix ()
  "An unnamed part gets its viewer suffix from the user's MIME types."
  (ert-with-temp-directory home :suffix "-mm-viewer"
    (let ((mailcap-mime-extensions nil)
          (mailcap-mimetypes-parsed-p nil)
          (mailcap--computed-mime-data nil)
          (mailcap-parsed-p nil)
          (mm-tmp-directory home))
      (with-environment-variables (("HOME" home)
                                   ("MAILCAPS" (expand-file-name ".mailcap" home))
                                   ("MIMETYPES" (expand-file-name ".mime.types" home)))
        (with-temp-file (getenv "MIMETYPES")
          (insert "application/x-thing thg\n"))
        (with-temp-file (getenv "MAILCAPS")
          (insert "application/x-thing; echo %s; copiousoutput\n"))
        (with-temp-buffer
          (insert "payload")
          (let* ((type "application/x-thing")
                 (handle (mm-make-handle (current-buffer) (list type))))
            (with-temp-buffer
              (mm-display-external handle (mailcap-mime-info type))
              (should (string-suffix-p ".thg\n" (buffer-string))))))))))

;;; mm-viewer-tests.el ends here
