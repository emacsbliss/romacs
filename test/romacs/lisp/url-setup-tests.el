;;; url-setup-tests.el --- First use of URL libraries  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Run in a fresh ERT host, as a file of its own.

;;; Code:

(require 'ert)

(defvar auth-sources)

(ert-deftest url-setup-credentials-on-first-lookup ()
  "An explicit user and a plain stream need no credential backend."
  (require 'url-util)
  (should (equal "reader" (url-user-for-url "http://reader@127.0.0.1/")))
  (should-not (featurep 'auth-source))
  (require 'network-stream)
  (should-not (network-stream-certificate "127.0.0.1" 80 nil))
  (should-not (featurep 'auth-source))
  (let* ((file (make-temp-file "netrc" nil nil
                               "machine 127.0.0.1 port http login stored password example\n"))
         (auth-sources (list file)))
    (unwind-protect
        (should (equal "example" (url-password-for-url "http://127.0.0.1/")))
      (delete-file file))))

(ert-deftest url-setup-file-types-on-first-file ()
  "URL setup leaves MIME types to the first file request."
  (require 'url)
  (url-do-setup)
  (should-not (bound-and-true-p mailcap-mimetypes-parsed-p))
  (let ((file (make-temp-file "url" nil ".txt" "hello")))
    (unwind-protect
        (with-current-buffer (url-retrieve-synchronously (concat "file://" file))
          (unwind-protect
              (progn
                (goto-char (point-min))
                (should (looking-at "Content-type: text/plain")))
            (kill-buffer)))
      (delete-file file))))

;;; url-setup-tests.el ends here
