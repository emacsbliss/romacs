;;; hex-view-tests.el --- A file's bytes in hex  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'hex-view)
(defvar desktop-buffer-major-mode)

(defmacro hex-view-tests--with (bytes &rest body)
  "BODY in the hex view of a `file' that holds BYTES."
  (declare (indent 1))
  `(let ((file (make-temp-file "hex-view-")) (coding-system-for-write 'no-conversion))
     (unwind-protect
         (save-window-excursion
           (write-region ,bytes nil file nil 'silent)
           (hex-view-file file)
           (unwind-protect (progn ,@body) (kill-buffer (current-buffer))))
       (delete-file file))))

(defun hex-view-tests--line ()
  "The line at point."
  (string-trim-right (buffer-substring-no-properties (pos-bol) (pos-eol))))

(ert-deftest hex-view-shows-every-byte-as-it-is-on-disk ()
  (let ((bytes (apply #'unibyte-string (number-sequence 0 255))))
    (hex-view-tests--with (concat bytes "\r\nend")
      (goto-char (point-min))
      (should (search-forward "00000080 80 81 82 83 84 85 86 87 88 89 8a 8b 8c 8d 8e 8f ................" nil t))
      (should (search-forward "00000100 0d 0a 65 6e 64" nil t))
      (should (equal (substring (hex-view-tests--line) -7) "  ..end")))))

(ert-deftest hex-view-goes-to-an-offset-and-finds-bytes-far-into-a-large-file ()
  "Only the rows near point are read, and matches across rows count."
  (hex-view-tests--with "start"
    (let* ((size (* 256 1024 1024)) (at (- size 40)) (coding-system-for-write 'no-conversion))
      (write-region "\377needle\377 needle" nil file at 'silent)
      (hex-view-refresh)
      (hex-view-goto (number-to-string (- at 5000)))
      (should (= (hex-view--offset) (- at 5000)))
      (should (< (buffer-size) 1000000))
      (hex-view-search "0xFF 6e65")
      (should (= (hex-view--offset) at))
      (hex-view-search "needle")
      (should (= (hex-view--offset) (1+ at)))
      (hex-view-search "needle")
      (should (= (hex-view--offset) (+ at 9)))
      (should-error (hex-view-search "needle") :type 'user-error)
      (should (= (hex-view--offset) (+ at 9)))
      (should-error (hex-view-goto (number-to-string size)) :type 'user-error))))

(ert-deftest hex-view-finds-bytes-across-the-chunks-a-search-reads ()
  (let ((hex-view--chunk 8) (origin (cons 'bytes (concat (make-string 13 ?.) "abcdef" (make-string 9 ?.)))))
    (should (= (hex-view--find origin "abcdef" 0) 13))
    (should-not (hex-view--find origin "abcdef" 14))
    (should-not (hex-view--find '(bytes . "") "a" 0))))

(ert-deftest hex-view-of-an-edited-buffer-shows-what-would-be-saved ()
  (save-window-excursion
    (with-temp-buffer
      (setq buffer-file-coding-system 'utf-8-unix)
      (insert "aλ")
      (narrow-to-region 1 1)
      (hex-view)
      (unwind-protect (should (string-match-p "00000000 61 ce bb " (buffer-string)))
        (kill-buffer (current-buffer))))))

(ert-deftest hex-view-comes-back-from-a-recipe-at-its-byte ()
  (hex-view-tests--with (make-string 5000 ?x)
    (hex-view-goto "0xfa3")
    (let ((recipe (romacs-desktop-view-save nil)))
      (kill-buffer (current-buffer))
      (let ((desktop-buffer-major-mode 'hex-view-mode))
        (switch-to-buffer (romacs-desktop-view-restore nil "*hex back*" recipe)))
      (romacs-desktop-view--shown (selected-window))
      (should (= (hex-view--offset) #xfa3)))))

(provide 'hex-view-tests)
;;; hex-view-tests.el ends here
