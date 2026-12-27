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
      (should (search-forward "0000000080 80 81 82 83 84 85 86 87 88 89 8a 8b 8c 8d 8e 8f ................" nil t))
      (should (search-forward "0000000100 0d 0a 65 6e 64" nil t))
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

(ert-deftest hex-view-makes-no-more-bytes-text-for-a-search-of-its-text ()
  "The list's own search would make every row of the file text."
  (hex-view-tests--with (make-string 65536 ?a)
    (let ((size (buffer-size)))
      (romacs-text-search-begin)
      (should (= (buffer-size) size)))))

(ert-deftest hex-view-finds-bytes-across-the-chunks-a-search-reads ()
  (let ((hex-view--chunk 16) (origin (cons 'bytes (concat (make-string 11 ?.) "abcdef" (make-string 20 ?.)))))
    (should (= (hex-view--find origin "abcdef" 0 #'always) 11))
    (should-not (hex-view--find origin "abcdef" 12 #'always))
    (should-not (hex-view--find '(bytes . "") "a" 0 #'always))))

(ert-deftest hex-view-search-touches-nothing-once-its-view-is-gone-or-asked-anew ()
  "A long search lets other work run between its reads."
  (pcase-dolist (`(,meanwhile . ,offset)
                 `((kill-buffer)
                   (,(lambda (view) (with-current-buffer view (hex-view-goto "7"))) . 7)
                   (,(lambda (view) (with-current-buffer view (hex-view-refresh))) . 0)
                   (,(lambda (view) (with-current-buffer view (hex-view-search "..e"))) . 98)))
    (hex-view-tests--with (concat (make-string 100 ?.) "end")
      (let ((hex-view--chunk 16) (view (current-buffer)) (other (generate-new-buffer "other")))
        (unwind-protect
            (progn
              (run-at-time 0 nil (lambda () (funcall meanwhile view) (set-buffer other)))
              (hex-view-search "end")
              (should-not (buffer-local-value 'hex-view--search other))
              (should-not (with-current-buffer other (mark t)))
              (when (buffer-live-p view)
                (with-current-buffer view (should (= (hex-view--offset) offset)))))
          (kill-buffer other))
        (unless (buffer-live-p view) (switch-to-buffer (generate-new-buffer "gone")))))))

(ert-deftest hex-view-goes-to-bytes-as-they-are-now ()
  (hex-view-tests--with "abcd"
    (write-region "xyzzzz" nil file nil 'silent)
    (hex-view-search "z")
    (should (= (hex-view--offset) 2))
    (should (string-match-p "78 79 7a" (hex-view-tests--line)))))

(ert-deftest hex-view-searches-from-point-in-either-column ()
  (hex-view-tests--with "0123456789abcdef0123"
    (search-forward "0123456") (backward-char 7)
    (hex-view-search "123")
    (should (= (hex-view--offset) 1))
    (hex-view-search "12")
    (should (= (hex-view--offset) 1))
    (hex-view-search "12")
    (should (= (hex-view--offset) 17))
    (should-error (hex-view-search "12") :type 'user-error)
    (should-error (hex-view-search "12") :type 'user-error)
    (hex-view-goto "17")
    (hex-view-search "12")
    (should (= (hex-view--offset) 17))))

(ert-deftest hex-view-jumps-in-one-window-alone ()
  (hex-view-tests--with (make-string 200000 ?x)
    (let ((other (split-window)))
      (hex-view-goto "150000")
      (should (= (hex-view--offset) 150000))
      (with-selected-window other
        (goto-char (window-point))
        (should (= (hex-view--offset) 0))))))

(ert-deftest hex-view-opens-beside-a-buffer-of-its-name-and-follows-links ()
  (let* ((directory (make-temp-file "hex-view-" t)) (link (expand-file-name "link" directory))
         (taken (generate-new-buffer (format "*hex %s*" (abbreviate-file-name link)))))
    (unwind-protect
        (save-window-excursion
          (write-region "nineteen bytes long" nil (expand-file-name "target" directory) nil 'silent)
          (make-symbolic-link "target" link)
          (with-current-buffer taken (insert "mine"))
          (hex-view-file link)
          (should (string-search "6e 67" (buffer-string)))
          (should (string-search "0000000010" (buffer-string)))
          (kill-buffer (current-buffer))
          (should (equal (with-current-buffer taken (buffer-string)) "mine")))
      (kill-buffer taken)
      (delete-directory directory t))))

(ert-deftest hex-view-of-an-edited-buffer-shows-what-would-be-saved ()
  (save-window-excursion
    (with-temp-buffer
      (setq buffer-file-coding-system 'utf-8-unix)
      (insert "aλ")
      (narrow-to-region 1 1)
      (hex-view)
      (unwind-protect (should (string-match-p "0000000000 61 ce bb " (buffer-string)))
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
