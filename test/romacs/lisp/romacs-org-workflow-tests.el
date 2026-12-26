;;; romacs-org-workflow-tests.el --- Org editing and agenda workflows -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'org-capture)
(require 'org-agenda)
(require 'org-table)
(require 'org-src)
(defvar date)

(ert-deftest romacs-org-abort-adjacent-capture ()
  (save-window-excursion
    (dolist (older '(t nil))
      (let* ((file (make-temp-file "captures" nil ".org" "* Original\n"))
             (base (find-file-noselect file))
             (org-capture-templates
              `(("a" "First" entry (file ,file) "* A%?" :empty-lines 0)
                ("b" "Second" entry (file ,file) "* B%?" :empty-lines 0))))
        (unwind-protect
            (progn
              (switch-to-buffer base)
              (org-capture nil "a")
              (let ((a (current-buffer)))
                (switch-to-buffer base)
                (org-capture nil "b")
                (let ((b (current-buffer)))
                  (switch-to-buffer (if older b a))
                  (org-capture-finalize)
                  (switch-to-buffer (if older a b))
                  (org-capture-kill)))
              (with-temp-buffer
                (insert-file-contents file)
                (should (equal (buffer-string)
                               (if older "* Original\n* B\n" "* Original\n* A\n")))))
          (kill-buffer base)
          (delete-file file))))))
