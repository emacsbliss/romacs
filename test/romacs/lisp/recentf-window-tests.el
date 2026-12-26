;;; recentf-window-tests.el --- Restore windows after removing a recent file  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'recentf)

(ert-deftest recentf-list-removing-last-row-keeps-a-file-selected ()
  (dolist (files '(("/a" "/b" "/c") ("/a")))
    (let* ((recentf-list (copy-sequence files)) (recentf-menu-filter nil)
           (last-nonmenu-event nil) opened buffer
           (recentf-menu-action (lambda (file) (setq opened file))))
      (save-window-excursion
        (unwind-protect
            (progn
              (recentf-open-files)
              (setq buffer (current-buffer))
              (let ((reader (split-window-below)))
                (dotimes (_ (1- (length files))) (call-interactively (key-binding "n")))
                (call-interactively (key-binding "d"))
                (if (cdr files)
                    (progn
                      (should (equal (save-excursion (goto-char (window-point reader)) (recentf--file)) "/a"))
                      (call-interactively (key-binding (kbd "RET")))
                      (should (equal opened "/b")))
                  (should-not (romacs-list-row))
                  (should-not (romacs-list-shown-rows)))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

;;; recentf-window-tests.el ends here
