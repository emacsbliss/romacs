;;; gnosis-test-campaign-study.el --- Study boundary regressions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;;; Commentary:
;; A source view retires only its own occurrence and header.

;;; Code:
(require 'ert)
(require 'gnosis-review)
(require 'romacs-pane-header)
(require 'org-colview)

(ert-deftest gnosis-campaign-study-preserves-embedded-headers ()
  (let ((romacs-pane-header-mode t))
    (pcase-dolist (`(,mode ,policy ,default ,during)
                   '((dired-mode auto embed auto) (special-mode auto replace embed)
                     (documents-mode auto embed embed) (image-mode auto embed embed)
                     (special-mode embed below embed) (special-mode below embed below)
                     (special-mode replace embed embed) (special-mode nil embed embed)))
      (with-temp-buffer
        (let ((romacs-pane-header-header-line default))
          (setq-local major-mode mode romacs-pane-header policy header-line-format "Page 3")
          (romacs-pane-header-sync-buffer)
          (gnosis-link-view-mode 1)
          (should (eq romacs-pane-header during))
          (should (string-search "back" romacs-pane-header-return))
          (gnosis-link-view-mode -1)
          (should (eq policy romacs-pane-header))
          (should-not romacs-pane-header-return)
          (should (equal header-line-format "Page 3")))))))

(ert-deftest gnosis-campaign-study-column-view-restores-source-header ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "* Structure\n")
      (goto-char (point-min))
      (org-mode)
      (let ((romacs-pane-header-mode nil))
        (setq-local header-line-format "Original")
        (gnosis-link-view-mode 1)
        (org-columns)
        (org-columns-hscroll-title)
        (run-hook-with-args 'pre-redisplay-functions (selected-window))
        (org-columns-quit)
        (run-hook-with-args 'pre-redisplay-functions (selected-window))
        (org-columns)
        (org-columns-hscroll-title)
        (run-hook-with-args 'pre-redisplay-functions (selected-window))
        (org-columns-quit)
        (gnosis-link-view-mode -1)
        (should (equal "Original" header-line-format))))))

(ert-deftest gnosis-campaign-study-source-successor-cleanup ()
  (with-temp-buffer
    (let ((romacs-pane-header-mode nil))
      (setq-local header-line-format "Original")
      (gnosis-link-view-mode 1)
      (should (string-search "back" (car header-line-format)))
      (setq-local header-line-format "Loaded")
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (should (string-search "back" (car header-line-format)))
      (gnosis-link-view-mode -1)
      (should (equal "Loaded" header-line-format))))
  (with-temp-buffer
    (setq-local header-line-format "Original")
    (gnosis-link-view-mode 1)
    (let ((old gnosis-link-view--owner))
      (setq-local header-line-format "Successor header")
      (gnosis-link-view-mode 1)
      (let ((new gnosis-link-view--owner) (header header-line-format))
        (gnosis-link-view--cleanup old)
        (should gnosis-link-view-mode)
        (should (eq new gnosis-link-view--owner))
        (should (eq header header-line-format))
        (gnosis-link-view--cleanup new)
        (should-not gnosis-link-view-mode)
        (should (equal "Successor header" header-line-format)))))
  (with-temp-buffer
    (let ((romacs-pane-header-mode t))
      (setq-local romacs-pane-header nil)
      (gnosis-link-view-mode 1)
      (should (eq romacs-pane-header 'embed))
      (setq-local romacs-pane-header 'replace header-line-format "Changed while viewing")
      (gnosis-link-view-mode -1)
      (should (eq romacs-pane-header 'replace))
      (should (equal "Changed while viewing" header-line-format)))))

(provide 'gnosis-test-campaign-study)
;;; gnosis-test-campaign-study.el ends here
