;;; css-mode-tests.el --- CSS selector completion  -*- lexical-binding: t; -*-

;;; Commentary:
;; Run in a fresh host so an earlier HTML buffer cannot hide an eager load.

;;; Code:

(require 'ert)
(require 'css-mode)

(defvar html-tag-alist)

(ert-deftest css-mode-tests-load-html-only-for-tag-candidates ()
  "Opening CSS and completing classes and IDs should leave HTML data unloaded."
  (with-temp-buffer
    (css-mode)
    (should-not (featurep 'sgml-mode))
    (setq-local css-class-list-function (lambda () '("alpha")))
    (setq-local css-id-list-function (lambda () '("answer")))
    (dolist (selector '((".a" "alpha") ("#a" "answer")))
      (insert (car selector))
      (should (equal (all-completions "a" (nth 2 (css-completion-at-point)))
                     (cdr selector)))
      (erase-buffer))
    (let ((table (nth 2 (css-completion-at-point))))
      (should-not (featurep 'sgml-mode))
      (should-not (boundp 'html-tag-alist))
      (should (equal (all-completions "" table) (mapcar #'car html-tag-alist)))
      (should (featurep 'sgml-mode)))))

;;; css-mode-tests.el ends here
