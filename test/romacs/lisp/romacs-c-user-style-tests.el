;;; romacs-c-user-style-tests.el --- Inherited C style defaults -*- lexical-binding: t; -*-

;;; Commentary:
;; This first style call needs a bound local offset.  The cold directory
;; local test needs a void one, so they run in separate processes.

;;; Code:

(require 'ert)

(defvar c-mode-hook)
(defvar c-basic-offset)
(defvar c-ts-indent-offset)

(ert-deftest romacs-c-user-style-ignores-first-buffer-offset ()
  "The first C hook's local offset must not become the C++ user style."
  (should-not (featurep 'cc-vars))
  (let ((c-basic-offset 4)
        (c-mode-hook (list (lambda () (setq c-basic-offset 6)))))
    (with-temp-buffer
      (c-mode)
      (should (= c-ts-indent-offset 6))
      (c-set-style "linux"))
    (with-temp-buffer
      (c++-mode)
      (c-set-style "user")
      (should (= c-ts-indent-offset 4)))))

;;; romacs-c-user-style-tests.el ends here
