;;; line-numbers-menu-tests.el --- The kinds of line numbers offered -*- lexical-binding: t; -*-

(require 'ert)
(require 'display-line-numbers)

(ert-deftest line-numbers-menu-offers-only-what-is-drawn ()
  (let ((display-line-numbers-type t) (offered nil))
    (map-keymap (lambda (_key item)
                  (let ((command (nth 2 item)))
                    (when (string-match-p "\\`menu-bar--display-line-numbers-mode-" (format "%s" command))
                      (with-temp-buffer
                        (funcall command)
                        (push display-line-numbers offered)))))
                menu-bar-showhide-line-numbers-menu)
    (should (memq 'relative offered))
    (should-not (seq-difference offered '(nil t relative)))))

(ert-deftest line-numbers-an-init-that-sets-visual-still-loads ()
  (let ((display-line-numbers-type t) (warned nil))
    (cl-letf (((symbol-function 'display-warning) (lambda (&rest args) (push args warned))))
      (with-temp-buffer
        (setopt display-line-numbers-type 'visual)
        (setopt--set-local 'display-line-numbers 'visual)
        (display-line-numbers-mode)
        (should (eq display-line-numbers 'visual))))
    (should-not warned)))

(provide 'line-numbers-menu-tests)
;;; line-numbers-menu-tests.el ends here
