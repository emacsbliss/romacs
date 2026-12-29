;;; imenu-generic-tests.el --- Imenu by regexps  -*- lexical-binding: t -*-

(require 'ert)
(require 'imenu)
(require 'romacs-defaults)

(ert-deftest imenu-generic-skips-strings-and-comments ()
  "Only definitions in code are listed, by every pattern that finds them."
  (with-temp-buffer
    (insert "(defun a ())\n\"\n(defun in-string ())\n\"\n(defun b ())\n"
            "; (defun in-comment ())\n(defun c ())\n")
    (emacs-lisp-mode)
    (let* ((imenu-use-markers nil)
           (regexp "(defun \\([^ ]+\\)")
           (index (imenu--generic-function `((nil ,regexp 1) ("Again" ,regexp 1)))))
      (should (equal (assoc "Again" index)
                     '("Again" ("a" . 1) ("b" . 39) ("c" . 76))))
      (should (equal (seq-difference index (list (assoc "Again" index)))
                     '(("a" . 1) ("b" . 39) ("c" . 76)))))))

(ert-deftest imenu-lisp-struct-with-options ()
  (with-temp-buffer
    (insert "(cl-defstruct (example (:constructor make-example)) field)\n"
            "(cl-defstruct\n    (other (:constructor make-other)) field)\n")
    (emacs-lisp-mode)
    (let ((types (cdr (assoc "Types" (funcall imenu-create-index-function)))))
      (should (assoc "example" types))
      (should (assoc "other" types)))))

(ert-deftest imenu-lists-names-as-they-are-written ()
  "In a session a heading's words have spaces between them, not dots."
  (let* ((setting (assq 'imenu-space-replacement romacs-defaults-settings))
         (imenu-space-replacement (if setting (eval (cadr setting) t) imenu-space-replacement))
         (heading '("Seeds to order" . 1)) shown)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt names &rest _) (car (setq shown (all-completions "" names))))))
      (should (equal (imenu--completion-buffer (list heading)) heading))
      (should (equal shown '("Seeds to order"))))))

;;; imenu-generic-tests.el ends here
