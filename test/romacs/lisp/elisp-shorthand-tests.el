;;; elisp-shorthand-tests.el --- Completion of local symbol names  -*- lexical-binding: t; -*-

(require 'ert)
(require 'elisp-mode)

(ert-deftest elisp-shorthand-completion-sees-new-definitions ()
  (with-temp-buffer
    (insert "(zz-new")
    (emacs-lisp-mode)
    (setq-local read-symbol-shorthands '(("zz-" . "elisp-shorthand-tests--")))
    (let ((name "elisp-shorthand-tests--new-command")
          (complete (lambda ()
                      (let ((capf (elisp-completion-at-point)))
                        (all-completions "zz-new" (nth 2 capf)
                                         (plist-get (nthcdr 3 capf) :predicate))))))
      (should-not (intern-soft name))
      (should-not (funcall complete))
      (unwind-protect
          (progn
            (fset (intern name) #'ignore)
            (should (member "zz-new-command" (funcall complete))))
        (unintern name obarray)))))

;;; elisp-shorthand-tests.el ends here
