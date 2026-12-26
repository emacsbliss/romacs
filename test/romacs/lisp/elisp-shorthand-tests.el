;;; elisp-shorthand-tests.el --- Completion of local symbol names  -*- lexical-binding: t; -*-

(require 'ert)
(require 'elisp-mode)
(require 'romacs-fzf)

(ert-deftest elisp-shorthand-completion-sees-new-definitions ()
  (with-temp-buffer
    (insert "(zz-new")
    (emacs-lisp-mode)
    (setq-local read-symbol-shorthands '(("zz-" . "elisp-shorthand-tests--")))
    (let ((name "elisp-shorthand-tests--new-command")
          (other "elisp-shorthand-tests--new-other")
          (completion-styles '(fzf))
          (complete (lambda ()
                      (let ((capf (elisp-completion-at-point)))
                        (completion-all-completions
                         "zz-new" (nth 2 capf) (plist-get (nthcdr 3 capf) :predicate) 6)))))
      (should-not (intern-soft name))
      (should-not (intern-soft other))
      (should-not (funcall complete))
      (unwind-protect
          (progn
            (fset (intern name) #'ignore)
            (should (member "zz-new-command" (funcall complete)))
            (unintern name obarray)
            (fset (intern other) #'ignore)
            (let ((matches (funcall complete)))
              (should (member "zz-new-other" matches))
              (should-not (member "zz-new-command" matches))))
        (unintern name obarray)
        (unintern other obarray)))))

;;; elisp-shorthand-tests.el ends here
