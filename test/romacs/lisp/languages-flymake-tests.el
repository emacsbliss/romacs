;;; languages-flymake-tests.el --- Language checker lifetimes  -*- lexical-binding: t; -*-

(require 'ert)
(require 'rust-ts-mode)
(require 'python)

(ert-deftest rust-ts-flymake-checks-belong-to-their-source ()
  (let ((rust-ts-flymake-command '("cat")))
    (with-temp-buffer
      (rust-ts-flymake #'ignore)
      (let ((first rust-ts--flymake-proc))
        (with-temp-buffer
          (rust-ts-flymake #'ignore)
          (should-not (eq first rust-ts--flymake-proc)))
        (should (eq first rust-ts--flymake-proc))))))

;;; languages-flymake-tests.el ends here
