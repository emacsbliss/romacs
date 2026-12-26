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

(ert-deftest language-flymake-releases-output-after-signal ()
  (let* ((command '("sh" "-c" "cat >/dev/null; kill -KILL $$"))
         (rust-ts-flymake-command command)
         (python-flymake-command command))
    (dolist (backend '(rust-ts-flymake python-flymake))
      (with-temp-buffer
        (funcall backend #'ignore)
        (let* ((proc (if (eq backend 'rust-ts-flymake)
                         rust-ts--flymake-proc python--flymake-proc))
               (output (process-buffer proc)))
          (while (accept-process-output proc 2))
          (should (eq (process-status proc) 'signal))
          (should-not (buffer-live-p output)))))))

;;; languages-flymake-tests.el ends here
