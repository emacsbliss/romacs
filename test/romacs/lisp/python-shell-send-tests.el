;;; python-shell-send-tests.el --- Code sent to inferior Python  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'python)

(ert-deftest python-shell-send-preserves-literal-spaces-in-long-input ()
  (with-temp-buffer
    (let ((code (concat "s = \"\"\"a  \nb\"\"\"\n#" (make-string 5000 ?x) "\n"))
          (python-shell-output-filter-in-progress t)
          sent)
      (cl-letf (((symbol-function 'process-tty-name) (lambda (_) "/dev/pts/1"))
                ((symbol-function 'process-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'python-shell-send-file)
                 (lambda (_file _process temp _delete)
                   (unwind-protect
                       (with-temp-buffer
                         (insert-file-contents temp)
                         (setq sent (buffer-string)))
                     (delete-file temp)))))
        (python-shell-send-string code 'shell))
      (should (equal sent code)))))

;;; python-shell-send-tests.el ends here
