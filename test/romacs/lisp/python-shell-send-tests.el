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

(ert-deftest python-shell-send-narrowed-region-keeps-file-line-numbers ()
  (with-temp-buffer
    (insert "x = 0\n\ndef f():\n    pass\n")
    (python-ts-mode)
    (goto-char (point-min))
    (forward-line 2)
    (narrow-to-region (point) (point-max))
    (let (sent)
      (cl-letf (((symbol-function 'python-shell-get-process-or-error) (lambda (_) 'shell))
                ((symbol-function 'process-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'compilation-forget-errors) #'ignore)
                ((symbol-function 'python-shell-send-string)
                 (lambda (text _process) (setq sent text))))
        (python-shell-send-region (point-min) (point-max)))
      (should (equal (nth 2 (split-string sent "\n")) "def f():")))))

;;; python-shell-send-tests.el ends here
