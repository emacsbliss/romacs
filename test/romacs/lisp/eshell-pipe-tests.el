;;; eshell-pipe-tests.el --- Tests for text piped between commands  -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'eshell)
(require 'esh-cmd)
(require 'esh-mode)
(require 'em-banner)
(require 'em-hist)

(ert-deftest eshell-pipe-to-a-slow-reader-loses-nothing ()
  "The first command exits after its last output is read and before it is sent."
  (skip-unless (and (executable-find "cat") (executable-find "sh")))
  (ert-with-temp-directory home :suffix "-eshell"
    (let* ((eshell-directory-name (expand-file-name "eshell/" home))
           (default-directory home)
           (eshell-history-file-name nil)
           (eshell-banner-message "")
           (file (expand-file-name "text" home))
           (count (expand-file-name "count" home)))
      (with-temp-file file (insert (make-string 300000 ?x)))
      (with-temp-file (expand-file-name "fast" home) (insert "cat text; sleep 0.1\n"))
      (with-temp-file (expand-file-name "slow" home)
        (insert "sleep 0.5; wc -c >count.new; mv count.new count\n"))
      (save-window-excursion
        (let ((buffer (eshell t)))
          (unwind-protect
              (with-timeout (30 (ert-fail "The pipe did not end"))
                (goto-char (point-max))
                (insert "sh fast | sh slow")
                (eshell-send-input)
                (while (not (file-exists-p count)) (accept-process-output nil 0.05))
                (should (equal (with-temp-buffer
                                 (insert-file-contents count)
                                 (read (current-buffer)))
                               300000)))
            (let (kill-buffer-query-functions) (kill-buffer buffer))))))))

(provide 'eshell-pipe-tests)
;;; eshell-pipe-tests.el ends here
