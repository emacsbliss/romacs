;;; hi-lock-tests.el --- Highlighting by overlays -*- lexical-binding: t; -*-

(require 'ert)
(require 'hi-lock)

(ert-deftest hi-lock-highlights-go-with-their-text ()
  ;; Left behind empty, they add up in a buffer that is filled again and
  ;; again, a log or a process's output.
  (with-temp-buffer
    (insert "one warning\ntwo warning\n")
    (highlight-regexp "warning" 'hi-yellow)
    (should (= 2 (length (overlays-in (point-min) (point-max)))))
    (erase-buffer)
    (should-not (overlays-in (point-min) (point-max)))))

(provide 'hi-lock-tests)
;;; hi-lock-tests.el ends here
