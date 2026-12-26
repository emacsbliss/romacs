;;; rot13-tests.el --- Showing a buffer in ROT13 -*- lexical-binding: t; -*-

(require 'ert)
(require 'rot13)

(ert-deftest rot13-is-shown-by-the-buffers-display-table ()
  ;; The display draws a buffer's table and no window's.
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (toggle-rot13-mode)
      (should (eq buffer-display-table rot13-display-table))
      (toggle-rot13-mode)
      (should-not buffer-display-table)
      (rot13-other-window)
      (should (eq buffer-display-table rot13-display-table))
      (should (= 2 (length (get-buffer-window-list)))))))

(provide 'rot13-tests)
;;; rot13-tests.el ends here
