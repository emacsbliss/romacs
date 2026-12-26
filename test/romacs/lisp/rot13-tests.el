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

(ert-deftest rot13-gives-the-buffers-own-table-back ()
  "The buffer's own display table, as Org's with its ellipsis, comes back."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((own (make-display-table)))
        (setq buffer-display-table own)
        (dotimes (_ 2)
          (rot13-other-window)
          (should (eq buffer-display-table rot13-display-table)))
        (toggle-rot13-mode)
        (should (eq buffer-display-table own))))))

(provide 'rot13-tests)
;;; rot13-tests.el ends here
