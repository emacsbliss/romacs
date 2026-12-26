;;; window-change-tests.el --- Window change hooks -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest window-change-a-hook-may-delete-a-window-yet-to-be-visited ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (delete-other-windows)
      (split-window)
      (let ((visits 0) (after 0))
        (setq-local window-configuration-change-hook
                    (list (lambda () (setq visits (1+ visits)) (delete-other-windows))))
        (let ((default (default-value 'window-configuration-change-hook)))
          (unwind-protect
              (progn
                (setq-default window-configuration-change-hook (list (lambda () (setq after (1+ after)))))
                (romacs--run-window-configuration-change-hook (selected-frame)))
            (setq-default window-configuration-change-hook default)))
        (should (equal (list visits after) '(1 1)))))))

(provide 'window-change-tests)
;;; window-change-tests.el ends here
