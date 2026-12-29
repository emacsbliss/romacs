;;; window-change-tests.el --- Window change hooks -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'window-x)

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

;; Defect: what is cut to its narrowest window stays cut once that went on
;; another frame, with its frame or alone, which no local hook is told.
(ert-deftest window-change-tells-a-buffer-what-window-left-it-on-any-frame ()
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer nil (current-buffer))
      (let ((left 0) (buffer (current-buffer)))
        (add-hook 'romacs-window-left-hook (lambda () (setq left (1+ left))) nil t)
        (dolist (alone '(t nil))
          (let* ((frame (romacs--create-frame `((parent-frame . ,(selected-frame)) (width . 80) (height . 30))))
                 (window (if alone (split-window (frame-selected-window frame)) (frame-selected-window frame))))
            (unwind-protect
                (progn
                  (set-window-buffer (frame-selected-window frame) (get-buffer-create "*scratch*"))
                  (set-window-buffer window buffer)
                  (romacs--run-window-change-functions)
                  (setq left 0)
                  (if (not alone) (delete-frame frame)
                    (delete-window window)
                    (romacs--run-window-change-functions))
                  (should (> left 0)))
              (when (frame-live-p frame) (delete-frame frame)))))))))

;; Defects: a flip of equal windows tells no hook, a place counts as a size, or a resize,
;; which moves its neighbours too, runs a hook twice.
(ert-deftest window-change-tells-once-of-windows-that-only-moved ()
  (save-window-excursion
    (with-temp-buffer
      (delete-other-windows)
      (set-window-buffer nil (current-buffer))
      (let* ((above (selected-window)) (below (split-window)) (log nil)
             (told (lambda (change)
                     (romacs--run-window-change-functions)
                     (setq log nil)
                     (funcall change)
                     (romacs--run-window-change-functions)
                     (let ((told (nreverse log)))
                       (setq log nil)
                       (romacs--run-window-change-functions)
                       (should-not log)
                       told))))
        (add-hook 'window-state-change-functions (lambda (window) (push window log)) nil t)
        (cl-letf (((default-value 'window-size-change-functions) (list (lambda (_) (push 'size log))))
                  ((default-value 'window-state-change-functions) (list (lambda (_) (push 'state log))))
                  ((default-value 'window-configuration-change-hook) (list (lambda () (push 'configuration log))))
                  ((default-value 'window-state-change-hook) (list (lambda () (push 'state-hook log)))))
          (should (equal (funcall told #'window-layout-flip-topdown)
                         (list below above 'state 'configuration 'state-hook)))
          (should (equal (funcall told (lambda () (window-resize below 2)))
                         (list below above 'size 'state 'configuration 'state-hook))))))))

(provide 'window-change-tests)
;;; window-change-tests.el ends here
