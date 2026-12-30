;;; romacs-view-keys-tests.el --- Keys of a view  -*- lexical-binding: t; -*-

(require 'ert)
(require 'romacs-mode-menu)
(require 'dired)
(require 'help-mode)

(define-derived-mode romacs-view-keys-test-mode special-mode "View")
(define-derived-mode romacs-view-keys-test-help-mode help-mode "Child"
  (setq-local header-line-format "Columns"))

(ert-deftest romacs-view-keys-automatic-menu ()
  (with-temp-buffer
    (romacs-view-keys-test-mode)
    (let (menu)
      (should (eq (key-binding "?") 'romacs-mode-menu))
      (cl-letf (((symbol-function 'keymap-popup) (lambda (map) (setq menu map))))
        (call-interactively (key-binding "?")))
      (should (keymapp menu))
      (should (eq (lookup-key menu "q") 'quit-window)))
    (should (eq (key-binding "h") 'describe-mode))
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key "?" #'ignore)
    (should (eq (key-binding "?") 'ignore))))

(ert-deftest romacs-view-keys-respect-local-header ()
  (with-temp-buffer
    (help-mode)
    (should header-line-format)
    (romacs-view-keys-test-help-mode)
    (should (equal header-line-format "Columns"))
    (let ((help-mode-hook (list (lambda () (setq-local header-line-format nil)))))
      (help-mode)
      (should-not header-line-format))))

(ert-deftest romacs-view-keys-registered-commands-have-keys ()
  (dolist (library '(grep compile xref replace debug romacs-services-ui
                     romacs-term-attention romacs-agent-limits-view))
    (require library))
  (should romacs-view-keys--modes)
  (let ((was-on romacs-mode-menu-mode) next-error-last-buffer)
    (unwind-protect
        (progn
          (romacs-mode-menu-mode 1)
          (dolist (entry romacs-view-keys--modes)
            (with-temp-buffer
              (funcall (car entry))
              (dolist (spec (cdr entry))
                (ert-info ((format "%s in %s" (car spec) major-mode))
                  (should (romacs-key-hint-key (car spec))))))))
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(ert-deftest romacs-view-keys-dired-shows-new-failures-once ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dired-mode)
      (let ((dired-log-buffer (generate-new-buffer-name "*Dired test log*")) menu)
        (unwind-protect
            (cl-letf (((symbol-function 'romacs-mode-menu) (lambda () (setq menu t))))
              (dired-log-summary "Copy failed" nil)
              (call-interactively (key-binding "?"))
              (should (get-buffer-window dired-log-buffer))
              (should-not menu)
              (call-interactively (key-binding "?"))
              (should menu))
          (when (get-buffer dired-log-buffer) (kill-buffer dired-log-buffer)))))))

(provide 'romacs-view-keys-tests)
;;; romacs-view-keys-tests.el ends here
